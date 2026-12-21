//! Direct AST-to-HIR lowering for frozen compile-time `Code<K>` trees.
//!
//! Output HIR is built directly from the original checked `ast::QuoteExpr`
//! syntax with lexical hygiene (`ActiveQuoteFrame` / `QuotedPathOrigin`) and
//! direct semantic references (`PathKind::BoundItem`), never by rendering and
//! re-parsing source strings.

use common::generation::{
    FrozenCode, FrozenCodeKind, FrozenConst, FrozenDeclRef, FrozenFieldOwner, FrozenFieldRef,
    FrozenGenericArg, FrozenHoleValue, FrozenPatBindMode, FrozenPatSubject, FrozenScalar, FrozenTy,
    FrozenVariantRef, ScopedBindingKind,
};
use num_bigint::BigUint;
use parser::{
    SyntaxKind, TextRange,
    ast::{self, prelude::*},
};
use rustc_hash::FxHashSet;

use super::{FileLowerCtxt, body::BodyCtxt, map_file_to_mod_at_stage_impl, parse_file_impl};
use crate::{
    hir_def::{
        AssocConstDef, AssocRow, AssocTyDef, AuthoredScope, BindingMarker, Body, BodyKind, CallArg,
        Expr, ExprId, Field, FieldIndex, Func, GenericArg, GenericArgListId, IdentId, IntegerId,
        LitKind, MatchArm, Partial, Pat, PatId, PathId, PathKind, QuotedPathOrigin, RecordPatField,
        Stmt, StmtId, StringId, TrackedItemVariant, TraitRefId, TupleTypeId, TypeGenericArg,
        TypeId, TypeKind, WhereClausePredicate, expr::BlockKind,
    },
    span::HirOrigin,
};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum CaptureDomain {
    Type,
    Value,
}

#[derive(Clone)]
pub(crate) struct ActiveQuoteFrame<'db> {
    pub(super) frame_id: usize,
    pub(super) quote_range: TextRange,
    pub(super) producer: AuthoredScope<'db>,
    pub(super) holes: Vec<(TextRange, FrozenHoleValue)>,
    pub(super) captures: Vec<(String, FrozenTy)>,
    pub(super) capture_shadows: Vec<Vec<(CaptureDomain, String)>>,
}

impl<'db> ActiveQuoteFrame<'db> {
    pub(super) fn path_origin(&self) -> QuotedPathOrigin<'db> {
        QuotedPathOrigin {
            producer: self.producer,
            range: self.quote_range,
            frame_id: self.frame_id,
        }
    }

    pub(super) fn hole_at(&self, range: TextRange) -> Option<&FrozenHoleValue> {
        self.holes
            .iter()
            .find(|(hole_range, _)| *hole_range == range)
            .map(|(_, val)| val)
    }

    pub(super) fn capture_named(&self, name: &str) -> Option<&FrozenTy> {
        self.captures
            .iter()
            .find(|(param_name, _)| param_name == name)
            .map(|(_, ty)| ty)
    }
}

#[derive(Clone)]
pub(crate) struct ActiveScopedBinding {
    pub(super) kind: ScopedBindingKind,
    pub(super) identity: usize,
}

/// Cached syntax subtree and enclosing producer ranges for a single `quote`
/// expression, isolating quote lowering and freezing from edits elsewhere in
/// the provider file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct QuoteTemplateInfo {
    pub green: parser::GreenNode,
    pub producer_module: Option<TextRange>,
    pub producer_block: Option<TextRange>,
}

#[salsa::tracked]
pub(crate) fn quote_template_info(
    db: &dyn crate::HirDb,
    file: common::file::File,
    quote_range: TextRange,
) -> Option<QuoteTemplateInfo> {
    let root = parser::SyntaxNode::new_root(parse_file_impl(db, file).root.clone());
    let quote_expr = find_quote_at_range(&root, quote_range)?;
    let mut producer_module = None;
    let mut producer_block = None;
    for ancestor in quote_expr.syntax().ancestors().skip(1) {
        if producer_block.is_none() && ancestor.kind() == SyntaxKind::BlockExpr {
            producer_block = Some(ancestor.text_range());
        }
        if producer_module.is_none() && ancestor.kind() == SyntaxKind::Mod {
            producer_module = Some(ancestor.text_range());
            break;
        }
    }
    Some(QuoteTemplateInfo {
        green: quote_expr.syntax().green().into_owned(),
        producer_module,
        producer_block,
    })
}

#[salsa::tracked]
fn decl_name_at_range(
    db: &dyn crate::HirDb,
    file: common::file::File,
    range: TextRange,
) -> Option<String> {
    let root = parser::SyntaxNode::new_root(parse_file_impl(db, file).root.clone());
    find_decl_name_at_range(&root, range)
}

impl<'db> FileLowerCtxt<'db> {
    pub(super) fn next_quote_frame_id(&mut self) -> usize {
        let id = self.next_quote_id;
        self.next_quote_id += 1;
        id
    }

    pub(super) fn active_quote_origin(&self) -> Option<QuotedPathOrigin<'db>> {
        self.quote_frames.last().map(ActiveQuoteFrame::path_origin)
    }

    pub(super) fn lookup_quote_hole(&self, range: TextRange) -> Option<FrozenHoleValue> {
        self.quote_frames
            .last()
            .and_then(|frame| frame.hole_at(range).cloned())
    }

    pub(super) fn push_quote_capture_shadows(&mut self, names: Vec<(CaptureDomain, String)>) {
        if let Some(frame) = self.quote_frames.last_mut() {
            frame.capture_shadows.push(names);
        }
    }

    pub(super) fn add_quote_capture_shadows(
        &mut self,
        names: impl IntoIterator<Item = (CaptureDomain, String)>,
    ) {
        if let Some(frame) = self.quote_frames.last_mut()
            && let Some(top) = frame.capture_shadows.last_mut()
        {
            top.extend(names);
        }
    }

    pub(super) fn pop_quote_capture_shadows(&mut self) {
        if let Some(frame) = self.quote_frames.last_mut() {
            frame.capture_shadows.pop();
        }
    }

    pub(super) fn collect_ast_generic_param_shadows(
        params: Option<ast::GenericParamList>,
    ) -> Vec<(CaptureDomain, String)> {
        let Some(params) = params else {
            return Vec::new();
        };
        params
            .into_iter()
            .filter_map(|p| match p.kind() {
                ast::GenericParamKind::Type(tp) => tp
                    .name()
                    .map(|t| (CaptureDomain::Type, t.text().to_string())),
                ast::GenericParamKind::Const(cp) => cp
                    .name()
                    .map(|t| (CaptureDomain::Value, t.text().to_string())),
                ast::GenericParamKind::Shape(sp) => sp
                    .name()
                    .map(|t| (CaptureDomain::Type, t.text().to_string())),
            })
            .collect()
    }

    pub(super) fn collect_ast_func_param_shadows(
        params: Option<ast::FuncParamList>,
    ) -> Vec<(CaptureDomain, String)> {
        let Some(params) = params else {
            return Vec::new();
        };
        let mut out = Vec::new();
        for p in params {
            if let Some(ast::FuncParamName::Ident(tok)) = p.name() {
                out.push((CaptureDomain::Value, tok.text().to_string()));
            }
            if let Some(pat) = p.pat() {
                Self::collect_ast_pat_binding_shadows_into(pat, &mut out);
            }
        }
        out
    }

    pub(super) fn collect_ast_pat_binding_shadows(
        pat: Option<ast::Pat>,
    ) -> Vec<(CaptureDomain, String)> {
        let mut out = Vec::new();
        if let Some(pat) = pat {
            Self::collect_ast_pat_binding_shadows_into(pat, &mut out);
        }
        out
    }

    pub(super) fn collect_ast_cond_let_shadows(
        cond: Option<ast::Expr>,
    ) -> Vec<(CaptureDomain, String)> {
        let mut out = Vec::new();
        if let Some(cond) = cond {
            Self::collect_ast_cond_let_shadows_into(cond, &mut out);
        }
        out
    }

    fn collect_ast_cond_let_shadows_into(cond: ast::Expr, out: &mut Vec<(CaptureDomain, String)>) {
        match cond.kind() {
            ast::ExprKind::Let(let_expr) => {
                if let Some(pat) = let_expr.pat() {
                    Self::collect_ast_pat_binding_shadows_into(pat, out);
                }
            }
            ast::ExprKind::Bin(bin)
                if matches!(
                    bin.op(),
                    Some(ast::BinOp::Logical(ast::LogicalBinOp::And(_)))
                ) =>
            {
                if let Some(lhs) = bin.lhs() {
                    Self::collect_ast_cond_let_shadows_into(lhs, out);
                }
                if let Some(rhs) = bin.rhs() {
                    Self::collect_ast_cond_let_shadows_into(rhs, out);
                }
            }
            ast::ExprKind::Paren(paren) => {
                if let Some(inner) = paren.expr() {
                    Self::collect_ast_cond_let_shadows_into(inner, out);
                }
            }
            _ => {}
        }
    }

    fn collect_ast_pat_binding_shadows_into(pat: ast::Pat, out: &mut Vec<(CaptureDomain, String)>) {
        use parser::ast::GenericArgsOwner;
        match pat.kind() {
            ast::PatKind::Path(path_pat) => {
                if let Some(path) = path_pat.path() {
                    let mut segs = path.into_iter();
                    if let (Some(seg), None) = (segs.next(), segs.next())
                        && seg.generic_args().is_none()
                        && let Some(ast::PathSegmentKind::Ident(tok)) = seg.kind()
                    {
                        out.push((CaptureDomain::Value, tok.text().to_string()));
                    }
                }
            }
            ast::PatKind::Tuple(tup) => {
                if let Some(elems) = tup.elems() {
                    for elem in elems {
                        Self::collect_ast_pat_binding_shadows_into(elem, out);
                    }
                }
            }
            ast::PatKind::PathTuple(pt) => {
                if let Some(elems) = pt.elems() {
                    for elem in elems {
                        Self::collect_ast_pat_binding_shadows_into(elem, out);
                    }
                }
            }
            ast::PatKind::Record(rec) => {
                if let Some(fields) = rec.fields() {
                    for field in fields {
                        if let Some(sub) = field.pat() {
                            Self::collect_ast_pat_binding_shadows_into(sub, out);
                        } else if let Some(name) = field.name() {
                            out.push((CaptureDomain::Value, name.text().to_string()));
                        }
                    }
                }
            }
            ast::PatKind::Or(or) => {
                if let Some(lhs) = or.lhs() {
                    Self::collect_ast_pat_binding_shadows_into(lhs, out);
                }
                if let Some(rhs) = or.rhs() {
                    Self::collect_ast_pat_binding_shadows_into(rhs, out);
                }
            }
            ast::PatKind::WildCard(_)
            | ast::PatKind::Rest(_)
            | ast::PatKind::Lit(_)
            | ast::PatKind::QuoteHole(_) => {}
        }
    }

    pub(super) fn is_quote_capture_shadowed(&self, name: &str, domain: CaptureDomain) -> bool {
        self.quote_frames.last().is_some_and(|frame| {
            frame
                .capture_shadows
                .iter()
                .any(|names| names.iter().any(|(d, n)| *d == domain && n == name))
        })
    }

    pub(super) fn lookup_quote_capture(
        &self,
        name: &str,
        domain: CaptureDomain,
    ) -> Option<FrozenTy> {
        if self.quote_capture_paused > 0 || self.is_quote_capture_shadowed(name, domain) {
            return None;
        }
        let ty = self
            .quote_frames
            .last()
            .and_then(|frame| frame.capture_named(name).cloned())?;
        let matches_domain = match domain {
            CaptureDomain::Type => !matches!(ty, FrozenTy::Const(_)),
            CaptureDomain::Value => matches!(ty, FrozenTy::Const(_)),
        };
        matches_domain.then_some(ty)
    }

    pub(super) fn lower_frozen_ty_as_path_segment(
        &mut self,
        ty: &FrozenTy,
        generic_args: GenericArgListId<'db>,
    ) -> Option<PathId<'db>> {
        let db = self.db();
        match ty {
            FrozenTy::HeaderParam(idx) => {
                let base = self.header_param_path(*idx);
                if generic_args.is_empty(db) {
                    Some(base)
                } else {
                    match base.kind(db) {
                        PathKind::BoundItem { item, display, .. } => {
                            Some(PathId::bound_item(db, item, generic_args, display))
                        }
                        PathKind::Ident { ident, .. } => Some(PathId::new(
                            db,
                            PathKind::Ident {
                                ident,
                                generic_args,
                            },
                            None,
                        )),
                        _ => Some(base),
                    }
                }
            }
            FrozenTy::Const(FrozenConst::HeaderParam(idx)) => Some(self.header_param_path(*idx)),
            FrozenTy::AssocTy {
                self_ty,
                trait_decl,
                trait_args,
                name,
            } => {
                let (scope, display) = self.resolve_frozen_decl_ref(trait_decl)?;
                let lowered_self = self.lower_frozen_ty(self_ty);
                let lowered_args = self.lower_frozen_generic_args(Some(trait_args.as_slice()));
                let trait_path = PathId::bound_item(db, scope, lowered_args, display);
                let trait_ref = TraitRefId::new(db, Partial::Present(trait_path));
                let qualified = PathId::new(
                    db,
                    PathKind::QualifiedType {
                        type_: lowered_self,
                        trait_: trait_ref,
                    },
                    None,
                );
                Some(PathId::new(
                    db,
                    PathKind::Ident {
                        ident: Partial::Present(IdentId::new(db, name.clone())),
                        generic_args,
                    },
                    Some(qualified),
                ))
            }
            FrozenTy::Declared { decl, args, .. } => {
                let (scope, display) = self.resolve_frozen_decl_ref(decl)?;
                let effective_args = if generic_args.is_empty(db) {
                    self.lower_frozen_generic_args(args.as_deref())
                } else {
                    generic_args
                };
                Some(PathId::bound_item(db, scope, effective_args, display))
            }
            FrozenTy::Primitive { name, args } => {
                let effective_args = if generic_args.is_empty(db) && !args.is_empty() {
                    self.lower_frozen_generic_args(Some(args.as_slice()))
                } else {
                    generic_args
                };
                Some(PathId::new(
                    db,
                    PathKind::Ident {
                        ident: Partial::Present(IdentId::new(db, name.clone())),
                        generic_args: effective_args,
                    },
                    None,
                ))
            }
            FrozenTy::Tuple(_) | FrozenTy::Array { .. } | FrozenTy::Ptr(_) | FrozenTy::Never => {
                let type_ = self.lower_frozen_ty(ty);
                Some(PathId::new(db, PathKind::TypeBase { type_ }, None))
            }
            _ => None,
        }
    }

    pub(super) fn enter_scoped_binding(&mut self, kind: ScopedBindingKind) -> usize {
        let identity = self.next_quote_frame_id();
        self.scoped_bindings
            .push(ActiveScopedBinding { kind, identity });
        identity
    }

    pub(super) fn leave_scoped_binding(&mut self) {
        self.scoped_bindings.pop();
    }

    pub(super) fn resolve_scoped_binding_identity(
        &self,
        depth: usize,
        expected_kind: Option<ScopedBindingKind>,
    ) -> Option<usize> {
        self.scoped_bindings
            .iter()
            .rev()
            .nth(depth)
            .filter(|b| expected_kind.is_none_or(|k| b.kind == k))
            .map(|b| b.identity)
    }

    fn stage_for_file(&self, file: common::file::File) -> common::ingot::Stage {
        let db = self.db();
        let top_mod = self.top_mod();
        if file.containing_ingot(db) == Some(top_mod.ingot(db)) {
            top_mod.stage(db)
        } else {
            common::ingot::Stage::Prepared
        }
    }

    pub(super) fn open_quote_template(
        &mut self,
        quote_file: &url::Url,
        quote_range: TextRange,
        producer_module: Option<TextRange>,
        producer_block: Option<TextRange>,
        holes: &[FrozenHoleValue],
        captures: &[(String, FrozenTy)],
    ) -> Option<(ast::QuoteExpr, ActiveQuoteFrame<'db>)> {
        let db = self.db();
        let file = db.workspace().get(db, quote_file)?;
        let quote_top_mod = map_file_to_mod_at_stage_impl(db, file, self.stage_for_file(file));
        let info = quote_template_info(db, file, quote_range).as_ref()?;
        let quote_expr = ast::QuoteExpr::cast(parser::SyntaxNode::new_root(info.green.clone()))?;
        let hole_nodes = crate::core::meta::quote_holes(&quote_expr);
        if hole_nodes.len() != holes.len() {
            return None;
        }
        let mapped_holes: Vec<(TextRange, FrozenHoleValue)> = hole_nodes
            .into_iter()
            .zip(holes.iter().cloned())
            .map(|(node, val)| (node.hole_range, val))
            .collect();
        let producer = AuthoredScope::producer(db, quote_top_mod, producer_module, producer_block);
        let frame_id = self.next_quote_frame_id();
        let frame = ActiveQuoteFrame {
            frame_id,
            quote_range,
            producer,
            holes: mapped_holes,
            captures: captures.to_vec(),
            capture_shadows: Vec::new(),
        };
        Some((quote_expr, frame))
    }

    pub(super) fn resolve_completed_decl(
        &self,
        request_file: &url::Url,
        request_site: common::generation::RequestSite,
        path: &[common::generation::FrozenDeclPathSegment],
    ) -> Option<(
        crate::hir_def::TopLevelMod<'db>,
        crate::hir_def::ItemKind<'db>,
    )> {
        let db = self.db();
        let file = db.workspace().get(db, request_file)?;
        let top_mod = map_file_to_mod_at_stage_impl(db, file, self.stage_for_file(file));
        let s_graph = top_mod.scope_graph(db);
        let request_mod = s_graph.items_dfs().find_map(|item| {
            let crate::hir_def::ItemKind::Mod(m) = item else {
                return None;
            };
            m.generate_request_key(db)
                .as_ref()
                .is_some_and(|k| k.site() == request_site)
                .then_some(m)
        })?;
        let mut cur_scope = request_mod.scope();
        let mut cur_item = crate::hir_def::ItemKind::Mod(request_mod);
        for seg in path {
            let mut ordinal_seen = 0u32;
            let mut found = None;
            for child in s_graph.child_items(cur_scope) {
                if child
                    .name(db)
                    .is_some_and(|n| n.data(db).as_str() == seg.name.as_str())
                {
                    if ordinal_seen == seg.ordinal {
                        found = Some(child);
                        break;
                    }
                    ordinal_seen += 1;
                }
            }
            cur_item = found?;
            cur_scope = crate::hir_def::scope_graph::ScopeId::from_item(cur_item);
        }
        Some((top_mod, cur_item))
    }

    pub(super) fn resolve_frozen_decl_ref(
        &self,
        decl: &FrozenDeclRef,
    ) -> Option<(AuthoredScope<'db>, IdentId<'db>)> {
        let db = self.db();
        match decl {
            FrozenDeclRef::Authored { file, range } => {
                let file = db.workspace().get(db, file)?;
                let top_mod = map_file_to_mod_at_stage_impl(db, file, self.stage_for_file(file));
                let name = decl_name_at_range(db, file, *range)
                    .clone()
                    .unwrap_or_else(|| "_".to_string());
                Some((
                    AuthoredScope::item(db, top_mod, *range),
                    IdentId::new(db, name),
                ))
            }
            FrozenDeclRef::Completed {
                request_file,
                request_site,
                path,
            } => {
                let (top_mod, item) =
                    self.resolve_completed_decl(request_file, *request_site, path)?;
                let name = item.name(db)?;
                let scope = AuthoredScope::new(
                    db,
                    top_mod,
                    crate::hir_def::AuthoredLocator::Completed(item),
                );
                Some((scope, name))
            }
        }
    }

    /// Reads struct shape `(is_tuple, field_names)` directly from the already-parsed
    /// syntax tree of an authored `decl` or the completed HIR of a generated `decl`,
    /// accurately distinguishing `struct Empty {}` (`is_tuple = false`) from
    /// `struct Empty()` (`is_tuple = true`).
    pub(super) fn struct_shape_from_decl(
        &self,
        decl: &FrozenDeclRef,
    ) -> Option<(bool, Vec<Option<String>>)> {
        let db = self.db();
        match decl {
            FrozenDeclRef::Authored { file, range } => {
                let file = db.workspace().get(db, file)?;
                let root = parser::SyntaxNode::new_root(parse_file_impl(db, file).root.clone());
                let node = find_node_at_range(&root, *range, SyntaxKind::Struct)?;
                let struct_ast = ast::Struct::cast(node)?;
                let is_tuple = struct_ast.fields().is_some_and(|fields| fields.is_tuple());
                let names = struct_ast
                    .fields()
                    .map(|rec| {
                        rec.into_iter()
                            .map(|f| f.name().map(|t| t.text().to_string()))
                            .collect()
                    })
                    .unwrap_or_default();
                Some((is_tuple, names))
            }
            FrozenDeclRef::Completed {
                request_file,
                request_site,
                path,
            } => {
                let (_, crate::hir_def::ItemKind::Struct(s)) =
                    self.resolve_completed_decl(request_file, *request_site, path)?
                else {
                    return None;
                };
                let fields = s.fields(db).data(db);
                let is_tuple = s.is_tuple(db);
                let names = if is_tuple {
                    vec![None; fields.len()]
                } else {
                    fields
                        .iter()
                        .map(|f| f.name.to_opt().map(|n| n.data(db).to_string()))
                        .collect()
                };
                Some((is_tuple, names))
            }
        }
    }

    /// Reads enum variant shape `(variant_name, is_record, is_tuple, field_names)`
    /// directly from the already-parsed syntax tree of an authored `decl` or the
    /// completed HIR of a generated `decl`.
    pub(super) fn enum_variant_shape_from_decl(
        &self,
        decl: &FrozenDeclRef,
        variant_index: usize,
    ) -> Option<(String, bool, bool, Vec<Option<String>>)> {
        let db = self.db();
        match decl {
            FrozenDeclRef::Authored { file, range } => {
                let file = db.workspace().get(db, file)?;
                let root = parser::SyntaxNode::new_root(parse_file_impl(db, file).root.clone());
                let node = find_node_at_range(&root, *range, SyntaxKind::Enum)?;
                let enum_ast = ast::Enum::cast(node)?;
                let variant = enum_ast.variants()?.into_iter().nth(variant_index)?;
                let name = variant.name()?.text().to_string();
                match variant.kind() {
                    ast::VariantKind::Unit => Some((name, false, false, Vec::new())),
                    ast::VariantKind::Tuple(tup) => {
                        let count = tup.into_iter().count();
                        Some((name, false, true, vec![None; count]))
                    }
                    ast::VariantKind::Record(rec) => {
                        let names = rec
                            .into_iter()
                            .map(|f| f.name().map(|t| t.text().to_string()))
                            .collect();
                        Some((name, true, false, names))
                    }
                }
            }
            FrozenDeclRef::Completed {
                request_file,
                request_site,
                path,
            } => {
                let (_, crate::hir_def::ItemKind::Enum(e)) =
                    self.resolve_completed_decl(request_file, *request_site, path)?
                else {
                    return None;
                };
                let variant = e.variants_list(db).data(db).get(variant_index)?;
                let name = variant.name.to_opt()?.data(db).to_string();
                match &variant.kind {
                    crate::hir_def::VariantKind::Unit => Some((name, false, false, Vec::new())),
                    crate::hir_def::VariantKind::Tuple(tup) => {
                        let count = tup.data(db).len();
                        Some((name, false, true, vec![None; count]))
                    }
                    crate::hir_def::VariantKind::Record(rec) => {
                        let names = rec
                            .data(db)
                            .iter()
                            .map(|f| f.name.to_opt().map(|n| n.data(db).to_string()))
                            .collect();
                        Some((name, true, false, names))
                    }
                }
            }
        }
    }

    pub(super) fn field_index_from_frozen_ref(
        &self,
        field_ref: &FrozenFieldRef,
    ) -> FieldIndex<'db> {
        let db = self.db();
        match &field_ref.owner {
            FrozenFieldOwner::Struct { decl, .. } => {
                if let Some((false, names)) = self.struct_shape_from_decl(decl)
                    && let Some(Some(name)) = names.get(field_ref.index)
                {
                    return FieldIndex::Ident(IdentId::new(db, name.clone()));
                }
            }
            FrozenFieldOwner::Variant(variant) => {
                if let Some((_, true, _, names)) =
                    self.enum_variant_shape_from_decl(&variant.decl, variant.variant_index)
                    && let Some(Some(name)) = names.get(field_ref.index)
                {
                    return FieldIndex::Ident(IdentId::new(db, name.clone()));
                }
            }
            FrozenFieldOwner::Tuple(_) => {}
        }
        FieldIndex::Index(IntegerId::new(db, BigUint::from(field_ref.index)))
    }

    pub(super) fn lower_frozen_generic_args(
        &mut self,
        args: Option<&[FrozenGenericArg]>,
    ) -> GenericArgListId<'db> {
        let db = self.db();
        let Some(args) = args else {
            return GenericArgListId::none(db);
        };
        if args.is_empty() {
            return GenericArgListId::none(db);
        }
        let lowered: Vec<_> = args
            .iter()
            .map(|arg| match arg {
                FrozenGenericArg::Type(ty) => GenericArg::Type(TypeGenericArg {
                    ty: Partial::Present(self.lower_frozen_ty(ty)),
                }),
                FrozenGenericArg::Const(c) => {
                    let body = self.lower_frozen_const_body(c);
                    GenericArg::Const(crate::hir_def::ConstGenericArg {
                        value: Partial::Present(body),
                    })
                }
            })
            .collect();
        GenericArgListId::new(db, lowered, true)
    }

    pub(super) fn lower_frozen_const_body(&mut self, c: &FrozenConst) -> Body<'db> {
        let id = self.joined_id(TrackedItemVariant::NamelessBody);
        let origin: HirOrigin<ast::Expr> = self
            .generated_origin
            .map(HirOrigin::Expanded)
            .unwrap_or_else(HirOrigin::synthetic);
        let mut b_ctxt = BodyCtxt::new(self, id);
        let expr = match c {
            FrozenConst::Value(scalar) => b_ctxt.push_frozen_scalar(scalar),
            FrozenConst::HeaderParam(idx) => {
                let path = b_ctxt.f_ctxt.header_param_path(*idx);
                b_ctxt.push_expr(Expr::Path(Partial::Present(path)), origin)
            }
        };
        b_ctxt.build(None, expr, BodyKind::Anonymous)
    }

    pub(super) fn header_param_path(&self, idx: usize) -> PathId<'db> {
        let db = self.db();
        let header_range = self
            .active_derive_header_range
            .unwrap_or_else(|| TextRange::empty(0.into()));
        let scope = AuthoredScope::generic_param(db, self.top_mod(), header_range, idx as u16);
        PathId::bound_item(
            db,
            scope,
            GenericArgListId::none(db),
            IdentId::new(db, format!("T{idx}")),
        )
    }

    pub(super) fn lower_frozen_ty(&mut self, ty: &FrozenTy) -> TypeId<'db> {
        let db = self.db();
        match ty {
            FrozenTy::Never => TypeId::new(db, TypeKind::Never),
            FrozenTy::Tuple(elems) => {
                let lowered: Vec<_> = elems
                    .iter()
                    .map(|e| Partial::Present(self.lower_frozen_ty(e)))
                    .collect();
                TupleTypeId::new(db, lowered).to_ty(db)
            }
            FrozenTy::Array { elem, len } => {
                let elem_ty = self.lower_frozen_ty(elem);
                let len_body = self.lower_frozen_const_body(len);
                TypeId::new(
                    db,
                    TypeKind::Array(Partial::Present(elem_ty), Partial::Present(len_body)),
                )
            }
            FrozenTy::Ptr(inner) => {
                let inner_ty = self.lower_frozen_ty(inner);
                TypeId::new(db, TypeKind::Ptr(Partial::Present(inner_ty)))
            }
            FrozenTy::HeaderParam(idx) => {
                let path = self.header_param_path(*idx);
                TypeId::new(db, TypeKind::Path(Partial::Present(path)))
            }
            FrozenTy::Const(fc) => {
                let body = self.lower_frozen_const_body(fc);
                TypeId::new(
                    db,
                    TypeKind::Expr(Partial::Present(body), GenericArgListId::none(db)),
                )
            }
            FrozenTy::Declared { decl, args, .. } => {
                if let Some((scope, display)) = self.resolve_frozen_decl_ref(decl) {
                    let generic_args = self.lower_frozen_generic_args(args.as_deref());
                    let path = PathId::bound_item(db, scope, generic_args, display);
                    TypeId::new(db, TypeKind::Path(Partial::Present(path)))
                } else {
                    TypeId::new(db, TypeKind::Path(Partial::Absent))
                }
            }
            FrozenTy::Primitive { name, args } => {
                let generic_args = self.lower_frozen_generic_args(if args.is_empty() {
                    None
                } else {
                    Some(args.as_slice())
                });
                let path = PathId::new(
                    db,
                    PathKind::Ident {
                        ident: Partial::Present(IdentId::new(db, name.clone())),
                        generic_args,
                    },
                    None,
                );
                TypeId::new(db, TypeKind::Path(Partial::Present(path)))
            }
            FrozenTy::AssocTy {
                self_ty,
                trait_decl,
                trait_args,
                name,
            } => {
                let lowered_self = self.lower_frozen_ty(self_ty);
                let trait_path = if let Some((scope, display)) =
                    self.resolve_frozen_decl_ref(trait_decl)
                {
                    let lowered_args = self.lower_frozen_generic_args(if trait_args.is_empty() {
                        None
                    } else {
                        Some(trait_args.as_slice())
                    });
                    Partial::Present(PathId::bound_item(db, scope, lowered_args, display))
                } else {
                    Partial::Absent
                };
                let trait_ref = TraitRefId::new(db, trait_path);
                let qualified = PathId::new(
                    db,
                    PathKind::QualifiedType {
                        type_: lowered_self,
                        trait_: trait_ref,
                    },
                    None,
                )
                .push_str(db, name);
                TypeId::new(db, TypeKind::Path(Partial::Present(qualified)))
            }
        }
    }

    pub(super) fn lower_frozen_ty_code(&mut self, code: &FrozenCode) -> TypeId<'db> {
        let db = self.db();
        match code {
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return TypeId::new(db, TypeKind::Path(Partial::Absent));
                };
                self.quote_frames.push(frame);
                let ty = quote_expr
                    .type_list()
                    .and_then(|list| list.into_iter().next())
                    .map(|t| TypeId::lower_ast(self, t))
                    .unwrap_or_else(|| TypeId::new(db, TypeKind::Path(Partial::Absent)));
                self.quote_frames.pop();
                ty
            }
            FrozenCode::BindScoped { binder, body } => {
                self.enter_scoped_binding(*binder);
                let ty = self.lower_frozen_ty_code(body);
                self.leave_scoped_binding();
                ty
            }
            _ => TypeId::new(db, TypeKind::Path(Partial::Absent)),
        }
    }

    pub(super) fn lower_frozen_ty_list(&mut self, code: &FrozenCode, out: &mut Vec<TypeId<'db>>) {
        match code {
            FrozenCode::Empty { .. } => {}
            FrozenCode::Concat { parts, .. } => {
                for part in parts {
                    self.lower_frozen_ty_list(part, out);
                }
            }
            FrozenCode::BindScoped { binder, body } => {
                self.enter_scoped_binding(*binder);
                self.lower_frozen_ty_list(body, out);
                self.leave_scoped_binding();
            }
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return;
                };
                self.quote_frames.push(frame);
                if let Some(ty_list) = quote_expr.type_list() {
                    for ty in ty_list {
                        out.push(TypeId::lower_ast(self, ty));
                    }
                }
                self.quote_frames.pop();
            }
            _ => {}
        }
    }

    /// Lowers a `FrozenCode` of `CodeKind::Where` directly into `WhereClausePredicate`s.
    pub(super) fn lower_frozen_where_code(
        &mut self,
        code: &FrozenCode,
        out: &mut Vec<WhereClausePredicate<'db>>,
    ) {
        match code {
            FrozenCode::Empty { .. } => {}
            FrozenCode::Concat { parts, .. } => {
                for part in parts {
                    self.lower_frozen_where_code(part, out);
                }
            }
            FrozenCode::BindScoped { binder, body } => {
                self.enter_scoped_binding(*binder);
                self.lower_frozen_where_code(body, out);
                self.leave_scoped_binding();
            }
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return;
                };
                self.quote_frames.push(frame);
                if let Some(quote_where) = quote_expr.where_clause() {
                    let mut const_idx = out
                        .iter()
                        .filter(|p| matches!(p, WhereClausePredicate::Const(_)))
                        .count() as u32;
                    if let Some(wc) = quote_where
                        .syntax()
                        .children()
                        .find_map(ast::WhereClause::cast)
                    {
                        for pred in wc.iter() {
                            match pred.kind() {
                                ast::WherePredicateKind::Type(pred) => {
                                    out.push(WhereClausePredicate::Type(
                                        crate::hir_def::WherePredicate::lower_ast(self, pred),
                                    ));
                                }
                                ast::WherePredicateKind::Const(pred) => {
                                    let body = Body::lower_ast_with_variant(
                                        self,
                                        pred.expr(),
                                        None,
                                        TrackedItemVariant::WhereConstPredicate(const_idx),
                                        BodyKind::Anonymous,
                                    );
                                    const_idx += 1;
                                    out.push(WhereClausePredicate::Const(body));
                                }
                                ast::WherePredicateKind::Hole(hole) => {
                                    if let Some(FrozenHoleValue::Code(nested)) =
                                        self.lookup_quote_hole(hole.syntax().text_range())
                                    {
                                        self.lower_frozen_where_code(&nested, out);
                                        const_idx = out
                                            .iter()
                                            .filter(|p| matches!(p, WhereClausePredicate::Const(_)))
                                            .count()
                                            as u32;
                                    }
                                }
                            }
                        }
                    }
                }
                self.quote_frames.pop();
            }
            _ => {}
        }
    }

    /// Lowers a `FrozenCode` of `CodeKind::Item` directly into `ImplTrait` members
    /// (`AssocTyDef`, `AssocConstDef`, `AssocRow`, `Func`), guarding against duplicate
    /// function names between `interface` and `derive`.
    pub(super) fn lower_frozen_impl_trait_items(
        &mut self,
        code: &FrozenCode,
        out_types: &mut Vec<AssocTyDef<'db>>,
        out_consts: &mut Vec<AssocConstDef<'db>>,
        out_rows: &mut Vec<AssocRow<'db>>,
        seen_funcs: &mut FxHashSet<IdentId<'db>>,
        skip_bodyless_funcs: bool,
    ) {
        match code {
            FrozenCode::Empty { .. } => {}
            FrozenCode::Concat { parts, .. } => {
                for part in parts {
                    self.lower_frozen_impl_trait_items(
                        part,
                        out_types,
                        out_consts,
                        out_rows,
                        seen_funcs,
                        skip_bodyless_funcs,
                    );
                }
            }
            FrozenCode::BindScoped { binder, body } => {
                self.enter_scoped_binding(*binder);
                self.lower_frozen_impl_trait_items(
                    body,
                    out_types,
                    out_consts,
                    out_rows,
                    seen_funcs,
                    skip_bodyless_funcs,
                );
                self.leave_scoped_binding();
            }
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return;
                };
                self.quote_frames.push(frame);
                self.lower_quote_impl_items(
                    &quote_expr,
                    out_types,
                    out_consts,
                    out_rows,
                    seen_funcs,
                    skip_bodyless_funcs,
                );
                self.quote_frames.pop();
            }
            _ => {}
        }
    }

    fn lower_quote_impl_items(
        &mut self,
        quote_expr: &ast::QuoteExpr,
        out_types: &mut Vec<AssocTyDef<'db>>,
        out_consts: &mut Vec<AssocConstDef<'db>>,
        out_rows: &mut Vec<AssocRow<'db>>,
        seen_funcs: &mut FxHashSet<IdentId<'db>>,
        skip_bodyless_funcs: bool,
    ) {
        if let Some(item_list) = quote_expr.item_list() {
            for item in item_list {
                self.lower_quoted_single_item(
                    item,
                    out_types,
                    out_consts,
                    out_rows,
                    seen_funcs,
                    skip_bodyless_funcs,
                );
            }
            return;
        }
        if let Some(block) = quote_expr.block() {
            for child in block.syntax().children() {
                if let Some(item) = ast::Item::cast(child.clone()) {
                    self.lower_quoted_single_item(
                        item,
                        out_types,
                        out_consts,
                        out_rows,
                        seen_funcs,
                        skip_bodyless_funcs,
                    );
                } else if let Some(trait_item) = ast::TraitItem::cast(child.clone()) {
                    self.lower_quoted_trait_item(
                        trait_item,
                        out_types,
                        out_consts,
                        out_rows,
                        seen_funcs,
                        skip_bodyless_funcs,
                    );
                } else if let Some(hole) = ast::QuoteHole::cast(child.clone()) {
                    if let Some(FrozenHoleValue::Code(nested)) =
                        self.lookup_quote_hole(hole.syntax().text_range())
                    {
                        self.lower_frozen_impl_trait_items(
                            &nested,
                            out_types,
                            out_consts,
                            out_rows,
                            seen_funcs,
                            skip_bodyless_funcs,
                        );
                    }
                } else if let Some(hole) = ast::QuoteHoleExpr::cast(child)
                    && let Some(FrozenHoleValue::Code(nested)) =
                        self.lookup_quote_hole(hole.syntax().text_range())
                {
                    self.lower_frozen_impl_trait_items(
                        &nested,
                        out_types,
                        out_consts,
                        out_rows,
                        seen_funcs,
                        skip_bodyless_funcs,
                    );
                }
            }
        }
    }

    fn lower_quoted_trait_item(
        &mut self,
        trait_item: ast::TraitItem,
        out_types: &mut Vec<AssocTyDef<'db>>,
        out_consts: &mut Vec<AssocConstDef<'db>>,
        out_rows: &mut Vec<AssocRow<'db>>,
        seen_funcs: &mut FxHashSet<IdentId<'db>>,
        skip_bodyless_funcs: bool,
    ) {
        match trait_item.kind() {
            ast::TraitItemKind::Func(func_ast) => {
                if skip_bodyless_funcs && func_ast.body().is_none() {
                    return;
                }
                let name = func_ast.sig().name().map(|t| IdentId::lower_token(self, t));
                if let Some(n) = name
                    && !seen_funcs.insert(n)
                {
                    return;
                }
                Func::lower_ast(self, func_ast);
            }
            ast::TraitItemKind::Type(t) => {
                let def = AssocTyDef::lower_ast(self, t);
                if !out_types.iter().any(|existing| existing.name == def.name) {
                    out_types.push(def);
                }
            }
            ast::TraitItemKind::Const(c) => {
                let def = AssocConstDef::lower_ast(self, c);
                if !out_consts.iter().any(|existing| existing.name == def.name) {
                    out_consts.push(def);
                }
            }
            ast::TraitItemKind::Uses(row) => out_rows.push(AssocRow::lower_ast(self, row)),
            ast::TraitItemKind::Shape(shape) => {
                let def = AssocTyDef::lower_shape_ast(self, shape);
                if !out_types.iter().any(|existing| existing.name == def.name) {
                    out_types.push(def);
                }
            }
        }
    }

    fn lower_quoted_single_item(
        &mut self,
        item: ast::Item,
        out_types: &mut Vec<AssocTyDef<'db>>,
        out_consts: &mut Vec<AssocConstDef<'db>>,
        out_rows: &mut Vec<AssocRow<'db>>,
        seen_funcs: &mut FxHashSet<IdentId<'db>>,
        skip_bodyless_funcs: bool,
    ) {
        match item.kind() {
            Some(ast::ItemKind::Func(func_ast)) => {
                if skip_bodyless_funcs && func_ast.body().is_none() {
                    return;
                }
                let name = func_ast.sig().name().map(|t| IdentId::lower_token(self, t));
                if let Some(n) = name
                    && !seen_funcs.insert(n)
                {
                    return;
                }
                Func::lower_ast(self, func_ast);
            }
            Some(ast::ItemKind::TypeAlias(alias)) => {
                let name = IdentId::lower_token_partial(self, alias.alias());
                let ty = TypeId::lower_ast_partial(self, alias.ty());
                if !out_types.iter().any(|existing| existing.name == name) {
                    out_types.push(AssocTyDef {
                        attributes: crate::hir_def::AttrListId::lower_ast_opt(
                            self,
                            alias.attr_list(),
                        ),
                        name,
                        type_ref: ty,
                        is_shape: false,
                    });
                }
            }
            Some(ast::ItemKind::Const(const_ast)) => {
                let name = IdentId::lower_token_partial(self, const_ast.name());
                let ty = TypeId::lower_ast_partial(self, const_ast.ty());
                let value = const_ast
                    .value()
                    .map(|val| Body::lower_ast_nameless(self, val))
                    .into();
                if !out_consts.iter().any(|existing| existing.name == name) {
                    out_consts.push(AssocConstDef {
                        attributes: crate::hir_def::AttrListId::lower_ast_opt(
                            self,
                            const_ast.attr_list(),
                        ),
                        vis: super::lower_visibility(&const_ast),
                        name,
                        ty,
                        value,
                    });
                }
            }
            _ => {
                for child in item.syntax().children() {
                    if matches!(
                        child.kind(),
                        SyntaxKind::QuoteHole | SyntaxKind::QuoteHoleExpr
                    ) && let Some(FrozenHoleValue::Code(nested)) =
                        self.lookup_quote_hole(child.text_range())
                    {
                        self.lower_frozen_impl_trait_items(
                            &nested,
                            out_types,
                            out_consts,
                            out_rows,
                            seen_funcs,
                            skip_bodyless_funcs,
                        );
                    }
                }
            }
        }
    }
}

impl<'db> BodyCtxt<'_, 'db> {
    fn gen_origin(&self) -> HirOrigin<ast::Expr> {
        self.f_ctxt
            .generated_origin
            .map(HirOrigin::Expanded)
            .unwrap_or_else(HirOrigin::synthetic)
    }

    fn gen_pat_origin(&self) -> HirOrigin<ast::Pat> {
        self.f_ctxt
            .generated_origin
            .map(HirOrigin::Expanded)
            .unwrap_or_else(HirOrigin::synthetic)
    }

    fn gen_stmt_origin(&self) -> HirOrigin<ast::Stmt> {
        self.f_ctxt
            .generated_origin
            .map(HirOrigin::Expanded)
            .unwrap_or_else(HirOrigin::synthetic)
    }

    pub(super) fn push_frozen_scalar(&mut self, scalar: &FrozenScalar) -> ExprId {
        let db = self.f_ctxt.db();
        let origin = self.gen_origin();
        match scalar {
            FrozenScalar::Bool(b) => self.push_expr(Expr::Lit(LitKind::Bool(*b)), origin),
            FrozenScalar::Int {
                negative,
                bytes,
                primitive,
            } => {
                let mag = BigUint::from_bytes_be(bytes);
                let lit = self.push_expr(
                    Expr::Lit(LitKind::Int(IntegerId::new(db, mag))),
                    origin.clone(),
                );
                let val_expr = if *negative {
                    self.push_expr(
                        Expr::Un(lit, crate::hir_def::expr::UnOp::Minus),
                        origin.clone(),
                    )
                } else {
                    lit
                };
                if matches!(
                    primitive.as_str(),
                    "u8" | "u16"
                        | "u32"
                        | "u64"
                        | "u128"
                        | "u256"
                        | "usize"
                        | "i8"
                        | "i16"
                        | "i32"
                        | "i64"
                        | "i128"
                        | "i256"
                        | "isize"
                ) {
                    let prim_ty = TypeId::new(
                        db,
                        TypeKind::Path(Partial::Present(PathId::from_str(db, primitive))),
                    );
                    self.push_expr(Expr::Cast(val_expr, Partial::Present(prim_ty)), origin)
                } else {
                    val_expr
                }
            }
        }
    }

    pub(super) fn lower_frozen_hole_expr(&mut self, hole: &FrozenHoleValue) -> ExprId {
        let db = self.f_ctxt.db();
        let origin = self.gen_origin();
        match hole {
            FrozenHoleValue::Scalar(scalar) => self.push_frozen_scalar(scalar),
            FrozenHoleValue::Ident(ident) => {
                let path = PathId::from_str(db, &ident.spelling);
                self.push_expr(Expr::Path(Partial::Present(path)), origin)
            }
            FrozenHoleValue::Code(code) => self.lower_frozen_expr_code(code),
            FrozenHoleValue::Type(ty) => match ty {
                FrozenTy::Declared { decl, args, .. } => {
                    if let Some((scope, display)) = self.f_ctxt.resolve_frozen_decl_ref(decl) {
                        let generic_args = self.f_ctxt.lower_frozen_generic_args(args.as_deref());
                        let path = PathId::bound_item(db, scope, generic_args, display);
                        return self.push_expr(Expr::Path(Partial::Present(path)), origin);
                    }
                    self.push_invalid_expr(origin)
                }
                FrozenTy::HeaderParam(idx) => {
                    let path = self.f_ctxt.header_param_path(*idx);
                    self.push_expr(Expr::Path(Partial::Present(path)), origin)
                }
                FrozenTy::Primitive { name, args } => {
                    let generic_args = self.f_ctxt.lower_frozen_generic_args(if args.is_empty() {
                        None
                    } else {
                        Some(args.as_slice())
                    });
                    let path = PathId::new(
                        db,
                        PathKind::Ident {
                            ident: Partial::Present(IdentId::new(db, name.clone())),
                            generic_args,
                        },
                        None,
                    );
                    self.push_expr(Expr::Path(Partial::Present(path)), origin)
                }
                FrozenTy::AssocTy {
                    self_ty,
                    trait_decl,
                    trait_args,
                    name,
                } => {
                    let lowered_self = self.f_ctxt.lower_frozen_ty(self_ty);
                    let trait_path = if let Some((scope, display)) =
                        self.f_ctxt.resolve_frozen_decl_ref(trait_decl)
                    {
                        let lowered_args =
                            self.f_ctxt
                                .lower_frozen_generic_args(if trait_args.is_empty() {
                                    None
                                } else {
                                    Some(trait_args.as_slice())
                                });
                        Partial::Present(PathId::bound_item(db, scope, lowered_args, display))
                    } else {
                        Partial::Absent
                    };
                    let trait_ref = TraitRefId::new(db, trait_path);
                    let qualified = PathId::new(
                        db,
                        PathKind::QualifiedType {
                            type_: lowered_self,
                            trait_: trait_ref,
                        },
                        None,
                    )
                    .push_str(db, name);
                    self.push_expr(Expr::Path(Partial::Present(qualified)), origin)
                }
                _ => self.push_invalid_expr(origin),
            },
            FrozenHoleValue::Field(_) => self.push_invalid_expr(origin),
        }
    }

    pub(super) fn lower_frozen_expr_code(&mut self, code: &FrozenCode) -> ExprId {
        let db = self.f_ctxt.db();
        let origin = self.gen_origin();
        match code {
            FrozenCode::Empty { .. } => self.push_expr(Expr::Tuple(Vec::new()), origin),
            FrozenCode::StringLiteral(text) => self.push_expr(
                Expr::Lit(LitKind::String(StringId::new(db, text.clone()))),
                origin,
            ),
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.f_ctxt.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return self.push_invalid_expr(origin);
                };
                self.f_ctxt.quote_frames.push(frame);
                let expr_id = if let Some(block) = quote_expr.block() {
                    let block_expr =
                        ast::Expr::cast(block.syntax().clone()).expect("BlockExpr is an Expr");
                    Expr::lower_ast(self, block_expr)
                } else {
                    self.push_invalid_expr(origin)
                };
                self.f_ctxt.quote_frames.pop();
                expr_id
            }
            FrozenCode::BindScoped { binder, body } => {
                self.f_ctxt.enter_scoped_binding(*binder);
                let expr_id = self.lower_frozen_expr_code(body);
                self.f_ctxt.leave_scoped_binding();
                expr_id
            }
            FrozenCode::ScopedBinding {
                binder,
                depth,
                label,
                declaration: false,
            } => {
                let Some(identity) = self
                    .f_ctxt
                    .resolve_scoped_binding_identity(*depth, Some(*binder))
                else {
                    return self.push_invalid_expr(origin);
                };
                let path = PathId::from_str(db, &format!("__fe_s{identity}_{}", label.spelling));
                self.push_expr(Expr::Path(Partial::Present(path)), origin)
            }
            FrozenCode::PatScopeField { depth, field } => {
                let Some(identity) = self.f_ctxt.resolve_scoped_binding_identity(*depth, None)
                else {
                    return self.push_invalid_expr(origin);
                };
                let path = PathId::from_str(db, &format!("__fe_pf{identity}_{}", field.index));
                self.push_expr(Expr::Path(Partial::Present(path)), origin)
            }
            FrozenCode::ConstructType { ty, inits } => self.lower_construct_type(ty, inits),
            FrozenCode::ConstructVariant { variant, inits } => {
                self.lower_construct_variant(variant, inits)
            }
            FrozenCode::Concat {
                kind: FrozenCodeKind::Stmts,
                ..
            } => {
                self.f_ctxt.enter_block_scope();
                let mut stmts = Vec::new();
                self.lower_frozen_stmts_into(code, &mut stmts);
                let block_id = self.push_expr(Expr::Block(stmts, BlockKind::Normal), origin);
                self.f_ctxt.leave_block_scope(block_id);
                block_id
            }
            FrozenCode::Concat {
                kind: FrozenCodeKind::Expr,
                parts,
            } => {
                if parts.len() == 1 {
                    self.lower_frozen_expr_code(&parts[0])
                } else {
                    self.f_ctxt.enter_block_scope();
                    let stmt_origin = self.gen_stmt_origin();
                    let stmts = parts
                        .iter()
                        .map(|part| {
                            let e = self.lower_frozen_expr_code(part);
                            self.push_stmt(Stmt::Expr(e), stmt_origin.clone())
                        })
                        .collect();
                    let block_id = self.push_expr(Expr::Block(stmts, BlockKind::Normal), origin);
                    self.f_ctxt.leave_block_scope(block_id);
                    block_id
                }
            }
            _ => self.push_invalid_expr(origin),
        }
    }

    fn lower_construct_type(&mut self, ty: &FrozenTy, inits: &[FrozenCode]) -> ExprId {
        let db = self.f_ctxt.db();
        let origin = self.gen_origin();
        let lowered_inits: Vec<ExprId> = inits
            .iter()
            .map(|init| self.lower_frozen_expr_code(init))
            .collect();
        match ty {
            FrozenTy::Tuple(_) => self.push_expr(Expr::Tuple(lowered_inits), origin),
            FrozenTy::Declared { decl, args, .. } => {
                let Some((scope, display)) = self.f_ctxt.resolve_frozen_decl_ref(decl) else {
                    return self.push_invalid_expr(origin);
                };
                let generic_args = self.f_ctxt.lower_frozen_generic_args(args.as_deref());
                let path = PathId::bound_item(db, scope, generic_args, display);
                let (is_tuple, field_names) = self
                    .f_ctxt
                    .struct_shape_from_decl(decl)
                    .unwrap_or((false, Vec::new()));
                if is_tuple {
                    let callee = self.push_expr(Expr::Path(Partial::Present(path)), origin.clone());
                    let call_args = lowered_inits
                        .into_iter()
                        .map(|expr| CallArg { label: None, expr })
                        .collect();
                    self.push_expr(Expr::Call(callee, call_args), origin)
                } else {
                    let fields = lowered_inits
                        .into_iter()
                        .enumerate()
                        .map(|(i, expr)| {
                            let label = field_names
                                .get(i)
                                .and_then(|n| n.as_ref())
                                .map(|n| IdentId::new(db, n.clone()));
                            Field { label, expr }
                        })
                        .collect();
                    self.push_expr(Expr::RecordInit(Partial::Present(path), fields), origin)
                }
            }
            _ => self.push_invalid_expr(origin),
        }
    }

    fn lower_construct_variant(
        &mut self,
        variant: &FrozenVariantRef,
        inits: &[FrozenCode],
    ) -> ExprId {
        let db = self.f_ctxt.db();
        let origin = self.gen_origin();
        let Some((scope, display)) = self.f_ctxt.resolve_frozen_decl_ref(&variant.decl) else {
            return self.push_invalid_expr(origin);
        };
        let Some((variant_name, is_record, is_tuple, field_names)) = self
            .f_ctxt
            .enum_variant_shape_from_decl(&variant.decl, variant.variant_index)
        else {
            return self.push_invalid_expr(origin);
        };
        let generic_args = self
            .f_ctxt
            .lower_frozen_generic_args(variant.args.as_deref());
        let path = PathId::bound_item(db, scope, generic_args, display).push_str(db, &variant_name);
        let lowered_inits: Vec<ExprId> = inits
            .iter()
            .map(|init| self.lower_frozen_expr_code(init))
            .collect();
        if !is_record && !is_tuple {
            self.push_expr(Expr::Path(Partial::Present(path)), origin)
        } else if is_tuple {
            let callee = self.push_expr(Expr::Path(Partial::Present(path)), origin.clone());
            let call_args = lowered_inits
                .into_iter()
                .map(|expr| CallArg { label: None, expr })
                .collect();
            self.push_expr(Expr::Call(callee, call_args), origin)
        } else {
            let fields = lowered_inits
                .into_iter()
                .enumerate()
                .map(|(i, expr)| {
                    let label = field_names
                        .get(i)
                        .and_then(|n| n.as_ref())
                        .map(|n| IdentId::new(db, n.clone()));
                    Field { label, expr }
                })
                .collect();
            self.push_expr(Expr::RecordInit(Partial::Present(path), fields), origin)
        }
    }

    pub(super) fn lower_frozen_stmts_into(&mut self, code: &FrozenCode, out: &mut Vec<StmtId>) {
        match code {
            FrozenCode::Empty { .. } => {}
            FrozenCode::Concat { parts, .. } => {
                for part in parts {
                    self.lower_frozen_stmts_into(part, out);
                }
            }
            FrozenCode::BindScoped { binder, body } => {
                self.f_ctxt.enter_scoped_binding(*binder);
                self.lower_frozen_stmts_into(body, out);
                self.f_ctxt.leave_scoped_binding();
            }
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.f_ctxt.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return;
                };
                self.f_ctxt.quote_frames.push(frame);
                if let Some(block) = quote_expr.block() {
                    for stmt in block.stmts() {
                        self.lower_stmt_or_splice(stmt, out);
                    }
                } else {
                    for child in quote_expr.syntax().children() {
                        if child.kind() == SyntaxKind::QuoteStmtList {
                            for stmt_node in child.children() {
                                if let Some(stmt) = ast::Stmt::cast(stmt_node.clone()) {
                                    self.lower_stmt_or_splice(stmt, out);
                                } else if matches!(
                                    stmt_node.kind(),
                                    SyntaxKind::QuoteHole | SyntaxKind::QuoteHoleExpr
                                ) && let Some(FrozenHoleValue::Code(nested)) =
                                    self.f_ctxt.lookup_quote_hole(stmt_node.text_range())
                                {
                                    self.lower_frozen_stmts_into(&nested, out);
                                }
                            }
                        }
                    }
                }
                self.f_ctxt.quote_frames.pop();
            }
            _ => {
                let expr_id = self.lower_frozen_expr_code(code);
                let origin = self.gen_stmt_origin();
                out.push(self.push_stmt(Stmt::Expr(expr_id), origin));
            }
        }
    }

    pub(super) fn lower_stmt_or_splice(&mut self, stmt: ast::Stmt, out: &mut Vec<StmtId>) {
        if let ast::StmtKind::Expr(expr_stmt) = stmt.kind()
            && let Some(expr) = expr_stmt.expr()
            && let ast::ExprKind::QuoteHole(hole) = expr.kind()
            && let Some(FrozenHoleValue::Code(code)) =
                self.f_ctxt.lookup_quote_hole(hole.syntax().text_range())
            && code.kind() == FrozenCodeKind::Stmts
        {
            self.lower_frozen_stmts_into(&code, out);
            return;
        }
        out.push(Stmt::push_to_body(self, stmt));
    }

    pub(super) fn lower_frozen_pat_hole(&mut self, hole: &FrozenHoleValue) -> PatId {
        let db = self.f_ctxt.db();
        let origin = self.gen_pat_origin();
        match hole {
            FrozenHoleValue::Ident(ident) => {
                let path = PathId::from_str(db, &ident.spelling);
                self.push_pat(
                    Pat::Path(Partial::Present(path), BindingMarker::Plain),
                    origin,
                )
            }
            FrozenHoleValue::Code(code) => self.lower_frozen_pat_code(code),
            _ => self.push_pat(Pat::WildCard, origin),
        }
    }

    pub(super) fn lower_frozen_pat_code(&mut self, code: &FrozenCode) -> PatId {
        let db = self.f_ctxt.db();
        let origin = self.gen_pat_origin();
        match code {
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.f_ctxt.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return self.push_pat(Pat::WildCard, origin);
                };
                self.f_ctxt.quote_frames.push(frame);
                let pat = quote_expr
                    .pattern()
                    .map(|p| Pat::lower_ast(self, p))
                    .unwrap_or_else(|| self.push_pat(Pat::WildCard, origin));
                self.f_ctxt.quote_frames.pop();
                pat
            }
            FrozenCode::BindScoped { binder, body } => {
                self.f_ctxt.enter_scoped_binding(*binder);
                let pat = self.lower_frozen_pat_code(body);
                self.f_ctxt.leave_scoped_binding();
                pat
            }
            FrozenCode::ScopedBinding {
                binder,
                depth,
                label,
                declaration: true,
            } => {
                let Some(identity) = self
                    .f_ctxt
                    .resolve_scoped_binding_identity(*depth, Some(*binder))
                else {
                    return self.push_pat(Pat::WildCard, origin);
                };
                let path = PathId::from_str(db, &format!("__fe_s{identity}_{}", label.spelling));
                self.push_pat(
                    Pat::Path(Partial::Present(path), BindingMarker::Plain),
                    origin,
                )
            }
            FrozenCode::PatScopePat {
                depth,
                subject,
                mode,
            } => {
                let Some(identity) = self.f_ctxt.resolve_scoped_binding_identity(*depth, None)
                else {
                    return self.push_pat(Pat::WildCard, origin);
                };
                let marker = match mode {
                    FrozenPatBindMode::Ref => BindingMarker::Ref,
                    FrozenPatBindMode::Own => BindingMarker::Plain,
                };
                self.lower_pat_scope_pat(identity, subject, marker)
            }
            _ => self.push_pat(Pat::WildCard, origin),
        }
    }

    fn lower_pat_scope_pat(
        &mut self,
        identity: usize,
        subject: &FrozenPatSubject,
        marker: BindingMarker,
    ) -> PatId {
        let db = self.f_ctxt.db();
        let origin = self.gen_pat_origin();
        match subject {
            FrozenPatSubject::Type(FrozenTy::Tuple(elems)) => {
                let pats = (0..elems.len())
                    .map(|i| {
                        let path = PathId::from_str(db, &format!("__fe_pf{identity}_{i}"));
                        self.push_pat(Pat::Path(Partial::Present(path), marker), origin.clone())
                    })
                    .collect();
                self.push_pat(Pat::Tuple(pats), origin)
            }
            FrozenPatSubject::Type(FrozenTy::Declared { decl, args, .. }) => {
                let Some((scope, display)) = self.f_ctxt.resolve_frozen_decl_ref(decl) else {
                    return self.push_pat(Pat::WildCard, origin);
                };
                let generic_args = self.f_ctxt.lower_frozen_generic_args(args.as_deref());
                let path = PathId::bound_item(db, scope, generic_args, display);
                let (is_tuple, field_names) = self
                    .f_ctxt
                    .struct_shape_from_decl(decl)
                    .unwrap_or((false, Vec::new()));
                if is_tuple {
                    let pats = (0..field_names.len())
                        .map(|i| {
                            let p = PathId::from_str(db, &format!("__fe_pf{identity}_{i}"));
                            self.push_pat(Pat::Path(Partial::Present(p), marker), origin.clone())
                        })
                        .collect();
                    self.push_pat(Pat::PathTuple(Partial::Present(path), pats), origin)
                } else {
                    let fields = field_names
                        .iter()
                        .enumerate()
                        .map(|(i, name)| {
                            let label = name.as_ref().map(|n| IdentId::new(db, n.clone())).into();
                            let p = PathId::from_str(db, &format!("__fe_pf{identity}_{i}"));
                            let pat = self
                                .push_pat(Pat::Path(Partial::Present(p), marker), origin.clone());
                            RecordPatField { label, pat }
                        })
                        .collect();
                    self.push_pat(Pat::Record(Partial::Present(path), fields), origin)
                }
            }
            FrozenPatSubject::Variant(variant) => {
                let Some((scope, display)) = self.f_ctxt.resolve_frozen_decl_ref(&variant.decl)
                else {
                    return self.push_pat(Pat::WildCard, origin);
                };
                let Some((variant_name, is_record, is_tuple, field_names)) = self
                    .f_ctxt
                    .enum_variant_shape_from_decl(&variant.decl, variant.variant_index)
                else {
                    return self.push_pat(Pat::WildCard, origin);
                };
                let generic_args = self
                    .f_ctxt
                    .lower_frozen_generic_args(variant.args.as_deref());
                let path = PathId::bound_item(db, scope, generic_args, display)
                    .push_str(db, &variant_name);
                if !is_record && !is_tuple {
                    self.push_pat(
                        Pat::Path(Partial::Present(path), BindingMarker::Plain),
                        origin,
                    )
                } else if is_tuple {
                    let pats = (0..field_names.len())
                        .map(|i| {
                            let p = PathId::from_str(db, &format!("__fe_pf{identity}_{i}"));
                            self.push_pat(Pat::Path(Partial::Present(p), marker), origin.clone())
                        })
                        .collect();
                    self.push_pat(Pat::PathTuple(Partial::Present(path), pats), origin)
                } else {
                    let fields = field_names
                        .iter()
                        .enumerate()
                        .map(|(i, name)| {
                            let label = name.as_ref().map(|n| IdentId::new(db, n.clone())).into();
                            let p = PathId::from_str(db, &format!("__fe_pf{identity}_{i}"));
                            let pat = self
                                .push_pat(Pat::Path(Partial::Present(p), marker), origin.clone());
                            RecordPatField { label, pat }
                        })
                        .collect();
                    self.push_pat(Pat::Record(Partial::Present(path), fields), origin)
                }
            }
            _ => self.push_pat(Pat::WildCard, origin),
        }
    }

    pub(super) fn lower_frozen_arms_into(&mut self, code: &FrozenCode, out: &mut Vec<MatchArm>) {
        match code {
            FrozenCode::Empty { .. } => {}
            FrozenCode::Concat { parts, .. } => {
                for part in parts {
                    self.lower_frozen_arms_into(part, out);
                }
            }
            FrozenCode::BindScoped { binder, body } => {
                self.f_ctxt.enter_scoped_binding(*binder);
                self.lower_frozen_arms_into(body, out);
                self.f_ctxt.leave_scoped_binding();
            }
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.f_ctxt.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return;
                };
                self.f_ctxt.quote_frames.push(frame);
                if let Some(arm_list) = quote_expr.arm_list() {
                    self.lower_match_arm_list(&arm_list, out);
                }
                self.f_ctxt.quote_frames.pop();
            }
            _ => {}
        }
    }

    pub(super) fn lower_match_arm_list(
        &mut self,
        arms: &ast::MatchArmList,
        out: &mut Vec<MatchArm>,
    ) {
        for child in arms.syntax().children() {
            if let Some(hole) = ast::QuoteHoleArm::cast(child.clone()) {
                if let Some(FrozenHoleValue::Code(code)) =
                    self.f_ctxt.lookup_quote_hole(hole.syntax().text_range())
                {
                    self.lower_frozen_arms_into(&code, out);
                }
            } else if let Some(arm) = ast::MatchArm::cast(child) {
                out.push(MatchArm::lower_ast(self, arm));
            }
        }
    }

    pub(super) fn lower_frozen_init_exprs_into(
        &mut self,
        code: &FrozenCode,
        out: &mut Vec<ExprId>,
    ) {
        match code {
            FrozenCode::Empty { .. } => {}
            FrozenCode::InitList(parts) | FrozenCode::Concat { parts, .. } => {
                for part in parts {
                    self.lower_frozen_init_exprs_into(part, out);
                }
            }
            FrozenCode::BindScoped { binder, body } => {
                self.f_ctxt.enter_scoped_binding(*binder);
                self.lower_frozen_init_exprs_into(body, out);
                self.f_ctxt.leave_scoped_binding();
            }
            other => {
                out.push(self.lower_frozen_expr_code(other));
            }
        }
    }

    pub(super) fn lower_frozen_pat_fields_into(
        &mut self,
        code: &FrozenCode,
        out: &mut Vec<RecordPatField<'db>>,
    ) {
        match code {
            FrozenCode::Empty { .. } => {}
            FrozenCode::Concat { parts, .. } => {
                for part in parts {
                    self.lower_frozen_pat_fields_into(part, out);
                }
            }
            FrozenCode::BindScoped { binder, body } => {
                self.f_ctxt.enter_scoped_binding(*binder);
                self.lower_frozen_pat_fields_into(body, out);
                self.f_ctxt.leave_scoped_binding();
            }
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.f_ctxt.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return;
                };
                self.f_ctxt.quote_frames.push(frame);
                if let Some(pat_fields) = quote_expr
                    .syntax()
                    .children()
                    .find_map(ast::RecordPatFieldList::cast)
                {
                    for child in pat_fields.syntax().children() {
                        if let Some(hole) = ast::QuoteHole::cast(child.clone()) {
                            if let Some(FrozenHoleValue::Code(nested)) =
                                self.f_ctxt.lookup_quote_hole(hole.syntax().text_range())
                            {
                                self.lower_frozen_pat_fields_into(&nested, out);
                            }
                        } else if let Some(field) = ast::RecordPatField::cast(child) {
                            out.push(RecordPatField::lower_ast(self, &field));
                        }
                    }
                }
                self.f_ctxt.quote_frames.pop();
            }
            _ => {}
        }
    }
}

impl<'db> FileLowerCtxt<'db> {
    pub(super) fn lower_frozen_ty_list_into(
        &mut self,
        code: &FrozenCode,
        out: &mut Vec<Partial<TypeId<'db>>>,
    ) {
        match code {
            FrozenCode::Empty { .. } => {}
            FrozenCode::Concat { parts, .. } => {
                for part in parts {
                    self.lower_frozen_ty_list_into(part, out);
                }
            }
            FrozenCode::BindScoped { binder, body } => {
                self.enter_scoped_binding(*binder);
                self.lower_frozen_ty_list_into(body, out);
                self.leave_scoped_binding();
            }
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return;
                };
                self.quote_frames.push(frame);
                if let Some(ty_list) = quote_expr.type_list() {
                    for ty in ty_list {
                        if let ast::TypeKind::QuoteHole(hole) = ty.kind()
                            && hole.is_spread()
                        {
                            if let Some(FrozenHoleValue::Code(nested)) =
                                self.lookup_quote_hole(hole.syntax().text_range())
                            {
                                self.lower_frozen_ty_list_into(&nested, out);
                            }
                        } else {
                            out.push(Partial::Present(TypeId::lower_ast(self, ty)));
                        }
                    }
                }
                self.quote_frames.pop();
            }
            _ => {}
        }
    }

    pub(super) fn lower_frozen_params_into(
        &mut self,
        code: &FrozenCode,
        out: &mut Vec<crate::hir_def::FuncParam<'db>>,
    ) {
        match code {
            FrozenCode::Empty { .. } => {}
            FrozenCode::Concat { parts, .. } => {
                for part in parts {
                    self.lower_frozen_params_into(part, out);
                }
            }
            FrozenCode::BindScoped { binder, body } => {
                self.enter_scoped_binding(*binder);
                self.lower_frozen_params_into(body, out);
                self.leave_scoped_binding();
            }
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return;
                };
                self.quote_frames.push(frame);
                if let Some(param_list) = quote_expr.param_list() {
                    for child in param_list.syntax().children() {
                        if let Some(hole) = ast::QuoteHole::cast(child.clone()) {
                            if let Some(FrozenHoleValue::Code(nested)) =
                                self.lookup_quote_hole(hole.syntax().text_range())
                            {
                                self.lower_frozen_params_into(&nested, out);
                            }
                        } else if let Some(param) = ast::FuncParam::cast(child)
                            && param.variadic_token().is_none()
                        {
                            let idx = out.len();
                            out.push(crate::hir_def::FuncParam::lower_ast(self, param, idx));
                        }
                    }
                }
                self.quote_frames.pop();
            }
            _ => {}
        }
    }

    pub(super) fn lower_frozen_fields_into(
        &mut self,
        code: &FrozenCode,
        field_kind: &'static str,
        out: &mut Vec<crate::hir_def::FieldDef<'db>>,
    ) {
        match code {
            FrozenCode::Empty { .. } => {}
            FrozenCode::Concat { parts, .. } => {
                for part in parts {
                    self.lower_frozen_fields_into(part, field_kind, out);
                }
            }
            FrozenCode::BindScoped { binder, body } => {
                self.enter_scoped_binding(*binder);
                self.lower_frozen_fields_into(body, field_kind, out);
                self.leave_scoped_binding();
            }
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return;
                };
                self.quote_frames.push(frame);
                if let Some(field_list) = quote_expr.field_list() {
                    for child in field_list.syntax().children() {
                        if let Some(hole) = ast::QuoteHole::cast(child.clone()) {
                            if let Some(FrozenHoleValue::Code(nested)) =
                                self.lookup_quote_hole(hole.syntax().text_range())
                            {
                                self.lower_frozen_fields_into(&nested, field_kind, out);
                            }
                        } else if let Some(field) = ast::RecordFieldDef::cast(child) {
                            out.push(crate::hir_def::FieldDef::lower_ast_with_context(
                                self, field, field_kind,
                            ));
                        }
                    }
                }
                self.quote_frames.pop();
            }
            _ => {}
        }
    }

    pub(super) fn lower_frozen_variants_into(
        &mut self,
        code: &FrozenCode,
        out: &mut Vec<crate::hir_def::VariantDef<'db>>,
    ) {
        match code {
            FrozenCode::Empty { .. } => {}
            FrozenCode::Concat { parts, .. } => {
                for part in parts {
                    self.lower_frozen_variants_into(part, out);
                }
            }
            FrozenCode::BindScoped { binder, body } => {
                self.enter_scoped_binding(*binder);
                self.lower_frozen_variants_into(body, out);
                self.leave_scoped_binding();
            }
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return;
                };
                self.quote_frames.push(frame);
                if let Some(variant_list) = quote_expr.variant_list() {
                    for child in variant_list.syntax().children() {
                        if let Some(hole) = ast::QuoteHole::cast(child.clone()) {
                            if let Some(FrozenHoleValue::Code(nested)) =
                                self.lookup_quote_hole(hole.syntax().text_range())
                            {
                                self.lower_frozen_variants_into(&nested, out);
                            }
                        } else if let Some(variant) = ast::VariantDef::cast(child) {
                            out.push(crate::hir_def::VariantDef::lower_ast(self, variant));
                        }
                    }
                }
                self.quote_frames.pop();
            }
            _ => {}
        }
    }

    /// Lowers a `FrozenCode` of `CodeKind::Item` directly into module items
    /// (structs, enums, functions, consts, type aliases, traits, impls, uses,
    /// submodules, and `extern { ... }` blocks) inside a generated `mod name with (Provider)`.
    pub(super) fn lower_frozen_module_items(&mut self, code: &FrozenCode) {
        match code {
            FrozenCode::Empty { .. } => {}
            FrozenCode::Concat { parts, .. } => {
                for part in parts {
                    self.lower_frozen_module_items(part);
                }
            }
            FrozenCode::BindScoped { binder, body } => {
                self.enter_scoped_binding(*binder);
                self.lower_frozen_module_items(body);
                self.leave_scoped_binding();
            }
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return;
                };
                self.quote_frames.push(frame);
                if let Some(items) = quote_expr.item_list() {
                    for child in items.syntax().children() {
                        if let Some(item) = ast::Item::cast(child.clone()) {
                            crate::hir_def::ItemKind::lower_ast(self, item);
                        } else if let Some(hole) = ast::QuoteHole::cast(child.clone()) {
                            if let Some(FrozenHoleValue::Code(nested)) =
                                self.lookup_quote_hole(hole.syntax().text_range())
                            {
                                self.lower_frozen_module_items(&nested);
                            }
                        } else if let Some(hole) = ast::QuoteHoleExpr::cast(child)
                            && let Some(FrozenHoleValue::Code(nested)) =
                                self.lookup_quote_hole(hole.syntax().text_range())
                        {
                            self.lower_frozen_module_items(&nested);
                        }
                    }
                }
                self.quote_frames.pop();
            }
            _ => {}
        }
    }

    /// Lowers a `FrozenCode` of `CodeKind::Item` spliced inside an `extern { ... }` block.
    pub(super) fn lower_frozen_extern_items(&mut self, code: &FrozenCode) {
        match code {
            FrozenCode::Empty { .. } => {}
            FrozenCode::Concat { parts, .. } => {
                for part in parts {
                    self.lower_frozen_extern_items(part);
                }
            }
            FrozenCode::BindScoped { binder, body } => {
                self.enter_scoped_binding(*binder);
                self.lower_frozen_extern_items(body);
                self.leave_scoped_binding();
            }
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return;
                };
                self.quote_frames.push(frame);
                if let Some(items) = quote_expr.item_list() {
                    for child in items.syntax().children() {
                        if let Some(item) = ast::Item::cast(child.clone()) {
                            if let Some(ast::ItemKind::Func(fn_)) = item.kind() {
                                super::item::validate_func_attrs(
                                    self,
                                    fn_.attr_list(),
                                    super::item::FuncKind::Extern,
                                    fn_.sig().name().map(|name| name.text().to_string()),
                                );
                                crate::hir_def::Func::lower_ast_extern(self, fn_);
                            } else if item.kind().is_some() {
                                self.report_generation_error(
                                    "only function declarations are allowed inside an `extern` block",
                                );
                            }
                        } else if let Some(hole) = ast::QuoteHole::cast(child.clone()) {
                            if let Some(FrozenHoleValue::Code(nested)) =
                                self.lookup_quote_hole(hole.syntax().text_range())
                            {
                                self.lower_frozen_extern_items(&nested);
                            }
                        } else if let Some(hole) = ast::QuoteHoleExpr::cast(child)
                            && let Some(FrozenHoleValue::Code(nested)) =
                                self.lookup_quote_hole(hole.syntax().text_range())
                        {
                            self.lower_frozen_extern_items(&nested);
                        }
                    }
                }
                self.quote_frames.pop();
            }
            _ => {}
        }
    }

    /// Lowers frozen `Code<Item>` trees spliced into a `trait` declaration body.
    ///
    /// Inspects both `QuoteItemList` and `BlockExpr` quote bodies so splice-only
    /// wrappers (such as `quote { ${m} }`) are preserved, validates attributes
    /// via the shared `lower_trait_decl_ast_item` helper, supports quoted
    /// associated `type` and `const` declarations with defaults, and rejects
    /// visibility modifiers on quoted trait members.
    pub(super) fn lower_frozen_trait_decl_items(
        &mut self,
        code: &FrozenCode,
        out_types: &mut Vec<crate::hir_def::AssocTyDecl<'db>>,
        out_consts: &mut Vec<crate::hir_def::AssocConstDecl<'db>>,
        out_rows: &mut Vec<AssocRow<'db>>,
    ) {
        match code {
            FrozenCode::Empty { .. } => {}
            FrozenCode::Concat { parts, .. } => {
                for part in parts {
                    self.lower_frozen_trait_decl_items(part, out_types, out_consts, out_rows);
                }
            }
            FrozenCode::BindScoped { binder, body } => {
                self.enter_scoped_binding(*binder);
                self.lower_frozen_trait_decl_items(body, out_types, out_consts, out_rows);
                self.leave_scoped_binding();
            }
            FrozenCode::Template {
                quote_file,
                quote_range,
                producer_module,
                producer_block,
                holes,
                captures,
                ..
            } => {
                let Some((quote_expr, frame)) = self.open_quote_template(
                    quote_file,
                    *quote_range,
                    *producer_module,
                    *producer_block,
                    holes,
                    captures,
                ) else {
                    return;
                };
                self.quote_frames.push(frame);
                if let Some(items) = quote_expr.item_list() {
                    self.lower_quoted_trait_decl_children(
                        items.syntax(),
                        out_types,
                        out_consts,
                        out_rows,
                    );
                } else if let Some(block) = quote_expr.block() {
                    self.lower_quoted_trait_decl_children(
                        block.syntax(),
                        out_types,
                        out_consts,
                        out_rows,
                    );
                }
                self.quote_frames.pop();
            }
            _ => {
                self.report_generation_error("unexpected code fragment inside a `trait` body");
            }
        }
    }

    fn lower_quoted_trait_decl_children(
        &mut self,
        parent: &parser::SyntaxNode,
        out_types: &mut Vec<crate::hir_def::AssocTyDecl<'db>>,
        out_consts: &mut Vec<crate::hir_def::AssocConstDecl<'db>>,
        out_rows: &mut Vec<AssocRow<'db>>,
    ) {
        for child in parent.children() {
            if let Some(trait_item) = ast::TraitItem::cast(child.clone()) {
                super::item::lower_trait_decl_ast_item(
                    self, trait_item, out_types, out_consts, out_rows,
                );
            } else if let Some(item) = ast::Item::cast(child.clone()) {
                self.lower_quoted_trait_decl_item(item, out_types, out_consts, out_rows);
            } else if let Some(hole) = ast::QuoteHole::cast(child.clone()) {
                if let Some(FrozenHoleValue::Code(nested)) =
                    self.lookup_quote_hole(hole.syntax().text_range())
                {
                    self.lower_frozen_trait_decl_items(&nested, out_types, out_consts, out_rows);
                }
            } else if let Some(hole) = ast::QuoteHoleExpr::cast(child.clone())
                && let Some(FrozenHoleValue::Code(nested)) =
                    self.lookup_quote_hole(hole.syntax().text_range())
            {
                self.lower_frozen_trait_decl_items(&nested, out_types, out_consts, out_rows);
            } else if let Some(expr_stmt) = ast::ExprStmt::cast(child)
                && let Some(expr) = expr_stmt.expr()
                && let Some(hole) = ast::QuoteHoleExpr::cast(expr.syntax().clone())
                && let Some(FrozenHoleValue::Code(nested)) =
                    self.lookup_quote_hole(hole.syntax().text_range())
            {
                self.lower_frozen_trait_decl_items(&nested, out_types, out_consts, out_rows);
            }
        }
    }

    fn lower_quoted_trait_decl_item(
        &mut self,
        item: ast::Item,
        out_types: &mut Vec<crate::hir_def::AssocTyDecl<'db>>,
        out_consts: &mut Vec<crate::hir_def::AssocConstDecl<'db>>,
        out_rows: &mut Vec<AssocRow<'db>>,
    ) {
        match item.kind() {
            Some(ast::ItemKind::Func(fn_)) => {
                if fn_.pub_kw().is_some() {
                    self.report_generation_error(
                        "visibility modifiers are not allowed on trait methods",
                    );
                    return;
                }
                super::item::validate_func_attrs(
                    self,
                    fn_.attr_list(),
                    super::item::FuncKind::Associated,
                    fn_.sig().name().map(|name| name.text().to_string()),
                );
                Func::lower_ast(self, fn_);
            }
            Some(ast::ItemKind::TypeAlias(alias)) => {
                if alias.pub_kw().is_some() {
                    self.report_generation_error(
                        "visibility modifiers are not allowed on trait associated types",
                    );
                    return;
                }
                super::item::validate_assoc_item_attrs(
                    self,
                    alias.attr_list(),
                    "type",
                    alias.alias().map(|name| name.text().to_string()),
                );
                let attributes = crate::hir_def::AttrListId::lower_ast_opt(self, alias.attr_list());
                let name = super::item::lower_declared_name(self, alias.alias(), alias.name_hole());
                let default = TypeId::lower_ast_partial(self, alias.ty()).to_opt();
                out_types.push(crate::hir_def::AssocTyDecl {
                    attributes,
                    name,
                    bounds: vec![],
                    default,
                });
            }
            Some(ast::ItemKind::Const(const_ast)) => {
                if const_ast.pub_kw().is_some() {
                    self.report_generation_error(
                        "visibility modifiers are not allowed on trait associated consts",
                    );
                    return;
                }
                super::item::validate_assoc_item_attrs(
                    self,
                    const_ast.attr_list(),
                    "const",
                    const_ast.name().map(|name| name.text().to_string()),
                );
                let attributes =
                    crate::hir_def::AttrListId::lower_ast_opt(self, const_ast.attr_list());
                let name =
                    super::item::lower_declared_name(self, const_ast.name(), const_ast.name_hole());
                let ty = TypeId::lower_ast_partial(self, const_ast.ty());
                let default = const_ast
                    .value()
                    .map(|val| Partial::Present(Body::lower_ast(self, val)));
                out_consts.push(crate::hir_def::AssocConstDecl {
                    attributes,
                    name,
                    ty,
                    default,
                });
            }
            Some(_) => {
                self.report_generation_error("only trait items are allowed inside a `trait` body");
            }
            None => {
                for child in item.syntax().children() {
                    if matches!(
                        child.kind(),
                        SyntaxKind::QuoteHole | SyntaxKind::QuoteHoleExpr
                    ) && let Some(FrozenHoleValue::Code(nested)) =
                        self.lookup_quote_hole(child.text_range())
                    {
                        self.lower_frozen_trait_decl_items(
                            &nested, out_types, out_consts, out_rows,
                        );
                    }
                }
            }
        }
    }
}

fn find_node_at_range(
    root: &parser::SyntaxNode,
    range: TextRange,
    kind: SyntaxKind,
) -> Option<parser::SyntaxNode> {
    let elem = root.covering_element(range);
    let start = match elem {
        parser::NodeOrToken::Node(n) => Some(n),
        parser::NodeOrToken::Token(t) => t.parent(),
    }?;
    start
        .ancestors()
        .find(|ancestor| ancestor.kind() == kind && ancestor.text_range() == range)
}

fn find_quote_at_range(root: &parser::SyntaxNode, range: TextRange) -> Option<ast::QuoteExpr> {
    find_node_at_range(root, range, SyntaxKind::QuoteExpr).and_then(ast::QuoteExpr::cast)
}

fn find_decl_name_at_range(root: &parser::SyntaxNode, range: TextRange) -> Option<String> {
    let elem = root.covering_element(range);
    let start = match elem {
        parser::NodeOrToken::Node(n) => Some(n),
        parser::NodeOrToken::Token(t) => t.parent(),
    }?;
    for ancestor in start.ancestors() {
        if ancestor.text_range() == range {
            if let Some(s) = ast::Struct::cast(ancestor.clone()) {
                return s.name().map(|t| t.text().to_string());
            }
            if let Some(e) = ast::Enum::cast(ancestor.clone()) {
                return e.name().map(|t| t.text().to_string());
            }
            if let Some(t) = ast::Trait::cast(ancestor.clone()) {
                return t.name().map(|t| t.text().to_string());
            }
            if let Some(m) = ast::Mod::cast(ancestor) {
                return m.name().map(|t| t.text().to_string());
            }
        }
    }
    None
}
