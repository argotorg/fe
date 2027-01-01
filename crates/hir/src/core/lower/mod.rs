use common::{
    file::File,
    ingot::{Ingot, IngotKind},
};
use num_bigint::BigUint;
use num_traits::Num;
use parser::{
    SyntaxNode, SyntaxToken,
    ast::{self, prelude::*},
};

use self::{item::lower_module_items, scope_builder::ScopeGraphBuilder};
use crate::{
    HirDb, LowerHirDb,
    hir_def::{
        AttrListId, Body, ExprId, Func, IdentId, IntegerId, ItemKind, LitKind, ModuleTree, Partial,
        PathId, StringId, TopLevelMod, TrackedItemId, TrackedItemVariant, Use, Visibility,
        module_tree_at_impl,
        scope_graph::ScopeGraph,
        use_tree::{UsePathId, UsePathSegment},
    },
    span::HirOrigin,
};
pub use abi_field::{AbiFieldContext, AbiFieldDiagnostic, AbiFieldDiagnosticKind};
pub use abi_struct::{AbiStructDiagnostic, AbiStructDiagnosticKind};
pub use attr::{AttrMisuseError, AttrMisuseErrorKind};
pub use error::{ErrorDiagnostic, ErrorDiagnosticKind};
pub use event::{EventError, EventErrorKind};
pub use item::{FieldModifierError, FieldModifierErrorKind, MsgDiagnostic, MsgDiagnosticKind};
pub use params::{VariadicParamError, VariadicParamErrorKind};
pub use parse::{ParsedFile, parse_file_impl};

pub(crate) use generated::quote_template_info;
pub(crate) mod parse;

mod abi_field;
mod abi_struct;
mod attr;
mod body;
mod contract;
mod error;
mod event;
mod expr;
mod generated;
mod hir_builder;
mod item;
mod msg;
mod params;
mod pat;
mod path;
mod payable;
mod scope_builder;
mod stmt;
mod types;
mod use_tree;

// Signature names can exceed the supported inline-string width. Hashing accepts
// tuples of fragments, so split names without changing their concatenated bytes.
fn signature_name_chunks(name: &str) -> Vec<&str> {
    let mut chunks = Vec::new();
    let mut start = 0;
    for (offset, ch) in name.char_indices() {
        if offset + ch.len_utf8() - start > crate::analysis::ty::ty_def::MAX_INLINE_STRING_BYTES {
            chunks.push(&name[start..offset]);
            start = offset;
        }
    }
    chunks.push(&name[start..]);
    chunks
}

pub(super) fn lower_visibility(owner: &impl ItemModifierOwner) -> Visibility {
    if owner.pub_kw().is_none() {
        return Visibility::Private;
    }
    lower_vis_restriction(owner.vis_restriction())
}

/// Lowers visibility for a record field definition.
///
/// `RecordFieldDef` has `pub_kw()` and `vis_restriction()` as inherent methods
/// (it does not implement `ItemModifierOwner`), so this is a separate helper
/// from `lower_visibility`.
pub(super) fn lower_field_visibility(field: &ast::RecordFieldDef) -> Visibility {
    if field.pub_kw().is_none() {
        return Visibility::Private;
    }
    lower_vis_restriction(field.vis_restriction())
}

fn lower_vis_restriction(restriction: Option<ast::VisRestriction>) -> Visibility {
    match restriction {
        None => Visibility::Public,
        Some(restriction) => {
            if restriction.ingot_kw().is_some() {
                Visibility::PubIngot
            } else if restriction.super_kw().is_some() {
                Visibility::PubSuper
            } else {
                // pub(in path) — parsed but not yet supported.
                // Treat as private for safety (deny access rather than allow).
                Visibility::Private
            }
        }
    }
}

pub(super) fn lower_is_unsafe(owner: &impl ItemModifierOwner) -> bool {
    owner.unsafe_kw().is_some()
}

/// Maps the given file to a top-level module at `Stage::Prepared`.
/// This function just maps the file to a top-level module, and doesn't perform
/// any parsing or lowering.
/// To perform the actual lowering, use [`scope_graph`] instead.
pub fn map_file_to_mod(db: &dyn LowerHirDb, file: File) -> TopLevelMod<'_> {
    map_file_to_mod_impl(db, file)
}

/// Returns the scope graph of the given top-level module.
pub fn scope_graph<'db>(
    db: &'db dyn LowerHirDb,
    top_mod: TopLevelMod<'db>,
) -> &'db ScopeGraph<'db> {
    scope_graph_impl(db, top_mod)
}

/// Returns the ingot module tree of the given ingot at `Stage::Prepared`.
pub fn module_tree<'db>(db: &'db dyn LowerHirDb, ingot: Ingot<'db>) -> &'db ModuleTree<'db> {
    module_tree_at(db, crate::hir_def::IngotView::prepared(db, ingot))
}

/// Returns the ingot module tree of the given `(ingot, stage)` view.
pub(crate) fn module_tree_at<'db>(
    db: &'db dyn HirDb,
    view: crate::hir_def::IngotView<'db>,
) -> &'db ModuleTree<'db> {
    module_tree_at_impl(db, view)
}

pub(crate) fn map_file_to_mod_impl<'db>(db: &'db dyn HirDb, file: File) -> TopLevelMod<'db> {
    map_file_to_mod_at_stage_impl(db, file, common::ingot::Stage::Prepared)
}

#[salsa::tracked(returns(copy))]
pub(crate) fn map_file_to_mod_at_stage_impl<'db>(
    db: &'db dyn HirDb,
    file: File,
    stage: common::ingot::Stage,
) -> TopLevelMod<'db> {
    let path = file.path(db);
    let path = path.as_ref().unwrap_or_else(|| {
        panic!(
            "File path is not valid: {:?}, containing ingot: {:?}, file url: {:?}",
            path,
            file.containing_ingot(db),
            file.url(db)
        )
    });
    let name = path.file_stem().unwrap();
    let mod_name = IdentId::new(db, name.to_string());
    TopLevelMod::new(db, mod_name, file, stage)
}

#[salsa::tracked]
pub(crate) fn scope_graph_impl<'db>(
    db: &'db dyn HirDb,
    top_mod: TopLevelMod<'db>,
) -> ScopeGraph<'db> {
    let ast = top_mod_ast(db, top_mod);
    let mut ctxt = FileLowerCtxt::enter_top_mod(db, top_mod);

    ctxt.insert_synthetic_prelude_use();

    if let Some(items) = ast.items() {
        item::validate_module_inner_attrs(&mut ctxt, items.inner_attr_list());
        if enclosing_cfg_holds_impl(db, top_mod) {
            lower_module_items(&mut ctxt, items);
        }
    }
    ctxt.leave_item_scope(top_mod);

    ctxt.build()
}

/// Whether the `#![cfg(..)]` attributes of every file module enclosing
/// `top_mod` hold, so that a module's `cfg` drops the modules in its
/// directory along with its own items.
#[salsa::tracked(returns(copy))]
pub(crate) fn enclosing_cfg_holds_impl<'db>(db: &'db dyn HirDb, top_mod: TopLevelMod<'db>) -> bool {
    top_mod.parent(db).is_none_or(|parent| {
        enclosing_cfg_holds_impl(db, parent)
            && attr::named_attr_specs(
                None,
                top_mod_ast(db, parent)
                    .items()
                    .and_then(|items| items.inner_attr_list()),
                "cfg",
            )
            .iter()
            .all(|spec| attr::cfg_spec_holds(db, spec) == Some(true))
    })
}

/// Returns the scope graph of the body of `func`, lowered on its own, or `None`
/// if the function has no body in source or its body was lowered with the
/// module because it declares items.
#[salsa::tracked]
pub(crate) fn func_body_graph_impl<'db>(
    db: &'db dyn HirDb,
    func: Func<'db>,
) -> Option<ScopeGraph<'db>> {
    let (None, HirOrigin::Raw(ptr)) = (func.eager_body(db), func.origin(db)) else {
        return None;
    };
    let ast = ptr.to_node(top_mod_ast(db, func.top_mod(db)).syntax());
    let body = ast.body()?;
    let mut ctxt = FileLowerCtxt::enter_func_body(db, func);
    Body::lower_func_body(&mut ctxt, &ast, body);
    Some(ctxt.build())
}

#[salsa::tracked(returns(copy))]
pub(crate) fn top_mod_attributes_impl<'db>(
    db: &'db dyn HirDb,
    top_mod: TopLevelMod<'db>,
) -> AttrListId<'db> {
    let ast = top_mod_ast(db, top_mod);
    let mut ctxt = FileLowerCtxt::enter_top_mod(db, top_mod);
    AttrListId::lower_ast_opt(
        &mut ctxt,
        ast.items().and_then(|items| items.inner_attr_list()),
    )
}

pub(crate) use attr::DefaultBounds;

/// An invalid authored header blocks inheritance. Lowering reports its diagnostic.
#[salsa::tracked(returns(ref))]
pub(crate) fn default_bounds_header<'db>(
    db: &'db dyn HirDb,
    module: TopLevelMod<'db>,
) -> Option<Result<DefaultBounds, ()>> {
    use common::stdlib::{BuiltinLibrary, is_authorized_builtin_library};
    let attrs = top_mod_ast(db, module).items()?.inner_attr_list()?;
    let mut headers = attrs.normal_attrs_named("default_bounds");
    let attr = headers.next()?;
    if headers.next().is_some() {
        return Some(Err(()));
    }
    let in_core = is_authorized_builtin_library(db, module.ingot(db), BuiltinLibrary::Core);
    Some(attr::read_default_bounds(&attr, in_core).ok_or(()))
}

pub(crate) fn top_mod_ast(db: &dyn HirDb, top_mod: TopLevelMod) -> ast::Root {
    let node = SyntaxNode::new_root(parse_file_impl(db, top_mod.file(db)).root.clone());
    // This cast never fails even if the file content is empty.
    ast::Root::cast(node).unwrap()
}

/// A diagnostic reported while lowering a module or a function body.
#[derive(Debug, Clone, PartialEq, Eq, Hash, derive_more::From)]
pub enum LowerDiagnostic {
    Msg(MsgDiagnostic),
    FieldModifier(FieldModifierError),
    Event(EventError),
    Error(ErrorDiagnostic),
    AbiStruct(AbiStructDiagnostic),
    AbiField(AbiFieldDiagnostic),
    AttrMisuse(AttrMisuseError),
    VariadicParam(VariadicParamError),
}

pub(super) struct FileLowerCtxt<'db> {
    builder: ScopeGraphBuilder<'db>,
    next_impl_idx: u32,
    next_impl_trait_idx: u32,
    next_static_assert_idx: u32,
    next_derive_request_ordinal: u32,
    next_module_request_ordinal: u32,
    diagnostics: Vec<LowerDiagnostic>,
    generation_errors: Vec<(
        Option<common::generation::RequestKey>,
        parser::TextRange,
        String,
    )>,
    pub(super) active_generation_request: Option<common::generation::RequestKey>,
    /// When lowering synthetic AST fragments produced by a `Derive` expansion,
    /// all lowered nodes record `HirOrigin::Expanded(ptr)` pointing to the
    /// authored request header in the real file.
    pub(super) generated_origin: Option<parser::ast::SyntaxNodePtr>,
    pub(super) quote_frames: Vec<generated::ActiveQuoteFrame<'db>>,
    pub(super) quote_capture_paused: usize,
    pub(super) scoped_bindings: Vec<generated::ActiveScopedBinding>,
    pub(super) next_quote_id: usize,
    pub(super) active_derive_header_range: Option<parser::TextRange>,
}

impl<'db> FileLowerCtxt<'db> {
    pub(super) fn enter_top_mod(db: &'db dyn HirDb, top_mod: TopLevelMod<'db>) -> Self {
        Self {
            builder: ScopeGraphBuilder::enter_top_mod(db, top_mod),
            next_impl_idx: 0,
            next_impl_trait_idx: 0,
            next_static_assert_idx: 0,
            next_derive_request_ordinal: 0,
            next_module_request_ordinal: 0,
            diagnostics: Vec::new(),
            generation_errors: Vec::new(),
            active_generation_request: None,
            generated_origin: None,
            quote_frames: Vec::new(),
            quote_capture_paused: 0,
            scoped_bindings: Vec::new(),
            next_quote_id: 1,
            active_derive_header_range: None,
        }
    }

    fn enter_func_body(db: &'db dyn HirDb, func: Func<'db>) -> Self {
        Self {
            builder: ScopeGraphBuilder::enter_func_body(db, func),
            next_impl_idx: 0,
            next_impl_trait_idx: 0,
            next_static_assert_idx: 0,
            next_derive_request_ordinal: 0,
            next_module_request_ordinal: 0,
            diagnostics: Vec::new(),
            generation_errors: Vec::new(),
            active_generation_request: None,
            generated_origin: None,
            quote_frames: Vec::new(),
            quote_capture_paused: 0,
            scoped_bindings: Vec::new(),
            next_quote_id: 1,
            active_derive_header_range: None,
        }
    }

    pub(super) fn origin_for<T: AstNode<Language = parser::FeLang>>(
        &self,
        ast: &T,
    ) -> HirOrigin<T> {
        match self.generated_origin {
            Some(ptr) => HirOrigin::Expanded(ptr),
            None => HirOrigin::raw(ast),
        }
    }

    pub(super) fn next_derive_request_slot(&mut self) -> crate::core::generation::RequestSlot {
        let ordinal = self.next_derive_request_ordinal;
        self.next_derive_request_ordinal += 1;
        crate::core::generation::RequestSlot {
            file: self.top_mod().file(self.db()),
            kind: common::generation::RequestKind::Derive,
            ordinal,
        }
    }

    pub(super) fn next_module_request_slot(&mut self) -> crate::core::generation::RequestSlot {
        let ordinal = self.next_module_request_ordinal;
        self.next_module_request_ordinal += 1;
        crate::core::generation::RequestSlot {
            file: self.top_mod().file(self.db()),
            kind: common::generation::RequestKind::Module,
            ordinal,
        }
    }

    pub(super) fn build(self) -> ScopeGraph<'db> {
        self.builder.build(self.diagnostics, self.generation_errors)
    }

    /// Reopened quotation syntax starts at zero. Map diagnostics back to
    /// the producer while the innermost spread's frame is still active.
    pub(super) fn source_location(
        &self,
        range: parser::TextRange,
    ) -> (common::file::File, parser::TextRange) {
        let db = self.db();
        match self.active_quote_origin() {
            Some(origin) => (
                origin.producer.top_mod(db).file(db),
                range + origin.range.start(),
            ),
            None => (self.top_mod().file(db), range),
        }
    }

    pub(super) fn report(&mut self, diagnostic: impl Into<LowerDiagnostic>) {
        self.diagnostics.push(diagnostic.into());
    }

    pub(super) fn report_generation_error(&mut self, message: impl Into<String>) {
        let range = self
            .generated_origin
            .map(|ptr| ptr.text_range())
            .unwrap_or_default();
        self.generation_errors.push((
            self.active_generation_request.clone(),
            range,
            message.into(),
        ));
    }

    pub(super) fn db(&self) -> &'db dyn HirDb {
        self.builder.db
    }

    pub(super) fn top_mod(&self) -> TopLevelMod<'db> {
        self.builder.top_mod
    }

    pub(super) fn lazy_func(&self) -> Option<Func<'db>> {
        self.builder.lazy_func
    }

    /// The path naming the builtin ingot `name` of `kind`, `core` or `std`,
    /// from the file: `ingot` within that ingot.
    pub(super) fn builtin_ingot_path(&self, kind: IngotKind, name: &str) -> PathId<'db> {
        let db = self.db();
        let root = if self.top_mod().ingot(db).kind(db) == kind {
            IdentId::make_ingot(db)
        } else {
            IdentId::new(db, name.to_string())
        };
        PathId::from_ident(db, root)
    }

    pub(super) fn insert_synthetic_prelude_use(&mut self) {
        let db = self.db();
        let top_mod = self.top_mod();
        let ingot = top_mod.ingot(db);
        let kind = ingot.kind(db);

        if kind == IngotKind::Core {
            return;
        }

        // Always inject core::prelude::* as the baseline — this is guaranteed
        // to exist and provides Option, Result, Clone, Copy, etc.
        let core = IdentId::new(db, "core".to_string());
        let prelude = IdentId::new(db, "prelude".to_string());
        self.insert_synthetic_use(vec![core, prelude]);

        // For non-std ingots, additionally inject std::prelude::* which adds
        // EVM/ABI items (Evm, Address, Call, Sol, revert, etc.) on top of
        // core::prelude. If std lacks a prelude module (e.g. a user-defined
        // package aliased as "std"), the synthetic import fails silently and
        // we still have core::prelude as fallback.
        if kind != IngotKind::Std {
            let std = IdentId::new(db, "std".to_string());
            let prelude = IdentId::new(db, "prelude".to_string());
            self.insert_synthetic_use(vec![std, prelude]);
        }
    }

    /// Inserts `use super::*` to re-export parent module items into current scope.
    pub(super) fn insert_synthetic_super_use(&mut self) {
        let db = self.db();

        let super_ident = IdentId::new(db, "super".to_string());

        let segs = vec![
            Partial::Present(UsePathSegment::Ident(super_ident)),
            Partial::Present(UsePathSegment::Glob),
        ];
        let path = Partial::Present(UsePathId::new(db, segs));

        let id = self.joined_id(TrackedItemVariant::Use(path));
        self.enter_item_scope(id, false);

        let top_mod = self.top_mod();
        let origin = HirOrigin::synthetic();
        let attrs = AttrListId::new(db, vec![]);
        let use_ = Use::new(
            db,
            id,
            attrs,
            path,
            None,
            Visibility::Private,
            top_mod,
            origin,
        );
        self.leave_item_scope(use_);
    }

    fn insert_synthetic_use(&mut self, segments: Vec<IdentId<'db>>) {
        let db = self.db();
        let segs: Vec<Partial<UsePathSegment<'db>>> = segments
            .into_iter()
            .map(|ident| Partial::Present(UsePathSegment::Ident(ident)))
            .chain(std::iter::once(Partial::Present(UsePathSegment::Glob)))
            .collect();
        let path = Partial::Present(UsePathId::new(db, segs));

        let id = self.joined_id(TrackedItemVariant::Use(path));
        self.enter_item_scope(id, false);

        let top_mod = self.top_mod();
        let origin = HirOrigin::synthetic();
        let attrs = AttrListId::new(db, vec![]);
        let use_ = Use::new(
            db,
            id,
            attrs,
            path,
            None,
            Visibility::Private,
            top_mod,
            origin,
        );
        self.leave_item_scope(use_);
    }

    pub(super) fn enter_block_scope(&mut self) {
        self.builder.enter_block_scope();
    }

    pub(super) fn leave_block_scope(&mut self, block: ExprId) {
        self.builder.leave_block_scope(block);
    }

    pub(super) fn joined_id(&self, id: TrackedItemVariant<'db>) -> TrackedItemId<'db> {
        self.builder.joined_id(id)
    }

    pub(super) fn next_impl_idx(&mut self) -> u32 {
        let idx = self.next_impl_idx;
        self.next_impl_idx += 1;
        idx
    }

    pub(super) fn next_impl_trait_idx(&mut self) -> u32 {
        let idx = self.next_impl_trait_idx;
        self.next_impl_trait_idx += 1;
        idx
    }

    pub(super) fn next_static_assert_idx(&mut self) -> u32 {
        let idx = self.next_static_assert_idx;
        self.next_static_assert_idx += 1;
        idx
    }

    /// Creates a new scope for an item.
    fn enter_item_scope(&mut self, id: TrackedItemId<'db>, is_mod: bool) {
        self.builder.enter_item_scope(id, is_mod);
    }

    fn enter_body_scope(&mut self, id: TrackedItemId<'db>) {
        self.builder.enter_body_scope(id);
    }

    /// Leaves the current scope, `item` should be the generated item which owns
    /// the scope.
    fn leave_item_scope<I>(&mut self, item: I) -> I
    where
        I: Into<ItemKind<'db>> + Copy,
    {
        let frame_id = self.quote_frames.last().map(|f| f.frame_id);
        self.builder.leave_item_scope(item.into(), frame_id);
        item
    }
}

impl<'db> IdentId<'db> {
    fn lower_token(ctxt: &mut FileLowerCtxt<'db>, token: SyntaxToken) -> Self {
        Self::new(ctxt.db(), token.text())
    }

    fn lower_token_partial(
        ctxt: &mut FileLowerCtxt<'db>,
        token: Option<SyntaxToken>,
    ) -> Partial<Self> {
        token.map(|token| Self::lower_token(ctxt, token)).into()
    }
}

impl<'db> LitKind<'db> {
    fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::Lit) -> Option<Self> {
        Self::lower_ast_db(ctxt.db(), ast)
    }

    pub(super) fn lower_ast_db(db: &'db dyn HirDb, ast: ast::Lit) -> Option<Self> {
        Some(match ast.kind() {
            ast::LitKind::Int(int) => Self::Int(IntegerId::lower_ast_db(db, int)),
            ast::LitKind::String(string) => {
                // Parsing diagnosed invalid escapes; recovery must not intern
                // their source spelling as a valid semantic string.
                Self::String(StringId::new(db, string.value().ok()?))
            }
            // Parsing diagnosed invalid byte literals.
            ast::LitKind::Byte(byte) => Self::Byte(byte.value().ok()?),
            ast::LitKind::Bool(bool) => match bool.token().text() {
                "true" => Self::Bool(true),
                "false" => Self::Bool(false),
                _ => unreachable!(),
            },
        })
    }
}

impl<'db> IntegerId<'db> {
    fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::LitInt) -> Self {
        Self::lower_ast_db(ctxt.db(), ast)
    }

    pub(super) fn lower_ast_db(db: &'db dyn HirDb, ast: ast::LitInt) -> Self {
        let text = ast.token().text();
        // Parser ensures that the text is valid pair with a radix and a number.
        if text.len() < 2 {
            return Self::new(db, BigUint::from_str_radix(text, 10).unwrap());
        }

        let int = match &text[0..2] {
            "0x" | "0X" => BigUint::from_str_radix(&text[2..], 16).unwrap(),
            "0o" | "0O" => BigUint::from_str_radix(&text[2..], 8).unwrap(),
            "0b" | "0B" => BigUint::from_str_radix(&text[2..], 2).unwrap(),
            _ => BigUint::from_str_radix(text, 10).unwrap(),
        };

        Self::new(db, int)
    }
}

#[salsa::tracked(returns(copy))]
fn authored_msg_variant_range(
    db: &dyn HirDb,
    file: common::file::File,
    msg_range: parser::TextRange,
    variant_idx: usize,
) -> Option<parser::TextRange> {
    let root = parser::SyntaxNode::new_root(parse_file_impl(db, file).root.clone());
    let msg_node = generated::find_node_at_range(&root, msg_range, parser::SyntaxKind::Msg)?;
    let variant = ast::Msg::cast(msg_node)?
        .variants()?
        .into_iter()
        .nth(variant_idx)?;
    Some(variant.syntax().text_range())
}

/// Returns the unique authored syntax range in `item`'s file for declarations
/// referenced by [`common::generation::FrozenDeclRef::Authored`] and
/// [`crate::hir_def::AuthoredLocator::Item`].
pub(crate) fn authored_decl_range<'db>(
    db: &'db dyn HirDb,
    item: crate::hir_def::ItemKind<'db>,
) -> Option<parser::TextRange> {
    use crate::{
        hir_def::ItemKind,
        span::{DesugaredOrigin, HirOrigin},
    };
    match item {
        ItemKind::Struct(s) => match s.origin(db) {
            HirOrigin::Raw(ptr) => Some(ptr.syntax_node_ptr().text_range()),
            HirOrigin::Expanded(ptr) => Some(ptr.text_range()),
            HirOrigin::Desugared(DesugaredOrigin::Msg(msg_d)) if msg_d.expansion.is_none() => {
                let idx = msg_d.variant_idx?;
                authored_msg_variant_range(
                    db,
                    s.top_mod(db).file(db),
                    msg_d.msg.syntax_node_ptr().text_range(),
                    idx,
                )
            }
            HirOrigin::Desugared(DesugaredOrigin::Event(ev)) if ev.expansion.is_none() => {
                Some(ev.event_struct.syntax_node_ptr().text_range())
            }
            HirOrigin::Desugared(DesugaredOrigin::Error(err)) if err.expansion.is_none() => {
                Some(err.error_struct.syntax_node_ptr().text_range())
            }
            HirOrigin::Desugared(DesugaredOrigin::AbiStruct(abi)) if abi.expansion.is_none() => {
                Some(abi.abi_struct.syntax_node_ptr().text_range())
            }
            _ => None,
        },
        ItemKind::Enum(e) => match e.origin(db) {
            HirOrigin::Raw(ptr) => Some(ptr.syntax_node_ptr().text_range()),
            HirOrigin::Expanded(ptr) => Some(ptr.text_range()),
            _ => None,
        },
        ItemKind::Contract(c) => match c.origin(db) {
            HirOrigin::Raw(ptr) => Some(ptr.syntax_node_ptr().text_range()),
            HirOrigin::Expanded(ptr) => Some(ptr.text_range()),
            _ => None,
        },
        ItemKind::Trait(t) => match t.origin(db) {
            HirOrigin::Raw(ptr) => Some(ptr.syntax_node_ptr().text_range()),
            HirOrigin::Expanded(ptr) => Some(ptr.text_range()),
            _ => None,
        },
        ItemKind::Mod(m) => match m.origin(db) {
            HirOrigin::Raw(ptr) => Some(ptr.syntax_node_ptr().text_range()),
            HirOrigin::Expanded(ptr) => Some(ptr.text_range()),
            HirOrigin::Desugared(DesugaredOrigin::Msg(msg_d))
                if msg_d.expansion.is_none() && msg_d.variant_idx.is_none() =>
            {
                Some(msg_d.msg.syntax_node_ptr().text_range())
            }
            _ => None,
        },
        _ => None,
    }
}

/// Resolves a lazy [`crate::hir_def::AuthoredScope`] to its concrete [`ScopeId`].
pub(crate) fn resolve_authored_scope<'db>(
    db: &'db dyn HirDb,
    authored: crate::hir_def::AuthoredScope<'db>,
) -> crate::hir_def::scope_graph::ScopeId<'db> {
    use crate::{
        hir_def::{AuthoredLocator, ItemKind, scope_graph::ScopeId},
        span::HirOrigin,
    };

    let top_mod = authored.top_mod(db);
    match authored.locator(db) {
        AuthoredLocator::Completed(item) => ScopeId::from_item(item),
        AuthoredLocator::Item(range) => {
            fn is_inside_generated_mod<'db>(db: &'db dyn HirDb, item: ItemKind<'db>) -> bool {
                let mut cur = ScopeId::from_item(item).parent(db);
                while let Some(scope) = cur {
                    if let ScopeId::Item(ItemKind::Mod(m)) = scope
                        && m.generate_request_key(db).is_some()
                    {
                        return true;
                    }
                    cur = scope.parent(db);
                }
                false
            }
            for item in top_mod.scope_graph(db).items_dfs() {
                if is_inside_generated_mod(db, item) {
                    continue;
                }
                let item_range = authored_decl_range(db, item).or_else(|| match item {
                    ItemKind::ImplTrait(it) => match it.origin(db) {
                        HirOrigin::Raw(ptr) => Some(ptr.syntax_node_ptr().text_range()),
                        HirOrigin::Expanded(ptr) => Some(ptr.text_range()),
                        _ => None,
                    },
                    _ => None,
                });
                if item_range == Some(range) {
                    return ScopeId::from_item(item);
                }
            }
            top_mod.scope()
        }
        AuthoredLocator::GenericParam { item: range, index } => {
            for item in top_mod.scope_graph(db).items_dfs() {
                if let ItemKind::ImplTrait(it) = item
                    && match it.origin(db) {
                        HirOrigin::Raw(ptr) => ptr.syntax_node_ptr().text_range() == range,
                        HirOrigin::Expanded(ptr) => ptr.text_range() == range,
                        _ => false,
                    }
                {
                    return ScopeId::GenericParam(item, index);
                }
            }
            top_mod.scope()
        }
        AuthoredLocator::Producer { module, block } => {
            if let Some(block_range) = block {
                for item in top_mod.scope_graph(db).items_dfs() {
                    let body = match item {
                        ItemKind::Func(func) => func.body(db),
                        ItemKind::Const(c) => c.body(db).to_opt(),
                        ItemKind::Body(b) => Some(b),
                        _ => None,
                    };
                    if let Some(body) = body {
                        for (expr_id, origin) in body.source_map(db).expr_map.node_to_source.iter()
                        {
                            let matches = match origin {
                                HirOrigin::Raw(ptr) => {
                                    ptr.syntax_node_ptr().text_range() == block_range
                                }
                                HirOrigin::Expanded(ptr) => ptr.text_range() == block_range,
                                _ => false,
                            };
                            if matches {
                                return ScopeId::Block(body, expr_id);
                            }
                        }
                    }
                }
            }
            if let Some(mod_range) = module {
                for item in top_mod.scope_graph(db).items_dfs() {
                    if let ItemKind::Mod(m) = item
                        && match m.origin(db) {
                            HirOrigin::Raw(ptr) => ptr.syntax_node_ptr().text_range() == mod_range,
                            HirOrigin::Expanded(ptr) => ptr.text_range() == mod_range,
                            _ => false,
                        }
                    {
                        return m.scope();
                    }
                }
            }
            top_mod.scope()
        }
    }
}
