use parser::ast::{self, SyntaxNodePtr, prelude::AstNode as _};

use super::FileLowerCtxt;
use crate::{
    hir_def::{
        BindingMarker, Body, BodyKind, BodySourceMap, Cond, CondId, Expr, ExprId, FuncParamName,
        NodeStore, Partial, Pat, PatId, PathId, RecordPatField, Stmt, StmtId, TrackedItemId,
        TrackedItemVariant,
    },
    span::HirOrigin,
};

impl<'db> Body<'db> {
    pub(super) fn lower_ast(f_ctxt: &mut FileLowerCtxt<'db>, ast: ast::Expr) -> Self {
        Self::lower_ast_with_variant(
            f_ctxt,
            Some(ast),
            None,
            TrackedItemVariant::FuncBody,
            BodyKind::FuncBody,
        )
    }

    /// The body of the function `func`, which binds its parameters.
    pub(super) fn lower_func_body(
        f_ctxt: &mut FileLowerCtxt<'db>,
        func: &ast::Func,
        body: ast::BlockExpr,
    ) -> Self {
        Self::lower_ast_with_variant(
            f_ctxt,
            ast::Expr::cast(body.syntax().clone()),
            func.sig().params(),
            TrackedItemVariant::FuncBody,
            BodyKind::FuncBody,
        )
    }

    pub(super) fn lower_ast_nameless(f_ctxt: &mut FileLowerCtxt<'db>, ast: ast::Expr) -> Self {
        Self::lower_ast_with_variant(
            f_ctxt,
            Some(ast),
            None,
            TrackedItemVariant::NamelessBody,
            BodyKind::Anonymous,
        )
    }

    /// A body whose expression is `path`, an attribute argument that names a
    /// constant (`#[slot(BASE)]`).
    pub(super) fn lower_attr_path(
        f_ctxt: &mut FileLowerCtxt<'db>,
        path: ast::Path,
        arg: &ast::AttrArg,
    ) -> Self {
        let id = f_ctxt.joined_id(TrackedItemVariant::NamelessBody);
        let mut ctxt = BodyCtxt::new(f_ctxt, id);
        let path = PathId::lower_ast_partial(ctxt.f_ctxt, Some(path));
        let expr = ctxt.push_expr(
            Expr::Path(path),
            HirOrigin::Expanded(SyntaxNodePtr::new(arg.syntax())),
        );
        ctxt.build(None, expr, BodyKind::Anonymous)
    }

    /// A body for a call expression written in type position (`Tree(u256, 3)`).
    pub(super) fn lower_call_type(
        f_ctxt: &mut FileLowerCtxt<'db>,
        call_ty: &ast::CallType,
    ) -> Self {
        let id = f_ctxt.joined_id(TrackedItemVariant::NamelessBody);
        let mut ctxt = BodyCtxt::new(f_ctxt, id);
        let callee_path = call_ty
            .callee()
            .and_then(|callee| callee.path())
            .map(|path| PathId::lower_ast(ctxt.f_ctxt, path));
        let callee_origin = call_ty.callee().map_or_else(
            || HirOrigin::Expanded(SyntaxNodePtr::new(call_ty.syntax())),
            |callee| HirOrigin::Expanded(SyntaxNodePtr::new(callee.syntax())),
        );
        let callee = ctxt.push_expr(Expr::Path(callee_path.into()), callee_origin);
        let args = call_ty
            .args()
            .map(|args| {
                args.into_iter()
                    .map(|arg| crate::core::hir_def::CallArg::lower_ast(&mut ctxt, arg))
                    .collect()
            })
            .unwrap_or_default();
        let expr = ctxt.push_expr(
            Expr::Call(callee, args),
            HirOrigin::Expanded(SyntaxNodePtr::new(call_ty.syntax())),
        );
        ctxt.build(None, expr, BodyKind::Anonymous)
    }

    /// A body that binds `params`, if it has any.
    pub(super) fn lower_ast_with_variant(
        f_ctxt: &mut FileLowerCtxt<'db>,
        ast: Option<ast::Expr>,
        params: Option<ast::FuncParamList>,
        variant: TrackedItemVariant<'db>,
        body_kind: BodyKind,
    ) -> Self {
        let id = f_ctxt.joined_id(variant);
        let mut ctxt = BodyCtxt::new(f_ctxt, id);
        let lets = ctxt.lower_param_lets(params);
        let body_expr = Expr::lower_ast_after(&mut ctxt, ast.clone(), lets);
        ctxt.build(ast.as_ref(), body_expr, body_kind)
    }
}

pub(super) struct BodyCtxt<'ctxt, 'db> {
    pub(super) f_ctxt: &'ctxt mut FileLowerCtxt<'db>,
    pub(super) id: TrackedItemId<'db>,

    pub(super) stmts: NodeStore<StmtId, Partial<Stmt<'db>>>,
    pub(super) exprs: NodeStore<ExprId, Partial<Expr<'db>>>,
    pub(super) conds: NodeStore<CondId, Partial<Cond>>,
    pub(super) pats: NodeStore<PatId, Partial<Pat<'db>>>,
    pub(super) source_map: BodySourceMap,
    pub(super) record_fields: rustc_hash::FxHashMap<PatId, SyntaxNodePtr>,
    pub(super) quote_info: crate::hir_def::body::QuoteInfo<'db>,
}

impl<'ctxt, 'db> BodyCtxt<'ctxt, 'db> {
    pub(super) fn push_expr(&mut self, expr: Expr<'db>, origin: HirOrigin<ast::Expr>) -> ExprId {
        let needs_origin = matches!(expr, Expr::MethodCall(..) | Expr::Closure { .. });
        let origin = self
            .f_ctxt
            .generated_origin
            .map_or(origin, HirOrigin::Expanded);
        let expr_id = self.exprs.push(Partial::Present(expr));
        self.source_map.expr_map.insert(expr_id, origin);
        if needs_origin && let Some(origin) = self.f_ctxt.active_quote_origin() {
            self.quote_info
                .expressions
                .insert(expr_id, crate::hir_def::body::QuoteExprInfo::Origin(origin));
        }

        expr_id
    }

    pub(super) fn push_invalid_expr(&mut self, origin: HirOrigin<ast::Expr>) -> ExprId {
        let origin = self
            .f_ctxt
            .generated_origin
            .map_or(origin, HirOrigin::Expanded);
        let expr_id = self.exprs.push(Partial::Absent);
        self.source_map.expr_map.insert(expr_id, origin);

        expr_id
    }

    pub(super) fn push_missing_expr(&mut self) -> ExprId {
        let expr_id = self.exprs.push(Partial::Absent);
        self.source_map.expr_map.insert(expr_id, HirOrigin::None);
        expr_id
    }

    pub(super) fn push_cond(&mut self, cond: Cond) -> CondId {
        self.conds.push(Partial::Present(cond))
    }

    pub(super) fn push_missing_cond(&mut self) -> CondId {
        self.conds.push(Partial::Absent)
    }

    pub(super) fn push_stmt(&mut self, stmt: Stmt<'db>, origin: HirOrigin<ast::Stmt>) -> StmtId {
        let origin = self
            .f_ctxt
            .generated_origin
            .map_or(origin, HirOrigin::Expanded);
        let stmt_id = self.stmts.push(Partial::Present(stmt));
        self.source_map.stmt_map.insert(stmt_id, origin);

        stmt_id
    }

    pub(super) fn push_pat(&mut self, pat: Pat<'db>, origin: HirOrigin<ast::Pat>) -> PatId {
        let origin = self
            .f_ctxt
            .generated_origin
            .map_or(origin, HirOrigin::Expanded);
        let pat_id = self.pats.push(Partial::Present(pat));
        self.source_map.pat_map.insert(pat_id, origin);
        pat_id
    }

    /// `let pat = %idx` for each of `params` that destructures, which the body
    /// binding them begins with (see `FuncParamName::Destructured`).
    pub(super) fn lower_param_lets(&mut self, params: Option<ast::FuncParamList>) -> Vec<StmtId> {
        let Some(params) = params else {
            return Vec::new();
        };
        let mut patterns = Vec::new();
        let mut index = 0;
        self.f_ctxt.visit_params(&params, &mut |ctxt, param| {
            if param.variadic_token().is_none() {
                if let Some(pat) = param.pat() {
                    patterns.push((index, param, pat, ctxt.quote_frames.last().cloned()));
                }
                index += 1;
            }
        });
        patterns
            .into_iter()
            .map(|(idx, param, pattern, frame)| {
                let quoted = frame.is_some();
                if let Some(frame) = frame {
                    self.f_ctxt.quote_frames.push(frame);
                }
                let pat = Pat::lower_ast(self, pattern);
                if quoted {
                    self.f_ctxt.quote_frames.pop();
                }
                if quoted {
                    self.f_ctxt
                        .add_quote_capture_shadows(self.pattern_shadows(pat));
                }
                let name = FuncParamName::destructured(self.f_ctxt.db(), idx);
                let ptr = SyntaxNodePtr::new(param.syntax());
                let source = self.push_expr(
                    Expr::Path(Partial::Present(PathId::from_ident(self.f_ctxt.db(), name))),
                    HirOrigin::Expanded(ptr),
                );
                self.push_stmt(
                    Stmt::Let(pat, None, Some(source), None),
                    HirOrigin::Expanded(ptr),
                )
            })
            .collect()
    }

    /// Destructure each expanded receiver field through a whole-field binding.
    pub(super) fn lower_field_lets(&mut self, arm_pat: PatId) -> Vec<StmtId> {
        let Partial::Present(Pat::Record(path, fields)) = self.pats[arm_pat].clone() else {
            return Vec::new();
        };
        let db = self.f_ctxt.db();
        let mut lets = Vec::new();
        let fields = fields
            .into_iter()
            .map(|field| {
                let Partial::Present(label) = field.label else {
                    return field;
                };
                if matches!(
                    self.pats[field.pat],
                    Partial::Absent | Partial::Present(Pat::Path(..) | Pat::WildCard | Pat::Rest)
                ) || !self.has_name(field.pat)
                {
                    return field;
                }
                let name = PathId::from_ident(db, FuncParamName::destructured_field(db, label));
                // A destructuring field spans the label and pattern. Track it by
                // lowered pattern so spliced fields cannot shift the mapping.
                let Some(ptr) = self
                    .f_ctxt
                    .generated_origin
                    .or_else(|| self.record_fields.get(&field.pat).copied())
                else {
                    self.f_ctxt
                        .report_generation_error("missing receiver field origin");
                    return field;
                };
                let pat = self.push_pat(
                    Pat::Path(Partial::Present(name), BindingMarker::Plain),
                    HirOrigin::Expanded(ptr),
                );
                let source =
                    self.push_expr(Expr::Path(Partial::Present(name)), HirOrigin::Expanded(ptr));
                lets.push(self.push_stmt(
                    Stmt::Let(field.pat, None, Some(source), None),
                    HirOrigin::Expanded(ptr),
                ));
                RecordPatField {
                    label: field.label,
                    pat,
                }
            })
            .collect();
        self.pats[arm_pat] = Partial::Present(Pat::Record(path, fields));
        lets
    }

    /// Whether `pat` has a lone name in it, which may bind.
    fn has_name(&self, pat: PatId) -> bool {
        match &self.pats[pat] {
            Partial::Present(Pat::Path(Partial::Present(path), _)) => {
                path.as_ident(self.f_ctxt.db()).is_some()
            }
            Partial::Present(Pat::Tuple(pats) | Pat::PathTuple(_, pats)) => {
                pats.iter().any(|&pat| self.has_name(pat))
            }
            Partial::Present(Pat::Record(_, fields)) => {
                fields.iter().any(|field| self.has_name(field.pat))
            }
            Partial::Present(Pat::Or(lhs, rhs)) => self.has_name(*lhs) || self.has_name(*rhs),
            Partial::Present(
                Pat::Path(Partial::Absent, _) | Pat::WildCard | Pat::Rest | Pat::Lit(_),
            )
            | Partial::Absent => false,
        }
    }

    pub(super) fn push_missing_pat(&mut self) -> PatId {
        let pat_id = self.pats.push(Partial::Absent);
        self.source_map.pat_map.insert(pat_id, HirOrigin::None);
        pat_id
    }

    pub(super) fn new(f_ctxt: &'ctxt mut FileLowerCtxt<'db>, id: TrackedItemId<'db>) -> Self {
        f_ctxt.enter_body_scope(id);
        Self {
            f_ctxt,
            id,
            stmts: NodeStore::new(),
            exprs: NodeStore::new(),
            conds: NodeStore::new(),
            pats: NodeStore::new(),
            source_map: BodySourceMap::default(),
            quote_info: Default::default(),
            record_fields: Default::default(),
        }
    }

    pub(super) fn build(
        self,
        ast: Option<&ast::Expr>,
        body_expr: ExprId,
        body_kind: BodyKind,
    ) -> Body<'db> {
        let origin = match (self.f_ctxt.generated_origin, ast) {
            (Some(ptr), _) => HirOrigin::Expanded(ptr),
            (None, Some(ast)) => HirOrigin::raw(ast),
            (None, None) => HirOrigin::None,
        };
        let body = Body::new(
            self.f_ctxt.db(),
            self.id,
            body_expr,
            body_kind,
            self.stmts,
            self.exprs,
            self.conds,
            self.pats,
            self.f_ctxt.top_mod(),
            self.f_ctxt.lazy_func(),
            self.source_map,
            self.quote_info,
            origin,
        );

        self.f_ctxt.leave_item_scope(body);
        body
    }
}
