use parser::ast::{self, AttrListOwner as _, prelude::AstNode as _};

use crate::{
    hir_def::{
        AttrListId, BlockKind, Body, BodyKind, Contract, ContractInit, ContractRecv,
        ContractRecvArm, ContractRecvArmListId, ContractRecvListId, Expr, FieldDef, FieldDefListId,
        FuncParamListId, Pat, TrackedItemVariant, TypeId,
    },
    lower::{
        FileLowerCtxt,
        attr::{AttrForm, AttrRule, AttrTarget, validate_attr_rules},
        body::BodyCtxt,
        item::lower_uses_clause_opt,
    },
    span::HirOrigin,
};

const SLOT_EXPECTED: &str = "`#[slot(<slot>)]`";
pub(super) const SLOT_TARGETS: &str = "`mut` contract fields";

impl<'db> ContractRecvArmListId<'db> {
    fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, recv_idx: usize, ast: ast::RecvArmList) -> Self {
        let mut arms = Vec::new();
        ctxt.visit_declarations(
            ast.syntax(),
            common::generation::FrozenCodeKind::RecvArms,
            parser::SyntaxKind::RecvArmList,
            &mut |ctxt, arm| {
                arms.push(ContractRecvArm::lower_ast(ctxt, recv_idx, arms.len(), arm));
            },
        );
        Self::new(ctxt.db(), arms)
    }
}

impl<'db> ContractRecvArm<'db> {
    fn lower_ast(
        ctxt: &mut FileLowerCtxt<'db>,
        recv_idx: usize,
        arm_idx: usize,
        ast: ast::RecvArm,
    ) -> Self {
        let variant = TrackedItemVariant::ContractRecvArm {
            recv_idx: recv_idx as u32,
            arm_idx: arm_idx as u32,
        };
        let id = ctxt.joined_id(variant);
        let mut body_ctxt = BodyCtxt::new(ctxt, id);

        let pat = Pat::lower_ast_opt(&mut body_ctxt, ast.pat());
        let effects = lower_uses_clause_opt(body_ctxt.f_ctxt, ast.uses_clause());
        let quoted = !body_ctxt.f_ctxt.quote_frames.is_empty();
        if quoted {
            let bindings = body_ctxt.pattern_shadows(pat);
            body_ctxt.f_ctxt.push_entry_shadows(bindings, effects);
        }
        let lets = body_ctxt.lower_field_lets(pat);
        let body_ast = ast
            .body()
            .map(|b| ast::Expr::cast(b.syntax().clone()).unwrap());
        let body_expr = if let Some(body_ast) = body_ast.clone() {
            Expr::lower_ast_after(&mut body_ctxt, Some(body_ast), lets)
        } else {
            // `Ping {}` in a recv arm is parsed as a record-pattern arm with no
            // explicit body block. Lower that shorthand as an empty block so
            // later typed/semantic stages never see an absent executable body.
            body_ctxt.f_ctxt.enter_block_scope();
            let body_expr =
                body_ctxt.push_expr(Expr::Block(lets, BlockKind::Normal), HirOrigin::None);
            body_ctxt.f_ctxt.leave_block_scope(body_expr);
            body_expr
        };
        if quoted {
            body_ctxt.f_ctxt.pop_quote_capture_shadows();
        }
        let body = body_ctxt.build(body_ast.as_ref(), body_expr, BodyKind::FuncBody);
        let ret_ty = ast.ret_ty().map(|ty| TypeId::lower_ast(ctxt, ty));
        let attributes =
            super::payable::lower_contract_entry_attrs_opt(ctxt, ast.attr_list(), "recv arm");

        ContractRecvArm {
            pat,
            ret_ty,
            effects,
            body,
            attributes,
        }
    }
}

impl<'db> Contract<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::Contract) -> Self {
        let name = super::item::lower_declared_name(ctxt, ast.name(), ast.name_hole());
        let id = ctxt.joined_id(TrackedItemVariant::Contract(name));
        ctxt.enter_item_scope(id, false);

        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        let vis = super::lower_visibility(&ast);
        let fields = lower_contract_fields_opt(ctxt, ast.fields());
        // Contract-level uses clause
        let effects = lower_uses_clause_opt(ctxt, ast.uses_clause());

        let init = ast
            .init_block()
            .map(|init_ast| lower_contract_init(ctxt, init_ast));

        // Recv blocks (message handlers)
        let recvs = {
            let mut data = Vec::new();
            for (recv_idx, r) in ast.recvs().enumerate() {
                super::item::report_unsupported_member_attrs(
                    ctxt,
                    r.attr_list(),
                    "recv block",
                    None,
                );
                super::attr::validate_unknown_attrs_in_restricted_context(
                    ctxt,
                    r.attr_list(),
                    super::attr::AttrTarget::new("recv block", None),
                    super::item::UNSUPPORTED_MEMBER_ATTR_NAMES,
                    "no attributes",
                );
                let msg_path = r.path().map(|p| crate::hir_def::PathId::lower_ast(ctxt, p));
                let arms = r
                    .arms()
                    .map(|arms| ContractRecvArmListId::lower_ast(ctxt, recv_idx, arms))
                    .unwrap_or_else(|| ContractRecvArmListId::new(ctxt.db(), vec![]));
                data.push(ContractRecv { msg_path, arms });
            }
            ContractRecvListId::new(ctxt.db(), data)
        };

        let origin = ctxt.origin_for(&ast);
        let contract = Self::new(
            ctxt.db(),
            id,
            name,
            attributes,
            vis,
            fields,
            effects,
            init,
            recvs,
            ctxt.top_mod(),
            origin,
        );
        ctxt.leave_item_scope(contract)
    }
}

fn lower_contract_fields_opt<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    ast: Option<ast::ContractFields>,
) -> FieldDefListId<'db> {
    match ast {
        Some(cf) => {
            let mut fields = Vec::new();
            ctxt.visit_declarations(
                cf.syntax(),
                common::generation::FrozenCodeKind::Fields,
                parser::SyntaxKind::RecordFieldDefList,
                &mut |ctxt, field| {
                    fields.push(lower_contract_field_def(ctxt, field));
                },
            );
            FieldDefListId::new(ctxt.db(), fields)
        }
        None => FieldDefListId::new(ctxt.db(), Vec::new()),
    }
}

fn lower_contract_field_def<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    ast: ast::RecordFieldDef,
) -> FieldDef<'db> {
    super::item::report_unsupported_member_attrs(ctxt, ast.attr_list(), "field", None);
    let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
    let name = super::item::lower_declared_name(ctxt, ast.name(), ast.name_hole());
    let type_ref = TypeId::lower_ast_partial(ctxt, ast.ty());
    let vis = super::lower_field_visibility(&ast);
    let is_mut = ast.mut_kw().is_some();
    let slot = lower_slot_attr(
        ctxt,
        ast.attr_list(),
        is_mut,
        ast.name().map(|name| name.text().to_string()),
    );

    FieldDef {
        slot,
        ..FieldDef::new(attributes, name, type_ref, vis, false, is_mut)
    }
}

/// Lowers a contract field's `#[slot(e)]` to the body of `e`. An immutable
/// field has no slot: it lives in the contract's code.
fn lower_slot_attr<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    is_mut: bool,
    name: Option<String>,
) -> Option<Body<'db>> {
    let (kind, rule) = if is_mut {
        (
            "contract field",
            AttrRule::supported("slot", AttrForm::SingleExpr, SLOT_EXPECTED),
        )
    } else {
        (
            "immutable contract field",
            AttrRule::unsupported("slot", SLOT_TARGETS),
        )
    };
    validate_attr_rules(ctxt, attrs.clone(), AttrTarget::new(kind, name), &[rule]);
    if !is_mut {
        return None;
    }
    let attr = attrs?.normal_attrs_named("slot").next()?;
    let mut args = attr.args()?.into_iter();
    let (Some(arg), None) = (args.next(), args.next()) else {
        return None;
    };
    match (arg.key(), arg.value()) {
        (None, Some(ast::AttrArgValueKind::Expr(expr))) => {
            Some(Body::lower_ast_nameless(ctxt, expr))
        }
        (Some(path), None) => Some(Body::lower_attr_path(ctxt, path, &arg)),
        _ => None,
    }
}

fn lower_contract_init<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    init_ast: ast::ContractInit,
) -> ContractInit<'db> {
    let db = ctxt.db();

    let attributes =
        super::payable::lower_contract_entry_attrs_opt(ctxt, init_ast.attr_list(), "init block");
    let id = ctxt.joined_id(TrackedItemVariant::ContractInit);
    let params = init_ast
        .params()
        .map(|p| FuncParamListId::lower_ast(ctxt, p, false).0)
        .unwrap_or_else(|| FuncParamListId::new(db, vec![]));
    let effects = lower_uses_clause_opt(ctxt, init_ast.uses_clause());
    let body_ast = init_ast
        .body()
        .map(|b| ast::Expr::cast(b.syntax().clone()).unwrap());
    let quoted = !ctxt.quote_frames.is_empty();
    if quoted {
        let bindings = ctxt.param_shadows(Some(params));
        ctxt.push_entry_shadows(bindings, effects);
    }
    let body = Body::lower_ast_with_variant(
        ctxt,
        body_ast,
        init_ast.params(),
        TrackedItemVariant::ContractInit,
        BodyKind::FuncBody,
    );
    if quoted {
        ctxt.pop_quote_capture_shadows();
    }
    let origin = ctxt.origin_for(&init_ast);

    ContractInit::new(
        db,
        id,
        attributes,
        params,
        effects,
        body,
        ctxt.top_mod(),
        origin,
    )
}
