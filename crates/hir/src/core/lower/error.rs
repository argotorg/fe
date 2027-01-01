use parser::ast::{self, prelude::*};

use super::{
    AbiFieldContext, AbiFieldDiagnostic, AbiFieldDiagnosticKind, FileLowerCtxt,
    attr::{has_named_attr, lower_attrs_without_named, named_attr_specs},
    hir_builder::HirBuilder,
    msg::{create_head_size_assoc_const, create_is_dynamic_assoc_const, create_payload_size_func},
};
use crate::{
    hir_def::{
        AssocConstDef, AttrListId, Body, BodyKind, Expr, FieldDef, FieldDefListId,
        GenericParamListId, IdentId, LitKind, Partial, PathId, Struct, TrackedItemVariant,
        TraitRefId, TypeId, TypeKind,
    },
    span::{ErrorDesugared, HirOrigin},
};

/// Error-related diagnostics accumulated during `#[error]` lowering / validation.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct ErrorDiagnostic {
    pub kind: ErrorDiagnosticKind,
    pub file: common::file::File,
    pub primary_range: parser::TextRange,
    pub struct_name: Option<String>,
    pub field_name: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum ErrorDiagnosticKind {
    GenericErrorStruct,
    EventErrorAttrConflict,
}

pub(super) fn is_error_struct(ast: &ast::Struct) -> bool {
    has_named_attr(ast.attr_list(), "error")
}

pub(super) fn report_event_error_attr_conflict<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    ast: &ast::Struct,
) {
    let struct_name = ast.name().map(|n| n.text().to_string());

    for attr in named_attr_specs(Some(ctxt), ast.attr_list(), "error") {
        let (file, primary_range) = ctxt.source_location(attr.range);
        ctxt.report(ErrorDiagnostic {
            kind: ErrorDiagnosticKind::EventErrorAttrConflict,
            file,
            primary_range,
            struct_name: struct_name.clone(),
            field_name: None,
        });
    }
}

pub(super) fn lower_error_struct<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    ast: ast::Struct,
) -> Struct<'db> {
    let db = ctxt.db();

    let error_desugared = ErrorDesugared {
        expansion: ctxt.generated_origin,
        error_struct: parser::ast::AstPtr::new(&ast),
    };
    let mut builder = HirBuilder::new(ctxt, error_desugared.clone(), ast.syntax());

    let struct_name_token = ast.name();
    let struct_name = struct_name_token.as_ref().map(|n| n.text().to_string());

    // Strip #[error] attribute.
    let attributes = lower_attrs_without_named(builder.ctxt(), ast.attr_list(), "error");

    let vis = super::lower_visibility(&ast);
    let generic_params = GenericParamListId::lower_ast_opt(builder.ctxt(), ast.generic_params());
    let has_generic_params = generic_params.has_declared_params(db);
    if has_generic_params {
        let (file, primary_range) = builder.ctxt().source_location(
            ast.generic_params()
                .map_or_else(|| ast.syntax().text_range(), |g| g.syntax().text_range()),
        );
        builder.ctxt().report(ErrorDiagnostic {
            kind: ErrorDiagnosticKind::GenericErrorStruct,
            file,
            primary_range,
            struct_name: struct_name.clone(),
            field_name: None,
        });
    }

    let where_clause =
        crate::hir_def::WhereClauseId::lower_ast_opt(builder.ctxt(), ast.where_clause());

    let parsed_fields = parse_error_fields(builder.ctxt(), &ast, struct_name.as_deref());

    let fields_hir = FieldDefListId::new(db, parsed_fields.hir_fields);

    let name_ident = IdentId::lower_token_partial(builder.ctxt(), struct_name_token);

    let struct_ = builder.struct_item(
        name_ident,
        attributes,
        vis,
        generic_params,
        where_clause,
        fields_hir,
        ast.carry_token().is_some(),
    );

    // Generate trait impls only when the struct is well-formed
    if !parsed_fields.is_valid {
        return struct_;
    }
    if has_generic_params {
        return struct_;
    }

    let Some(struct_name_str) = struct_name.clone() else {
        return struct_;
    };

    let Some(struct_name_ident) = name_ident.to_opt() else {
        return struct_;
    };
    let self_ty = TypeId::new(
        db,
        TypeKind::Path(Partial::Present(PathId::from_ident(db, struct_name_ident))),
    );

    // Generate impl ErrorVariant<Sol>
    let trait_ref = TraitRefId::new(
        db,
        Partial::Present(
            PathId::from_ident(db, builder.roots().core)
                .push_str(db, "error")
                .push_str_args(db, "ErrorVariant", builder.sol_args()),
        ),
    );

    let field_type_paths = parsed_fields.field_type_paths.clone();
    let field_specs = parsed_fields.field_specs.clone();

    let impl_trait_idx = builder.ctxt().next_impl_trait_idx();
    builder.with_item_scope(
        TrackedItemVariant::ImplTrait(impl_trait_idx),
        move |builder, id| {
            let selector_const = create_selector_const(
                builder.ctxt(),
                error_desugared.clone(),
                &struct_name_str,
                &field_type_paths,
            );
            builder.new_impl_trait(
                id,
                Partial::Present(trait_ref),
                Partial::Present(self_ty),
                vec![],
                vec![selector_const],
                builder.origin(),
            )
        },
    );

    // Generate impl AbiSize
    lower_error_abi_size_impl(&mut builder, self_ty, &field_specs);

    // Generate impl Encode<Sol>
    lower_error_encode_impl(&mut builder, self_ty, &field_specs);

    struct_
}

struct ParsedErrorFields<'db> {
    hir_fields: Vec<FieldDef<'db>>,
    field_type_paths: Vec<PathId<'db>>,
    field_specs: Vec<(IdentId<'db>, TypeId<'db>)>,
    is_valid: bool,
}

fn parse_error_fields<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    ast: &ast::Struct,
    struct_name: Option<&str>,
) -> ParsedErrorFields<'db> {
    let db = ctxt.db();

    let mut hir_fields = Vec::new();
    let mut field_type_paths = Vec::new();
    let mut field_specs = Vec::new();
    let mut is_valid = true;

    let Some(fields) = ast.fields() else {
        return ParsedErrorFields {
            hir_fields,
            field_type_paths,
            field_specs,
            is_valid,
        };
    };

    ctxt.visit_declarations(
        fields.syntax(),
        common::generation::FrozenCodeKind::Fields,
        parser::SyntaxKind::RecordFieldDefList,
        &mut |ctxt, field: ast::RecordFieldDef| {
            super::item::report_unsupported_member_attrs(
                ctxt,
                field.attr_list(),
                "error field",
                field.name().map(|name| name.text().to_string()),
            );
            super::item::report_unsupported_field_mut(ctxt, &field, "error field");
            let attrs = AttrListId::lower_ast_opt(ctxt, field.attr_list());
            let name_ident =
                super::item::lower_declared_name(ctxt, field.name(), field.name_hole());
            let ty_ref = TypeId::lower_ast_partial(ctxt, field.ty());
            let vis = super::lower_field_visibility(&field);

            hir_fields.push(FieldDef::new(attrs, name_ident, ty_ref, vis, false, false));

            let (Some(name_ident), Some(ty)) = (name_ident.to_opt(), ty_ref.to_opt()) else {
                is_valid = false;
                return;
            };

            let TypeKind::Path(Partial::Present(path)) = ty.data(db) else {
                let (file, primary_range) = ctxt.source_location(
                    field
                        .ty()
                        .map_or_else(|| field.syntax().text_range(), |t| t.syntax().text_range()),
                );
                ctxt.report(AbiFieldDiagnostic {
                    kind: if matches!(ty.data(db), TypeKind::Array(..)) {
                        AbiFieldDiagnosticKind::UnsupportedArray
                    } else {
                        AbiFieldDiagnosticKind::Unsupported
                    },
                    context: AbiFieldContext::Error,
                    ty: ty.pretty_print(db),
                    file,
                    primary_range,
                    struct_name: struct_name.map(|s| s.to_string()),
                    field_name: Some(name_ident.data(db).to_string()),
                });
                is_valid = false;
                return;
            };

            field_type_paths.push(*path);
            field_specs.push((name_ident, ty));
        },
    );

    ParsedErrorFields {
        hir_fields,
        field_type_paths,
        field_specs,
        is_valid,
    }
}

/// Build SELECTOR as:
///
/// ```text
/// sol(("StructName", "(", Field1Type::SOL_TYPE, ",", Field2Type::SOL_TYPE, ..., ")"))
/// ```
///
/// This produces a `u32` value matching the Solidity custom error selector.
fn create_selector_const<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    desugared: ErrorDesugared,
    struct_name: &str,
    field_type_paths: &[PathId<'db>],
) -> AssocConstDef<'db> {
    let db = ctxt.db();
    let roots = super::hir_builder::LibRoots::for_ctxt(ctxt);

    let selector_name = IdentId::new(db, "SELECTOR".to_string());
    let selector_ty = TypeId::new(
        db,
        TypeKind::Path(Partial::Present(PathId::from_ident(
            db,
            IdentId::new(db, "u32".to_string()),
        ))),
    );

    let origin: HirOrigin<ast::Expr> = HirOrigin::desugared(desugared);

    let id = ctxt.joined_id(TrackedItemVariant::NamelessBody);
    let mut body_ctxt = super::body::BodyCtxt::new(ctxt, id);

    // sol() callee — std::abi::sol::sol
    let sol_path = PathId::from_ident(db, roots.std)
        .push_str(db, "abi")
        .push_str(db, "sol")
        .push_str(db, "sol");
    let callee = Expr::Path(Partial::Present(sol_path));
    let callee_id = body_ctxt.push_expr(callee, origin.clone());

    // Build the tuple: ("StructName", "(", Field1::SOL_TYPE, ",", ..., ")")
    let mut tuple_elems = Vec::new();

    // A name can exceed String<32>; hash word-sized fragments in order.
    for chunk in super::signature_name_chunks(struct_name) {
        let name_lit = Expr::Lit(LitKind::String(crate::hir_def::StringId::new(
            db,
            chunk.to_string(),
        )));
        tuple_elems.push(body_ctxt.push_expr(name_lit, origin.clone()));
    }

    // "("
    let open_paren = Expr::Lit(LitKind::String(crate::hir_def::StringId::new(
        db,
        "(".to_string(),
    )));
    tuple_elems.push(body_ctxt.push_expr(open_paren, origin.clone()));

    // Field types with comma separators
    for (idx, field_path) in field_type_paths.iter().enumerate() {
        if idx > 0 {
            let comma = Expr::Lit(LitKind::String(crate::hir_def::StringId::new(
                db,
                ",".to_string(),
            )));
            tuple_elems.push(body_ctxt.push_expr(comma, origin.clone()));
        }

        // FieldType::SOL_TYPE
        let sol_type_path = field_path.push_str(db, "SOL_TYPE");
        let sol_type_expr = Expr::Path(Partial::Present(sol_type_path));
        tuple_elems.push(body_ctxt.push_expr(sol_type_expr, origin.clone()));
    }

    // ")"
    let close_paren = Expr::Lit(LitKind::String(crate::hir_def::StringId::new(
        db,
        ")".to_string(),
    )));
    tuple_elems.push(body_ctxt.push_expr(close_paren, origin.clone()));

    // The `AsBytes` tuple impls in `core` stop at arity 16, so nest the
    // elements into chunks when the signature is longer. Byte concatenation is
    // associative, so the nesting doesn't change the hashed bytes.
    const MAX_TUPLE_ARITY: usize = 16;
    while tuple_elems.len() > MAX_TUPLE_ARITY {
        tuple_elems = tuple_elems
            .chunks(MAX_TUPLE_ARITY)
            .map(|chunk| {
                if let [single] = chunk {
                    *single
                } else {
                    body_ctxt.push_expr(Expr::Tuple(chunk.to_vec()), origin.clone())
                }
            })
            .collect();
    }

    // Build the tuple expression and wrap in sol() call
    let tuple_expr = Expr::Tuple(tuple_elems);
    let tuple_id = body_ctxt.push_expr(tuple_expr, origin.clone());

    let call = Expr::Call(
        callee_id,
        vec![crate::hir_def::expr::CallArg {
            label: None,
            expr: tuple_id,
        }],
    );
    let call_id = body_ctxt.push_expr(call, origin.clone());

    let body = Body::new(
        db,
        id,
        call_id,
        BodyKind::Anonymous,
        body_ctxt.stmts,
        body_ctxt.exprs,
        body_ctxt.conds,
        body_ctxt.pats,
        body_ctxt.f_ctxt.top_mod(),
        body_ctxt.f_ctxt.lazy_func(),
        body_ctxt.source_map,
        body_ctxt.quote_info,
        origin,
    );
    body_ctxt.f_ctxt.leave_item_scope(body);

    AssocConstDef {
        attributes: AttrListId::new(db, vec![]),
        name: Partial::Present(selector_name),
        ty: Partial::Present(selector_ty),
        value: Partial::Present(body),
        vis: crate::hir_def::Visibility::Public,
    }
}

fn lower_error_abi_size_impl<'db>(
    builder: &mut HirBuilder<'_, 'db, ErrorDesugared>,
    self_ty: TypeId<'db>,
    field_specs: &[(IdentId<'db>, TypeId<'db>)],
) {
    let db = builder.db();
    let roots = builder.roots();
    let trait_path = PathId::from_ident(db, roots.core)
        .push_str(db, "abi")
        .push_str(db, "AbiSize");
    let trait_ref = Partial::Present(TraitRefId::new(db, Partial::Present(trait_path)));
    let ty = Partial::Present(self_ty);
    let impl_trait_idx = builder.ctxt().next_impl_trait_idx();
    builder.with_item_scope(
        TrackedItemVariant::ImplTrait(impl_trait_idx),
        |builder, id| {
            let consts = vec![
                create_head_size_assoc_const(builder, field_specs),
                create_is_dynamic_assoc_const(builder, field_specs),
            ];
            let impl_trait =
                builder.new_impl_trait(id, trait_ref, ty, vec![], consts, builder.origin());
            create_payload_size_func(builder, field_specs);
            impl_trait
        },
    );
}

fn lower_error_encode_impl<'db>(
    builder: &mut HirBuilder<'_, 'db, ErrorDesugared>,
    self_ty: TypeId<'db>,
    field_specs: &[(IdentId<'db>, TypeId<'db>)],
) {
    let impl_trait_idx = builder.ctxt().next_impl_trait_idx();
    let trait_ref = Partial::Present(builder.core_abi_trait_ref_sol("Encode"));
    let ty = Partial::Present(self_ty);
    builder.with_item_scope(
        TrackedItemVariant::ImplTrait(impl_trait_idx),
        |builder, id| {
            let impl_trait =
                builder.new_impl_trait(id, trait_ref, ty, vec![], vec![], builder.origin());

            builder.encode_func(field_specs);
            impl_trait
        },
    );
}
