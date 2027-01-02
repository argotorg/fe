use common::ingot::IngotKind;
use parser::ast::{self, WhereClauseOwner, prelude::*};

use super::{
    FileLowerCtxt,
    attr::{
        AttrForm, AttrRule, AttrTarget, cfg_holds, lower_extern_block_import_module,
        lower_extern_func_import, report_unknown_attrs, report_unsupported_attr,
        validate_attr_rules,
    },
};
use crate::{
    hir_def::{
        AttrListId, Body, BodyKind, CompBinOp, EffectParamListId, FuncParamListId, GenericArg,
        GenericArgListId, GenericParamListId, IdentId, ModeMarker, Partial, PathId, TraitRefId,
        TupleTypeId, TypeBound, TypeId, WhereClauseId, item::*, params::KindBound,
    },
    lower::msg::lower_msg_as_mod,
};

/// Diagnostics produced while lowering or analyzing a `msg` block.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct MsgDiagnostic {
    pub kind: MsgDiagnosticKind,
    pub file: common::file::File,
    /// Range of the primary span.
    pub primary_range: parser::TextRange,
    /// Range of the secondary span, when the diagnostic relates two declarations.
    pub secondary_range: Option<parser::TextRange>,
    pub variant_name: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum MsgDiagnosticKind {
    /// Selector value overflows u32.
    Overflow,
    /// Selector has invalid type (string or bool).
    InvalidType,
    /// No `#[selector]` attribute found.
    Missing,
    /// Selector attribute has invalid form (e.g. `#[selector(value)]` instead of `#[selector = value]`).
    InvalidForm,
    /// Duplicate selector value.
    Duplicate {
        first_variant_name: String,
        selector: u32,
    },
    /// A selector signature argument type doesn't match the field's semantic ABI type.
    AbiTypeMismatch {
        selector_ty: String,
        field_name: String,
        field_abi_ty: String,
        /// Fe type with the selector-declared ABI type, if the stdlib has one.
        suggestion: Option<String>,
    },
    /// The selector signature declares a different number of arguments than
    /// the variant has fields.
    ArityMismatch {
        signature_arity: usize,
        field_count: usize,
    },
    /// The `sol("...")` selector signature is not a well-formed Solidity
    /// function signature.
    MalformedSignature { signature: String, reason: String },
    /// A field type has no supported Solidity ABI representation.
    UnsupportedAbiField { ty: String, reason: String },
    /// A return type has no supported Solidity ABI representation.
    UnsupportedAbiReturn { ty: String, reason: String },
    /// A field type does not satisfy the traits required by generated ABI helpers.
    MissingAbiTraits {
        ty: String,
        traits: Vec<&'static str>,
    },
}

/// Field modifier errors accumulated during record-field lowering.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct FieldModifierError {
    pub kind: FieldModifierErrorKind,
    pub file: common::file::File,
    pub primary_range: parser::TextRange,
    pub field_kind: &'static str,
    pub field_name: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum FieldModifierErrorKind {
    UnsupportedMut,
}

/// Lowers the items of a module whose `#![cfg(..)]` attributes hold.
pub(super) fn lower_declared_name<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    token: Option<parser::SyntaxToken>,
    hole: Option<ast::QuoteHole>,
) -> Partial<IdentId<'db>> {
    if let Some(tok) = token {
        return Partial::Present(IdentId::lower_token(ctxt, tok));
    }
    if let Some(hole) = hole {
        if let Some(common::generation::FrozenHoleValue::Ident(ident)) =
            ctxt.lookup_quote_hole(hole.syntax().text_range())
        {
            return Partial::Present(IdentId::new(ctxt.db(), ident.spelling));
        }
        ctxt.report_generation_error("expected an identifier splice");
    }
    Partial::Absent
}

pub(crate) fn lower_module_items(ctxt: &mut FileLowerCtxt<'_>, items: ast::ItemList) {
    if !cfg_holds(ctxt, items.inner_attr_list(), target("module", None)) {
        return;
    }
    ctxt.visit_item_list(items.syntax(), &mut |ctxt, child| {
        if ast::AttrList::can_cast(child.kind()) {
            return;
        }
        if let Some(item) = ast::Item::cast(child) {
            ItemKind::lower_ast(ctxt, item);
        } else if ctxt.generated_origin.is_some() {
            ctxt.report_generation_error("expected a module item");
        }
    });
}

impl FileLowerCtxt<'_> {
    fn visit_associated_items(
        &mut self,
        list: &parser::SyntaxNode,
        mut visit: impl FnMut(&mut Self, parser::SyntaxNode),
    ) {
        self.visit_item_list(list, &mut |ctxt, child| {
            // Module quotations wrap each declaration in Item. Associated
            // lists contain the same function node without the wrapper.
            if let Some(item) = ast::Item::cast(child.clone()) {
                match item.kind() {
                    Some(ast::ItemKind::Func(f)) => visit(ctxt, f.syntax().clone()),
                    Some(ast::ItemKind::Const(c)) => visit(ctxt, c.syntax().clone()),
                    Some(ast::ItemKind::TypeAlias(t)) => visit(ctxt, t.syntax().clone()),
                    _ => ctxt.report_generation_error("item is not an associated member"),
                }
            } else {
                visit(ctxt, child);
            }
        });
    }
}

const ARITHMETIC_FORM: AttrForm = AttrForm::SingleArg {
    allow_bare: false,
    allowed_args: &["checked", "unchecked"],
};
const INLINE_FORM: AttrForm = AttrForm::SingleArg {
    allow_bare: true,
    allowed_args: &["always", "never"],
};
const UNROLL_FORM: AttrForm = AttrForm::SingleArg {
    allow_bare: true,
    allowed_args: &["never"],
};
const BARE_FORM: AttrForm = AttrForm::Bare;
const IMPORT_BLOCK_FORM: AttrForm = AttrForm::Import { allow_name: false };
const IMPORT_FUNC_FORM: AttrForm = AttrForm::Import { allow_name: true };
const POINTER_FORM: AttrForm = AttrForm::SingleArg {
    allow_bare: false,
    allowed_args: &["storage", "transient", "calldata", "code"],
};
/// `fe test` reads these keys; it checks their values when it runs the test.
const TEST_FORM: AttrForm = AttrForm::Keys {
    allowed_keys: &["should_revert", "panic", "selector", "balance"],
};

const ARITHMETIC_EXPECTED: &str = "`#[arithmetic(checked)]` or `#[arithmetic(unchecked)]`";
const INLINE_EXPECTED: &str = "`#[inline]`, `#[inline(always)]`, or `#[inline(never)]`";
const MUST_USE_EXPECTED: &str = "`#[must_use]`";
const IMPORT_BLOCK_EXPECTED: &str = "`#[import(module = \"...\")]`";
const IMPORT_FUNC_EXPECTED: &str = "`#[import(name = \"...\")]`, `#[import(module = \"...\")]`, or `#[import(module = \"...\", name = \"...\")]`";
const POINTER_EXPECTED: &str = "`#[pointer(storage)]`, `#[pointer(transient)]`, \
     `#[pointer(calldata)]`, or `#[pointer(code)]`";
const TEST_EXPECTED: &str = "`#[test]`, or `#[test(..)]` with arguments among `should_revert`, \
                             `panic = ..`, `selector = ..` and `balance = ..`";

const ARITHMETIC_TARGETS: &str = "functions and modules";
const EVENT_TARGETS: &str = "structs";
const ERROR_TARGETS: &str = "structs";
const ABI_TARGETS: &str = "structs";
const MUST_USE_TARGETS: &str = "functions, structs, and enums";
const VIEW_TARGETS: &str = "structs and enums";
const RAW_PLACE_TARGETS: &str = "functions";
const COLD_TARGETS: &str = "functions";
pub(super) const IMPORT_TARGETS: &str = "`extern` blocks and `extern` functions";
const PAYABLE_TARGETS: &str = "init blocks and recv arms";
const EXPORT_TARGETS: &str = "free functions";
const INDEXED_TARGETS: &str = "event fields";
const POINTER_TARGETS: &str = "type aliases in `core`";
const CFG_TARGETS: &str = "items and modules";
const MANUAL_CONTRACT_ROOT_TARGETS: &str =
    "parameterless non-generic unit-returning free functions";

fn target(kind: &'static str, name: Option<String>) -> AttrTarget {
    AttrTarget::new(kind, name)
}

/// Reports unknown attributes in `attrs`, then checks it against `rules`.
fn validate_item_attr_rules<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    target: AttrTarget,
    rules: &[AttrRule],
) {
    report_unknown_attrs(ctxt, attrs.clone(), target.clone());
    validate_attr_rules(ctxt, attrs, target, rules);
}

fn validate_mod_attrs<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    name: Option<String>,
) {
    validate_item_attr_rules(
        ctxt,
        attrs,
        target("mod", name),
        &[
            AttrRule::supported("arithmetic", ARITHMETIC_FORM, ARITHMETIC_EXPECTED),
            AttrRule::unsupported("event", EVENT_TARGETS),
            AttrRule::unsupported("error", ERROR_TARGETS),
            AttrRule::unsupported("abi", ABI_TARGETS),
            AttrRule::unsupported("must_use", MUST_USE_TARGETS),
            AttrRule::unsupported("raw_place", RAW_PLACE_TARGETS),
            AttrRule::unsupported("cold", COLD_TARGETS),
            AttrRule::unsupported("export", EXPORT_TARGETS),
            AttrRule::unsupported("import", IMPORT_TARGETS),
            AttrRule::unsupported("payable", PAYABLE_TARGETS),
            AttrRule::unsupported("contract_init", MANUAL_CONTRACT_ROOT_TARGETS),
            AttrRule::unsupported("contract_runtime", MANUAL_CONTRACT_ROOT_TARGETS),
        ],
    );
}

pub(super) fn validate_module_inner_attrs<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
) {
    validate_item_attr_rules(
        ctxt,
        attrs,
        target("module", None),
        &[
            AttrRule::supported("arithmetic", ARITHMETIC_FORM, ARITHMETIC_EXPECTED),
            AttrRule::unsupported("must_use", MUST_USE_TARGETS),
            AttrRule::unsupported("cold", COLD_TARGETS),
            AttrRule::unsupported("import", IMPORT_TARGETS),
            AttrRule::unsupported("payable", PAYABLE_TARGETS),
            AttrRule::unsupported("abi", ABI_TARGETS),
            AttrRule::unsupported("contract_init", MANUAL_CONTRACT_ROOT_TARGETS),
            AttrRule::unsupported("contract_runtime", MANUAL_CONTRACT_ROOT_TARGETS),
        ],
    );
}

/// Where a function is declared, which decides the attributes it takes.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum FuncKind {
    Free,
    Associated,
    Extern,
}

pub(super) fn validate_func_attrs<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    kind: FuncKind,
    name: Option<String>,
) {
    let arithmetic = if kind == FuncKind::Extern {
        AttrRule::unsupported("arithmetic", ARITHMETIC_TARGETS)
    } else {
        AttrRule::supported("arithmetic", ARITHMETIC_FORM, ARITHMETIC_EXPECTED)
    };
    let export = if kind == FuncKind::Free {
        AttrRule::supported_unsafe("export", BARE_FORM, "`#[unsafe(export)]`")
    } else {
        AttrRule::unsupported("export", EXPORT_TARGETS)
    };
    let import = if kind == FuncKind::Extern {
        AttrRule::supported("import", IMPORT_FUNC_FORM, IMPORT_FUNC_EXPECTED)
    } else {
        AttrRule::unsupported("import", IMPORT_TARGETS)
    };
    let target_kind = if kind == FuncKind::Extern {
        "extern fn"
    } else {
        "fn"
    };
    if kind != FuncKind::Free {
        report_unsupported_attr(
            ctxt,
            attrs.clone(),
            "cfg",
            target(target_kind, name.clone()),
            CFG_TARGETS,
        );
    }
    validate_item_attr_rules(
        ctxt,
        attrs,
        target(target_kind, name),
        &[
            arithmetic,
            export,
            import,
            AttrRule::supported("inline", INLINE_FORM, INLINE_EXPECTED),
            AttrRule::supported("must_use", BARE_FORM, MUST_USE_EXPECTED),
            AttrRule::supported("raw_place", BARE_FORM, "`#[raw_place]`"),
            AttrRule::supported("cold", BARE_FORM, "`#[cold]`"),
            AttrRule::supported("test", TEST_FORM, TEST_EXPECTED),
            AttrRule::unsupported("view", VIEW_TARGETS),
            AttrRule::unsupported("event", EVENT_TARGETS),
            AttrRule::unsupported("error", ERROR_TARGETS),
            AttrRule::unsupported("abi", ABI_TARGETS),
            AttrRule::unsupported("payable", PAYABLE_TARGETS),
        ],
    );
}

fn validate_extern_attrs<'db>(ctxt: &mut FileLowerCtxt<'db>, attrs: Option<ast::AttrList>) {
    validate_attr_rules(
        ctxt,
        attrs,
        target("extern", None),
        &[
            AttrRule::supported("import", IMPORT_BLOCK_FORM, IMPORT_BLOCK_EXPECTED),
            AttrRule::unsupported("arithmetic", ARITHMETIC_TARGETS),
            AttrRule::unsupported("event", EVENT_TARGETS),
            AttrRule::unsupported("error", ERROR_TARGETS),
            AttrRule::unsupported("abi", ABI_TARGETS),
            AttrRule::unsupported("must_use", MUST_USE_TARGETS),
            AttrRule::unsupported("raw_place", RAW_PLACE_TARGETS),
            AttrRule::unsupported("cold", COLD_TARGETS),
            AttrRule::unsupported("export", EXPORT_TARGETS),
            AttrRule::unsupported("payable", PAYABLE_TARGETS),
            AttrRule::unsupported("contract_init", MANUAL_CONTRACT_ROOT_TARGETS),
            AttrRule::unsupported("contract_runtime", MANUAL_CONTRACT_ROOT_TARGETS),
        ],
    );
}

fn validate_struct_attrs<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    name: Option<String>,
) {
    validate_item_attr_rules(
        ctxt,
        attrs,
        target("struct", name),
        &[
            AttrRule::unsupported("arithmetic", ARITHMETIC_TARGETS),
            AttrRule::supported("event", BARE_FORM, "`#[event]`"),
            AttrRule::supported("error", BARE_FORM, "`#[error]`"),
            AttrRule::supported("abi", BARE_FORM, "`#[abi]`"),
            AttrRule::supported("must_use", BARE_FORM, MUST_USE_EXPECTED),
            AttrRule::supported("view", BARE_FORM, "`#[view]`"),
            AttrRule::unsupported("raw_place", RAW_PLACE_TARGETS),
            AttrRule::unsupported("cold", COLD_TARGETS),
            AttrRule::unsupported("export", EXPORT_TARGETS),
            AttrRule::unsupported("import", IMPORT_TARGETS),
            AttrRule::unsupported("payable", PAYABLE_TARGETS),
            AttrRule::unsupported("contract_init", MANUAL_CONTRACT_ROOT_TARGETS),
            AttrRule::unsupported("contract_runtime", MANUAL_CONTRACT_ROOT_TARGETS),
        ],
    );
}

fn validate_enum_attrs<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    name: Option<String>,
) {
    validate_item_attr_rules(
        ctxt,
        attrs,
        target("enum", name),
        &[
            AttrRule::unsupported("arithmetic", ARITHMETIC_TARGETS),
            AttrRule::unsupported("event", EVENT_TARGETS),
            AttrRule::unsupported("error", ERROR_TARGETS),
            AttrRule::unsupported("abi", ABI_TARGETS),
            AttrRule::supported("must_use", BARE_FORM, MUST_USE_EXPECTED),
            AttrRule::supported("view", BARE_FORM, "`#[view]`"),
            AttrRule::unsupported("raw_place", RAW_PLACE_TARGETS),
            AttrRule::unsupported("cold", COLD_TARGETS),
            AttrRule::unsupported("export", EXPORT_TARGETS),
            AttrRule::unsupported("import", IMPORT_TARGETS),
            AttrRule::unsupported("payable", PAYABLE_TARGETS),
            AttrRule::unsupported("contract_init", MANUAL_CONTRACT_ROOT_TARGETS),
            AttrRule::unsupported("contract_runtime", MANUAL_CONTRACT_ROOT_TARGETS),
        ],
    );
}

/// `#[pointer(space)]` names core's built-in pointer into `space`.
fn validate_type_alias_attrs<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    name: Option<String>,
) {
    let db = ctxt.db();
    let pointer = if ctxt.top_mod().ingot(db).kind(db) == IngotKind::Core {
        AttrRule::supported("pointer", POINTER_FORM, POINTER_EXPECTED)
    } else {
        AttrRule::unsupported("pointer", POINTER_TARGETS)
    };
    validate_item_attr_rules(
        ctxt,
        attrs,
        target("type alias", name),
        &[
            pointer,
            AttrRule::unsupported("arithmetic", ARITHMETIC_TARGETS),
            AttrRule::unsupported("event", EVENT_TARGETS),
            AttrRule::unsupported("error", ERROR_TARGETS),
            AttrRule::unsupported("abi", ABI_TARGETS),
            AttrRule::unsupported("must_use", MUST_USE_TARGETS),
            AttrRule::unsupported("raw_place", RAW_PLACE_TARGETS),
            AttrRule::unsupported("cold", COLD_TARGETS),
            AttrRule::unsupported("export", EXPORT_TARGETS),
            AttrRule::unsupported("import", IMPORT_TARGETS),
            AttrRule::unsupported("payable", PAYABLE_TARGETS),
            AttrRule::unsupported("contract_init", MANUAL_CONTRACT_ROOT_TARGETS),
            AttrRule::unsupported("contract_runtime", MANUAL_CONTRACT_ROOT_TARGETS),
        ],
    );
}

fn validate_unsupported_item_attrs<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    kind: &'static str,
    name: Option<String>,
) {
    validate_item_attr_rules(
        ctxt,
        attrs,
        target(kind, name),
        &[
            AttrRule::unsupported("arithmetic", ARITHMETIC_TARGETS),
            AttrRule::unsupported("event", EVENT_TARGETS),
            AttrRule::unsupported("error", ERROR_TARGETS),
            AttrRule::unsupported("abi", ABI_TARGETS),
            AttrRule::unsupported("must_use", MUST_USE_TARGETS),
            AttrRule::unsupported("raw_place", RAW_PLACE_TARGETS),
            AttrRule::unsupported("cold", COLD_TARGETS),
            AttrRule::unsupported("export", EXPORT_TARGETS),
            AttrRule::unsupported("import", IMPORT_TARGETS),
            AttrRule::unsupported("payable", PAYABLE_TARGETS),
            AttrRule::unsupported("contract_init", MANUAL_CONTRACT_ROOT_TARGETS),
            AttrRule::unsupported("contract_runtime", MANUAL_CONTRACT_ROOT_TARGETS),
        ],
    );
}

/// Validates the attributes of an associated const, type, shape or `uses`
/// row, which `cfg` doesn't apply to.
pub(super) fn validate_assoc_item_attrs<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    kind: &'static str,
    name: Option<String>,
) {
    report_unsupported_attr(
        ctxt,
        attrs.clone(),
        "cfg",
        target(kind, name.clone()),
        CFG_TARGETS,
    );
    validate_unsupported_item_attrs(ctxt, attrs, kind, name);
}

pub(super) fn validate_for_loop_attrs<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
) {
    validate_item_attr_rules(
        ctxt,
        attrs,
        target("for loop", None),
        &[
            AttrRule::supported("unroll", UNROLL_FORM, "`#[unroll]` or `#[unroll(never)]`"),
            AttrRule::unsupported("payable", PAYABLE_TARGETS),
            AttrRule::unsupported("cfg", CFG_TARGETS),
            AttrRule::unsupported("import", IMPORT_TARGETS),
            AttrRule::unsupported("contract_init", MANUAL_CONTRACT_ROOT_TARGETS),
            AttrRule::unsupported("contract_runtime", MANUAL_CONTRACT_ROOT_TARGETS),
        ],
    );
}

/// Reports unknown attributes, and `payable` and `cfg`, on a field or variant.
pub(super) fn validate_member_attrs<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    kind: &'static str,
    name: Option<String>,
) {
    report_unknown_attrs(ctxt, attrs.clone(), target(kind, name.clone()));
    report_unsupported_member_attrs(ctxt, attrs, kind, name);
}

pub(super) const UNSUPPORTED_MEMBER_ATTR_NAMES: &[&str] = &[
    "payable",
    "cfg",
    "import",
    "contract_init",
    "contract_runtime",
];

/// Reports `payable`, `cfg`, `import`, and manual contract root attrs on a field, variant or other part of an item.
pub(super) fn report_unsupported_member_attrs<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    kind: &'static str,
    name: Option<String>,
) {
    validate_attr_rules(
        ctxt,
        attrs,
        target(kind, name),
        &[
            AttrRule::unsupported("payable", PAYABLE_TARGETS),
            AttrRule::unsupported("cfg", CFG_TARGETS),
            AttrRule::unsupported("import", IMPORT_TARGETS),
            AttrRule::unsupported("contract_init", MANUAL_CONTRACT_ROOT_TARGETS),
            AttrRule::unsupported("contract_runtime", MANUAL_CONTRACT_ROOT_TARGETS),
        ],
    );
}

pub(super) fn report_unsupported_field_mut<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    field: &ast::RecordFieldDef,
    field_kind: &'static str,
) {
    let Some(mut_kw) = field.mut_kw() else {
        return;
    };
    let (file, primary_range) = ctxt.source_location(mut_kw.text_range());
    ctxt.report(FieldModifierError {
        kind: FieldModifierErrorKind::UnsupportedMut,
        file,
        primary_range,
        field_kind,
        field_name: field.name().map(|name| name.text().to_string()),
    });
}

fn report_indexed_attrs_outside_event_struct<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    ast: &ast::Struct,
) {
    let Some(fields) = ast.fields() else { return };
    for field in fields {
        report_unsupported_attr(
            ctxt,
            field.attr_list(),
            "indexed",
            target(
                "struct field",
                field.name().map(|name| name.text().to_string()),
            ),
            INDEXED_TARGETS,
        );
    }
}

impl<'db> ItemKind<'db> {
    /// Lowers `ast` if its `cfg` attributes hold.
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::Item) {
        let (Some(kind), true) = (
            ast.kind(),
            cfg_holds(ctxt, ast.attr_list(), target("item", None)),
        ) else {
            return;
        };

        match kind {
            ast::ItemKind::Mod(mod_) => {
                validate_mod_attrs(
                    ctxt,
                    mod_.attr_list(),
                    mod_.name().map(|n| n.text().to_string()),
                );
                Mod::lower_ast(ctxt, mod_);
            }
            ast::ItemKind::Func(fn_) => {
                validate_func_attrs(
                    ctxt,
                    fn_.attr_list(),
                    FuncKind::Free,
                    fn_.sig().name().map(|name| name.text().to_string()),
                );
                if ctxt.generated_origin.is_some() && fn_.body().is_none() {
                    ctxt.report_generation_error("generated function requires a body");
                    return;
                }
                Func::lower_ast(ctxt, fn_);
            }
            ast::ItemKind::Struct(struct_) => {
                validate_struct_attrs(
                    ctxt,
                    struct_.attr_list(),
                    struct_.name().map(|name| name.text().to_string()),
                );
                Struct::lower_ast(ctxt, struct_);
            }
            ast::ItemKind::Contract(contract) => {
                validate_unsupported_item_attrs(
                    ctxt,
                    contract.attr_list(),
                    "contract",
                    contract.name().map(|name| name.text().to_string()),
                );
                Contract::lower_ast(ctxt, contract);
            }
            ast::ItemKind::Enum(enum_) => {
                validate_enum_attrs(
                    ctxt,
                    enum_.attr_list(),
                    enum_.name().map(|name| name.text().to_string()),
                );
                Enum::lower_ast(ctxt, enum_);
            }
            ast::ItemKind::Msg(msg) => {
                validate_unsupported_item_attrs(
                    ctxt,
                    msg.attr_list(),
                    "msg",
                    msg.name().map(|name| name.text().to_string()),
                );
                lower_msg_as_mod(ctxt, msg);
            }
            ast::ItemKind::TypeAlias(alias) => {
                validate_type_alias_attrs(
                    ctxt,
                    alias.attr_list(),
                    alias.alias().map(|name| name.text().to_string()),
                );
                TypeAlias::lower_ast(ctxt, alias);
            }
            ast::ItemKind::Impl(impl_) => {
                validate_unsupported_item_attrs(ctxt, impl_.attr_list(), "impl", None);
                Impl::lower_ast(ctxt, impl_);
            }
            ast::ItemKind::Trait(trait_) => {
                validate_unsupported_item_attrs(
                    ctxt,
                    trait_.attr_list(),
                    "trait",
                    trait_.name().map(|name| name.text().to_string()),
                );
                Trait::lower_ast(ctxt, trait_);
            }
            ast::ItemKind::ImplTrait(impl_trait) => {
                validate_unsupported_item_attrs(ctxt, impl_trait.attr_list(), "impl trait", None);
                ImplTrait::lower_ast(ctxt, impl_trait);
            }
            ast::ItemKind::Const(const_) => {
                validate_unsupported_item_attrs(
                    ctxt,
                    const_.attr_list(),
                    "const",
                    const_.name().map(|name| name.text().to_string()),
                );
                Const::lower_ast(ctxt, const_);
            }
            ast::ItemKind::StaticAssert(assert_) => {
                validate_unsupported_item_attrs(
                    ctxt,
                    assert_.attr_list(),
                    "static assertion",
                    None,
                );
                StaticAssert::lower_ast(ctxt, assert_);
            }
            ast::ItemKind::Use(use_) => {
                validate_unsupported_item_attrs(ctxt, use_.attr_list(), "use", None);
                Use::lower_ast(ctxt, use_);
            }
            ast::ItemKind::Extern(extern_) => {
                validate_extern_attrs(ctxt, extern_.attr_list());
                let prev_import_module = ctxt.extern_import_module;
                ctxt.extern_import_module =
                    lower_extern_block_import_module(ctxt, extern_.attr_list());
                if let Some(extern_block) = extern_.extern_block() {
                    for child in extern_block.syntax().children() {
                        if let Some(fn_) = ast::Func::cast(child.clone()) {
                            validate_func_attrs(
                                ctxt,
                                fn_.attr_list(),
                                FuncKind::Extern,
                                fn_.sig().name().map(|name| name.text().to_string()),
                            );
                            Func::lower_ast_extern(ctxt, fn_);
                        } else if let Some(hole) = ast::QuoteHole::cast(child.clone()) {
                            if let Some(common::generation::FrozenHoleValue::Code(code)) =
                                ctxt.lookup_quote_hole(hole.syntax().text_range())
                            {
                                ctxt.lower_frozen_extern_items(&code);
                            }
                        } else if let Some(hole) = ast::QuoteHoleExpr::cast(child)
                            && let Some(common::generation::FrozenHoleValue::Code(code)) =
                                ctxt.lookup_quote_hole(hole.syntax().text_range())
                        {
                            ctxt.lower_frozen_extern_items(&code);
                        }
                    }
                }
                ctxt.extern_import_module = prev_import_module;
            }
        }
    }
}

impl<'db> Mod<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::Mod) -> Self {
        let name = lower_declared_name(ctxt, ast.name(), ast.name_hole());
        let is_malformed_dual = ast.generate_provider().is_some() && ast.generate_expr().is_some();
        let generate_provider = if ast.items().is_none() && !is_malformed_dual {
            ast.generate_provider()
                .and_then(|wp| wp.provider())
                .map(|ty| TypeId::lower_ast(ctxt, ty))
        } else {
            None
        };
        let generate_body =
            if ast.items().is_none() && !is_malformed_dual && generate_provider.is_none() {
                ast.generate_expr().map(|expr| {
                    Body::lower_ast_with_variant(
                        ctxt,
                        Some(expr),
                        None,
                        TrackedItemVariant::ModGenerateBody(name),
                        BodyKind::Anonymous,
                    )
                })
            } else {
                None
            };
        let id = ctxt.joined_id(TrackedItemVariant::Mod(name));
        ctxt.enter_item_scope(id, true);

        ctxt.insert_synthetic_prelude_use();

        validate_module_inner_attrs(ctxt, ast.items().and_then(|items| items.inner_attr_list()));
        let attributes = AttrListId::lower_ast_merged(
            ctxt,
            ast.attr_list(),
            ast.items().and_then(|items| items.inner_attr_list()),
        );
        let vis = super::lower_visibility(&ast);

        let is_generated = generate_provider.is_some() || generate_body.is_some();
        let generate_request_key = if is_generated {
            if ctxt.generated_origin.is_some() {
                let msg = if generate_body.is_some() {
                    "nested generated module `mod ... = ...` inside generated output is not supported"
                } else {
                    "nested generated module `mod ... with (...)` inside generated output is not supported"
                };
                ctxt.report_generation_error(msg);
                None
            } else {
                let db = ctxt.db();
                ctxt.top_mod().file(db).url(db).map(|url| {
                    common::generation::RequestKey::new(
                        url,
                        ast.syntax().text_range(),
                        common::generation::RequestKind::Module,
                    )
                })
            }
        } else {
            None
        };

        let mut is_pending_generated = is_generated;
        if generate_request_key.is_some() {
            let slot = ctxt.next_module_request_slot();
            let db = ctxt.db();
            let analysis_db = db.as_analysis_db();
            let stage = ctxt.top_mod().stage(db);
            let ingot = ctxt.top_mod().ingot(db);
            match stage {
                common::ingot::Stage::InterfaceInput => {
                    is_pending_generated = true;
                }
                common::ingot::Stage::ClosedInterface => {
                    if crate::core::generation::ingot_interface_ok(analysis_db, ingot)
                        && let crate::core::generation::RequestEvalOutcome::Ok(plan) =
                            crate::core::generation::eval_module_request(analysis_db, ingot, slot)
                    {
                        is_pending_generated = false;
                        let prev_origin = ctxt.generated_origin;
                        let prev_request = std::mem::replace(
                            &mut ctxt.active_generation_request,
                            generate_request_key.clone(),
                        );
                        ctxt.generated_origin = Some(parser::ast::SyntaxNodePtr::new(ast.syntax()));
                        ctxt.lower_frozen_module_items(&plan.items);
                        ctxt.generated_origin = prev_origin;
                        ctxt.active_generation_request = prev_request;
                    }
                }
                common::ingot::Stage::Prepared => {
                    if crate::core::generation::ingot_generation_gate(analysis_db, ingot)
                        && let crate::core::generation::RequestEvalOutcome::Ok(plan) =
                            crate::core::generation::eval_module_request(analysis_db, ingot, slot)
                    {
                        is_pending_generated = false;
                        let prev_origin = ctxt.generated_origin;
                        let prev_request = std::mem::replace(
                            &mut ctxt.active_generation_request,
                            generate_request_key.clone(),
                        );
                        ctxt.generated_origin = Some(parser::ast::SyntaxNodePtr::new(ast.syntax()));
                        ctxt.lower_frozen_module_items(&plan.items);
                        ctxt.generated_origin = prev_origin;
                        ctxt.active_generation_request = prev_request;
                    }
                }
            }
        } else if let Some(items) = ast.items() {
            lower_module_items(ctxt, items);
        }

        let origin = ctxt.origin_for(&ast);
        let mod_ = Self::new(
            ctxt.db(),
            id,
            name,
            attributes,
            vis,
            generate_provider,
            generate_body,
            generate_request_key,
            is_pending_generated,
            ctxt.top_mod(),
            origin,
        );
        ctxt.leave_item_scope(mod_)
    }
}

impl<'db> Func<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::Func) -> Self {
        Self::lower_ast_impl(ctxt, ast, false, None, None)
    }

    pub(super) fn lower_ast_extern(ctxt: &mut FileLowerCtxt<'db>, ast: ast::Func) -> Self {
        let extern_import = lower_extern_func_import(ctxt, ast.attr_list());
        Self::lower_ast_impl(ctxt, ast, true, None, extern_import)
    }

    pub(super) fn lower_signature(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: &ast::Func,
        is_extern: bool,
    ) -> DerivedSignature<'db> {
        let sig = ast.sig();
        let generic_params = GenericParamListId::lower_ast_opt(ctxt, sig.generic_params());
        let where_clause = WhereClauseId::lower_ast_opt(ctxt, sig.where_clause());
        let (params, is_variadic) = match sig.params() {
            Some(list) => {
                let (params, variadic) = FuncParamListId::lower_ast(ctxt, list, is_extern);
                (Partial::Present(params), variadic)
            }
            None => (Partial::Absent, false),
        };
        let ret_ty = sig.ret_ty().map(|ty| TypeId::lower_ast(ctxt, ty));
        let effects = lower_uses_clause_opt(ctxt, ast.sig().uses_clause());
        let vis = super::lower_visibility(ast);
        let is_unsafe = super::lower_is_unsafe(ast);
        let is_const = ast.const_kw().is_some();
        let modifiers = FuncModifiers {
            is_variadic,
            ..FuncModifiers::new(vis, is_unsafe, is_const, is_extern)
        };
        DerivedSignature {
            quote_frame: ctxt.active_quote_origin().map(|origin| origin.frame_id),
            generics: generic_params,
            predicates: where_clause,
            params,
            effects,
            result: ret_ty,
            modifiers,
        }
    }

    pub(super) fn lower_ast_impl(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: ast::Func,
        is_extern: bool,
        interface: Option<super::generated::PendingInterface<'db>>,
        extern_import: Option<ExternImport<'db>>,
    ) -> Self {
        let sig = ast.sig();
        let name = lower_declared_name(ctxt, sig.name(), sig.name_hole());
        let id = ctxt.joined_id(TrackedItemVariant::Func(name));
        ctxt.enter_item_scope(id, false);

        let interface = interface.map(|pending| {
            ctxt.quote_frames.push(pending.frame);
            let shadows = ctxt.generic_param_shadows(pending.func.sig().generic_params());
            ctxt.push_quote_capture_shadows(shadows);
            let signature = Self::lower_signature(ctxt, &pending.func, false);
            ctxt.quote_frames.pop();
            signature
        });

        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        let pushed_shadows = !ctxt.quote_frames.is_empty();
        if pushed_shadows {
            let shadows = ctxt.generic_param_shadows(sig.generic_params());
            ctxt.push_quote_capture_shadows(shadows);
        }
        let DerivedSignature {
            quote_frame: _,
            generics: generic_params,
            predicates: where_clause,
            params,
            effects,
            result: ret_ty,
            modifiers,
        } = Self::lower_signature(ctxt, &ast, is_extern);
        // A body that declares items is lowered with the module, which resolves
        // their imports and collects their impls. Other bodies are lowered when
        // first needed (`Func::body`).
        if pushed_shadows {
            let bindings = ctxt.param_shadows(params.to_opt());
            ctxt.push_entry_shadows(bindings, effects);
        }
        let eager_body = ast
            .body()
            .filter(|body| ctxt.generated_origin.is_some() || body.declares_items())
            .map(|body| Body::lower_func_body(ctxt, &ast, body));
        if pushed_shadows {
            ctxt.pop_quote_capture_shadows();
        }
        let origin = ctxt.origin_for(&ast);
        let top_mod = ctxt.top_mod();

        let fn_ = Self::new(
            ctxt.db(),
            id,
            name,
            attributes,
            generic_params,
            where_clause,
            params,
            effects,
            ret_ty,
            (modifiers, interface, extern_import),
            eager_body,
            top_mod,
            origin,
        );
        if pushed_shadows {
            ctxt.pop_quote_capture_shadows();
        }
        ctxt.leave_item_scope(fn_)
    }
}

impl<'db> Struct<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::Struct) -> Self {
        let is_tuple = ast.fields().is_some_and(|fields| fields.is_tuple());
        if is_tuple {
            // Event, error and ABI structs derive their code from named fields.
            let name = ast.name().map(|name| name.text().to_string());
            for attr in ["event", "error", "abi"] {
                report_unsupported_attr(
                    ctxt,
                    ast.attr_list(),
                    attr,
                    target("tuple struct", name.clone()),
                    "record structs",
                );
            }
            report_indexed_attrs_outside_event_struct(ctxt, &ast);
            return Self::lower_plain(ctxt, ast, true);
        }

        let is_event_struct = super::event::is_event_struct(&ast);
        let is_error_struct = super::error::is_error_struct(&ast);
        let is_abi_struct = super::abi_struct::is_abi_struct(&ast);

        if is_event_struct && is_error_struct {
            super::error::report_event_error_attr_conflict(ctxt, &ast);
        }
        if is_abi_struct && (is_event_struct || is_error_struct) {
            super::abi_struct::report_abi_attr_conflict(ctxt, &ast);
        }
        if is_event_struct {
            return super::event::lower_event_struct(ctxt, ast);
        }
        if is_error_struct {
            report_indexed_attrs_outside_event_struct(ctxt, &ast);
            return super::error::lower_error_struct(ctxt, ast);
        }

        report_indexed_attrs_outside_event_struct(ctxt, &ast);
        if is_abi_struct {
            return super::abi_struct::lower_abi_struct(ctxt, ast);
        }

        Self::lower_plain(ctxt, ast, false)
    }

    fn lower_plain(ctxt: &mut FileLowerCtxt<'db>, ast: ast::Struct, is_tuple: bool) -> Self {
        let name = lower_declared_name(ctxt, ast.name(), ast.name_hole());
        let id = ctxt.joined_id(TrackedItemVariant::Struct(name));
        ctxt.enter_item_scope(id, false);

        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        let vis = super::lower_visibility(&ast);
        let pushed_shadows = !ctxt.quote_frames.is_empty();
        if pushed_shadows {
            let shadows = ctxt.generic_param_shadows(ast.generic_params());
            ctxt.push_quote_capture_shadows(shadows);
        }
        let generic_params = GenericParamListId::lower_ast_opt(ctxt, ast.generic_params());
        let where_clause = WhereClauseId::lower_ast_opt(ctxt, ast.where_clause());
        let fields = FieldDefListId::lower_ast_opt_with_context(ctxt, ast.fields(), "struct field");
        let origin = ctxt.origin_for(&ast);

        let struct_ = Self::new(
            ctxt.db(),
            id,
            name,
            attributes,
            vis,
            generic_params,
            where_clause,
            fields,
            is_tuple,
            ctxt.top_mod(),
            origin,
        );
        if pushed_shadows {
            ctxt.pop_quote_capture_shadows();
        }
        ctxt.leave_item_scope(struct_)
    }
}

pub(super) fn lower_uses_clause_opt<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    uses: Option<ast::UsesClause>,
) -> EffectParamListId<'db> {
    let (list, param) = uses.map_or((None, None), |uses| (uses.param_list(), uses.param()));
    lower_uses_params(ctxt, list, param)
}

/// Lowers the effects of a `uses` clause or row: a list or a single entry.
fn lower_uses_params<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    list: Option<ast::UsesParamList>,
    param: Option<ast::UsesParam>,
) -> EffectParamListId<'db> {
    use crate::hir_def::EffectParam;

    fn lower<'db>(ctxt: &mut FileLowerCtxt<'db>, p: ast::UsesParam) -> EffectParam<'db> {
        EffectParam {
            name: lower_declared_name(ctxt, p.name().map(|n| n.syntax().clone()), p.name_hole())
                .to_opt(),
            key_ty: TypeId::lower_ast_partial(ctxt, p.ty()),
            mode: if p.mut_token().is_some() {
                ModeMarker::Mut
            } else if p.maybe_mut_token().is_some() {
                ModeMarker::MaybeMut
            } else {
                ModeMarker::None
            },
        }
    }
    fn extend<'db>(
        ctxt: &mut FileLowerCtxt<'db>,
        list: ast::UsesParamList,
        out: &mut Vec<EffectParam<'db>>,
    ) {
        for child in list.syntax().children() {
            if let Some(p) = ast::UsesParam::cast(child.clone()) {
                out.push(lower(ctxt, p));
            } else if let Some(hole) = ast::QuoteHole::cast(child) {
                ctxt.visit_spread(
                    hole.syntax().text_range(),
                    common::generation::FrozenCodeKind::Uses,
                    |ctxt, quote| {
                        if let Some(params) =
                            quote.syntax().children().find_map(ast::UsesParamList::cast)
                        {
                            extend(ctxt, params, out);
                        } else {
                            ctxt.report_generation_error("expected a uses list");
                        }
                    },
                );
            }
        }
    }
    let mut data = Vec::new();
    if let Some(list) = list {
        extend(ctxt, list, &mut data);
    }
    if let Some(p) = param {
        data.push(lower(ctxt, p));
    }
    EffectParamListId::new(ctxt.db(), data)
}

impl<'db> AssocRow<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::TraitUsesItem) -> Self {
        validate_assoc_item_attrs(
            ctxt,
            ast.attr_list(),
            "uses",
            ast.name().map(|name| name.text().to_string()),
        );
        AssocRow {
            name: lower_declared_name(ctxt, ast.name(), ast.name_hole()),
            effects: ast
                .eq()
                .map(|_| lower_uses_params(ctxt, ast.param_list(), ast.param())),
        }
    }
}

impl<'db> Enum<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::Enum) -> Self {
        let name = lower_declared_name(ctxt, ast.name(), ast.name_hole());
        let id = ctxt.joined_id(TrackedItemVariant::Enum(name));
        ctxt.enter_item_scope(id, false);

        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        let vis = super::lower_visibility(&ast);
        let pushed_shadows = !ctxt.quote_frames.is_empty();
        if pushed_shadows {
            let shadows = ctxt.generic_param_shadows(ast.generic_params());
            ctxt.push_quote_capture_shadows(shadows);
        }
        let generic_params = GenericParamListId::lower_ast_opt(ctxt, ast.generic_params());
        let where_clause = WhereClauseId::lower_ast_opt(ctxt, ast.where_clause());
        let variants = VariantDefListId::lower_ast_opt(ctxt, ast.variants());
        let origin = ctxt.origin_for(&ast);

        let enum_ = Self::new(
            ctxt.db(),
            id,
            name,
            attributes,
            vis,
            generic_params,
            where_clause,
            variants,
            ctxt.top_mod(),
            origin,
        );
        if pushed_shadows {
            ctxt.pop_quote_capture_shadows();
        }
        ctxt.leave_item_scope(enum_)
    }
}

impl<'db> TypeAlias<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::TypeAlias) -> Self {
        let name = lower_declared_name(ctxt, ast.alias(), ast.name_hole());
        let id = ctxt.joined_id(TrackedItemVariant::TypeAlias(name));
        ctxt.enter_item_scope(id, false);

        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        let vis = super::lower_visibility(&ast);
        let pushed_shadows = !ctxt.quote_frames.is_empty();
        if pushed_shadows {
            let shadows = ctxt.generic_param_shadows(ast.generic_params());
            ctxt.push_quote_capture_shadows(shadows);
        }
        let generic_params = GenericParamListId::lower_ast_opt(ctxt, ast.generic_params());
        let target = ast.ty().map(|ty| TypeId::lower_ast_source(ctxt, ty)).into();
        let origin = ctxt.origin_for(&ast);

        let alias = Self::new(
            ctxt.db(),
            id,
            name,
            attributes,
            vis,
            generic_params,
            target,
            ctxt.top_mod(),
            origin,
        );
        if pushed_shadows {
            ctxt.pop_quote_capture_shadows();
        }
        ctxt.leave_item_scope(alias)
    }
}

impl<'db> Impl<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::Impl) -> Self {
        let idx = ctxt.next_impl_idx();
        let id = ctxt.joined_id(TrackedItemVariant::Impl(idx));
        ctxt.enter_item_scope(id, false);

        let pushed_shadows = !ctxt.quote_frames.is_empty();
        if pushed_shadows {
            let shadows = ctxt.generic_param_shadows(ast.generic_params());
            ctxt.push_quote_capture_shadows(shadows);
        }
        // Lower generic params first so they are in scope for type and where-clause lowering.
        let generic_params = GenericParamListId::lower_ast_opt(ctxt, ast.generic_params());
        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        let where_clause = WhereClauseId::lower_ast_opt(ctxt, ast.where_clause());
        let ty = TypeId::lower_ast_partial(ctxt, ast.ty());
        let origin = ctxt.origin_for(&ast);

        let mut consts = vec![];
        if let Some(item_list) = ast.item_list() {
            ctxt.visit_associated_items(item_list.syntax(), |ctxt, child| {
                let Some(impl_item) = ast::ImplItem::cast(child.clone()) else {
                    if ctxt.generated_origin.is_none() {
                        return;
                    }
                    if let Some(c) = ast::Const::cast(child.clone()) {
                        consts.extend(AssocConstDef::lower_quoted(ctxt, c));
                    } else {
                        ctxt.report_generation_error(
                            "item is not valid in this associated item list",
                        );
                    }
                    return;
                };
                match impl_item.kind() {
                    ast::ImplItemKind::Func(func) => {
                        validate_func_attrs(
                            ctxt,
                            func.attr_list(),
                            FuncKind::Associated,
                            func.sig().name().map(|name| name.text().to_string()),
                        );
                        if ctxt.generated_origin.is_some() && func.body().is_none() {
                            ctxt.report_generation_error(
                                "generated implementation requires a body",
                            );
                            return;
                        }
                        Func::lower_ast(ctxt, func);
                    }
                    ast::ImplItemKind::Const(c) => {
                        validate_assoc_item_attrs(
                            ctxt,
                            c.attr_list(),
                            "const",
                            c.name().map(|name| name.text().to_string()),
                        );
                        consts.push(AssocConstDef::lower_ast(ctxt, c));
                    }
                }
            });
        }

        let impl_ = Self::new(
            ctxt.db(),
            id,
            ty,
            attributes,
            generic_params,
            where_clause,
            consts,
            ctxt.top_mod(),
            origin,
        );
        if pushed_shadows {
            ctxt.pop_quote_capture_shadows();
        }
        ctxt.leave_item_scope(impl_)
    }
}

impl<'db> Trait<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::Trait) -> Self {
        let name = lower_declared_name(ctxt, ast.name(), ast.name_hole());
        let id = ctxt.joined_id(TrackedItemVariant::Trait(name));
        ctxt.enter_item_scope(id, false);

        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        let vis = super::lower_visibility(&ast);
        let pushed_shadows = !ctxt.quote_frames.is_empty();
        if pushed_shadows {
            let shadows = ctxt.generic_param_shadows(ast.generic_params());
            ctxt.push_quote_capture_shadows(shadows);
        }
        let generic_params = GenericParamListId::lower_ast_opt(ctxt, ast.generic_params());
        let where_clause = WhereClauseId::lower_ast_opt(ctxt, ast.where_clause());
        let super_traits = if let Some(super_traits) = ast.super_trait_list() {
            super_traits
                .into_iter()
                .map(|trait_ref| TraitRefId::lower_ast(ctxt, trait_ref))
                .collect()
        } else {
            vec![]
        };
        let origin = ctxt.origin_for(&ast);

        let mut types = vec![];
        let mut consts = vec![];
        let mut rows = vec![];

        if let Some(item_list) = ast.item_list() {
            ctxt.visit_associated_items(item_list.syntax(), |ctxt, child| {
                let Some(impl_item) = ast::TraitItem::cast(child.clone()) else {
                    if ctxt.generated_origin.is_none() {
                        return;
                    }
                    if let Some(c) = ast::Const::cast(child.clone()) {
                        if c.pub_kw().is_some() {
                            ctxt.report_generation_error(
                                "visibility modifiers are not allowed on trait associated consts",
                            );
                            return;
                        }
                        validate_assoc_item_attrs(
                            ctxt,
                            c.attr_list(),
                            "const",
                            c.name().map(|n| n.text().to_string()),
                        );
                        let Some(constant) = AssocConstDef::lower_quoted(ctxt, c) else {
                            return;
                        };
                        consts.push(AssocConstDecl {
                            attributes: constant.attributes,
                            name: constant.name,
                            ty: constant.ty,
                            default: constant.value.to_opt().map(Partial::Present),
                        });
                    } else if let Some(t) = ast::TypeAlias::cast(child) {
                        if t.pub_kw().is_some() {
                            ctxt.report_generation_error(
                                "visibility modifiers are not allowed on trait associated types",
                            );
                            return;
                        }
                        validate_assoc_item_attrs(
                            ctxt,
                            t.attr_list(),
                            "type",
                            t.alias().map(|n| n.text().to_string()),
                        );
                        let Some(alias) = AssocTyDef::lower_quoted(ctxt, t) else {
                            return;
                        };
                        types.push(AssocTyDecl {
                            shape_declaration: false,
                            attributes: alias.attributes,
                            name: alias.name,
                            bounds: Vec::new(),
                            default: alias.type_ref.to_opt(),
                        });
                    } else {
                        ctxt.report_generation_error(
                            "item is not valid in this associated item list",
                        );
                    }
                    return;
                };
                match impl_item.kind() {
                    ast::TraitItemKind::Func(func) => {
                        if func.pub_kw().is_some() {
                            ctxt.report_generation_error(
                                "visibility modifiers are not allowed on trait methods",
                            );
                            return;
                        }
                        validate_func_attrs(
                            ctxt,
                            func.attr_list(),
                            FuncKind::Associated,
                            func.sig().name().map(|name| name.text().to_string()),
                        );
                        Func::lower_ast(ctxt, func);
                    }
                    ast::TraitItemKind::Type(t) => {
                        validate_assoc_item_attrs(
                            ctxt,
                            t.attr_list(),
                            "type",
                            t.name().map(|name| name.text().to_string()),
                        );
                        types.push(AssocTyDecl::lower_ast(ctxt, t));
                    }
                    ast::TraitItemKind::Const(c) => {
                        validate_assoc_item_attrs(
                            ctxt,
                            c.attr_list(),
                            "const",
                            c.name().map(|name| name.text().to_string()),
                        );
                        consts.push(AssocConstDecl::lower_ast(ctxt, c));
                    }
                    ast::TraitItemKind::Uses(row) => rows.push(AssocRow::lower_ast(ctxt, row)),
                    ast::TraitItemKind::Shape(shape) => {
                        validate_assoc_item_attrs(
                            ctxt,
                            shape.attr_list(),
                            "shape",
                            shape.name().map(|name| name.text().to_string()),
                        );
                        types.push(AssocTyDecl::lower_shape_ast(ctxt, shape));
                    }
                };
            });
        }

        let trait_ = Self::new(
            ctxt.db(),
            id,
            name,
            attributes,
            TraitModifiers {
                vis,
                is_unsafe: ast.unsafe_kw().is_some(),
            },
            generic_params,
            super_traits,
            where_clause,
            types,
            consts,
            rows,
            ctxt.top_mod(),
            origin,
        );

        if pushed_shadows {
            ctxt.pop_quote_capture_shadows();
        }
        ctxt.leave_item_scope(trait_)
    }
}

impl<'db> AssocTyDecl<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::TraitTypeItem) -> Self {
        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        let name = lower_declared_name(ctxt, ast.name(), ast.name_hole());
        let bounds = ast
            .bounds()
            .map(|bounds| {
                bounds
                    .into_iter()
                    .map(|bound| TypeBound::lower_ast(ctxt, bound))
                    .collect()
            })
            .unwrap_or_default();

        let default = TypeId::lower_ast_partial(ctxt, ast.ty()).to_opt();

        AssocTyDecl {
            shape_declaration: false,
            attributes,
            name,
            bounds,
            default,
        }
    }

    /// An associated shape, `shape Step`: an associated type of the
    /// `shape` kind.
    pub(super) fn lower_shape_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::TraitShapeItem) -> Self {
        AssocTyDecl {
            shape_declaration: true,
            attributes: AttrListId::lower_ast_opt(ctxt, ast.attr_list()),
            name: lower_declared_name(ctxt, ast.name(), ast.name_hole()),
            bounds: vec![TypeBound::Kind(Partial::Present(KindBound::Shape))],
            default: TypeId::lower_ast_partial(ctxt, ast.ty()).to_opt(),
        }
    }
}

impl<'db> ImplTrait<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::ImplTrait) -> Self {
        let idx = ctxt.next_impl_trait_idx();
        let id = ctxt.joined_id(TrackedItemVariant::ImplTrait(idx));
        ctxt.enter_item_scope(id, false);

        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        let pushed_shadows = !ctxt.quote_frames.is_empty();
        if pushed_shadows {
            let shadows = ctxt.generic_param_shadows(ast.generic_params());
            ctxt.push_quote_capture_shadows(shadows);
        }
        // Lower generic params first so they are in scope for trait-ref/type and where-clause lowering.
        let generic_params = GenericParamListId::lower_ast_opt(ctxt, ast.generic_params());
        let mut where_clause = WhereClauseId::lower_ast_opt(ctxt, ast.where_clause());
        let mut trait_ref = TraitRefId::lower_ast_partial(ctxt, ast.trait_ref());
        let ty = TypeId::lower_ast_partial(ctxt, ast.ty());
        let derive_provider = if ast.item_list().is_none() {
            ast.derive_provider()
                .and_then(|wp| wp.provider())
                .map(|provider_ty| TypeId::lower_ast(ctxt, provider_ty))
        } else {
            None
        };
        let origin = ctxt.origin_for(&ast);

        // The `-> R` of a callable trait's sugar,
        // `impl FnMut(u256) -> u256 for F`, is the implementation's
        // `type Out = R`, not a binding of the trait.
        let callable_shape = ast.trait_ref().and_then(|trait_ref| trait_ref.fn_shape());
        let mut out_types = vec![];
        if callable_shape.is_some()
            && let Partial::Present(lowered) = trait_ref
            && let Partial::Present(path) = lowered.path(ctxt.db())
            && let Partial::Present(ident) = path.ident(ctxt.db())
        {
            let db = ctxt.db();
            let (outs, args): (Vec<_>, Vec<_>) = path
                .generic_args(db)
                .data(db)
                .iter()
                .cloned()
                .partition(|arg| matches!(arg, GenericArg::AssocType(_)));
            out_types.extend(outs.into_iter().filter_map(|out| match out {
                GenericArg::AssocType(binding) => Some(AssocTyDef {
                    attributes: AttrListId::new(db, Vec::new()),
                    name: binding.name,
                    type_ref: binding.ty,
                    is_shape: false,
                }),
                _ => None,
            }));
            let args = GenericArgListId::new(db, args, true);
            let path = match path.parent(db) {
                Some(parent) => parent.push_ident_args(db, ident, args),
                None => PathId::from_ident(db, ident),
            };
            trait_ref = Partial::Present(TraitRefId::new(db, Partial::Present(path)));
        }

        let mut types = vec![];
        let mut consts = vec![];
        let mut rows = vec![];
        if let Some(item_list) = ast.item_list() {
            ctxt.visit_associated_items(item_list.syntax(), |ctxt, child| {
                let Some(impl_item) = ast::TraitItem::cast(child.clone()) else {
                    if ctxt.generated_origin.is_none() {
                        return;
                    }
                    if let Some(c) = ast::Const::cast(child.clone()) {
                        consts.extend(AssocConstDef::lower_quoted(ctxt, c));
                    } else if let Some(t) = ast::TypeAlias::cast(child) {
                        let Some(alias) = AssocTyDef::lower_quoted(ctxt, t) else {
                            return;
                        };
                        types.push(alias);
                    } else {
                        ctxt.report_generation_error(
                            "item is not valid in this associated item list",
                        );
                    }
                    return;
                };
                match impl_item.kind() {
                    ast::TraitItemKind::Func(func) => {
                        validate_func_attrs(
                            ctxt,
                            func.attr_list(),
                            FuncKind::Associated,
                            func.sig().name().map(|name| name.text().to_string()),
                        );
                        if ctxt.generated_origin.is_some() && func.body().is_none() {
                            ctxt.report_generation_error(
                                "generated implementation requires a body",
                            );
                            return;
                        }
                        Func::lower_ast(ctxt, func);
                    }
                    ast::TraitItemKind::Type(t) => {
                        validate_assoc_item_attrs(
                            ctxt,
                            t.attr_list(),
                            "type",
                            t.name().map(|name| name.text().to_string()),
                        );
                        types.push(AssocTyDef::lower_ast(ctxt, t));
                    }
                    ast::TraitItemKind::Const(c) => {
                        validate_assoc_item_attrs(
                            ctxt,
                            c.attr_list(),
                            "const",
                            c.name().map(|name| name.text().to_string()),
                        );
                        consts.push(AssocConstDef::lower_ast(ctxt, c));
                    }
                    ast::TraitItemKind::Uses(row) => rows.push(AssocRow::lower_ast(ctxt, row)),
                    ast::TraitItemKind::Shape(shape) => {
                        validate_assoc_item_attrs(
                            ctxt,
                            shape.attr_list(),
                            "shape",
                            shape.name().map(|name| name.text().to_string()),
                        );
                        types.push(AssocTyDef::lower_shape_ast(ctxt, shape));
                    }
                };
            });
        }

        let mut is_pending_generated = derive_provider.is_some() && ast.item_list().is_none();
        if is_pending_generated {
            if ctxt.generated_origin.is_some() {
                ctxt.report_generation_error(
                    "nested derive request `impl ... with (...)` inside generated output is not supported",
                );
            } else if ctxt.top_mod().file(ctxt.db()).url(ctxt.db()).is_some() {
                let slot = ctxt.next_derive_request_slot();
                let db = ctxt.db();
                let analysis_db = db.as_analysis_db();
                let stage = ctxt.top_mod().stage(db);
                let ingot = ctxt.top_mod().ingot(db);
                let install_iface = match stage {
                    common::ingot::Stage::InterfaceInput => false,
                    common::ingot::Stage::ClosedInterface => {
                        crate::core::generation::ingot_interface_ok(analysis_db, ingot)
                    }
                    common::ingot::Stage::Prepared => {
                        crate::core::generation::ingot_generation_gate(analysis_db, ingot)
                    }
                };
                if install_iface
                    && let crate::core::generation::RequestEvalOutcome::Ok(plan) =
                        crate::core::generation::eval_derive_interface(analysis_db, ingot, slot)
                {
                    let header_range = ast.syntax().text_range();
                    let derive_key = ctxt.top_mod().file(db).url(db).map(|url| {
                        common::generation::RequestKey::new(
                            url,
                            header_range,
                            common::generation::RequestKind::Derive,
                        )
                    });
                    let prev_origin = ctxt.generated_origin;
                    let prev_request =
                        std::mem::replace(&mut ctxt.active_generation_request, derive_key);
                    let prev_header_range = ctxt.active_derive_header_range;
                    ctxt.generated_origin = Some(parser::ast::SyntaxNodePtr::new(ast.syntax()));
                    ctxt.active_derive_header_range = Some(header_range);

                    // Wire `Derive::requires` predicates directly into `where_clause`.
                    if let Some(req) = &plan.requires
                        && !req.is_empty()
                    {
                        let mut preds = where_clause.predicates(db).to_vec();
                        let mut index = preds
                            .iter()
                            .filter(|p| matches!(p, crate::hir_def::WhereClausePredicate::Const(_)))
                            .count() as u32;
                        ctxt.visit_templates(req, &mut |ctxt, quote| {
                            WhereClauseId::extend_quote(ctxt, quote, &mut preds, &mut index)
                        });
                        where_clause = WhereClauseId::new(db, preds);
                    }

                    let install_full = stage == common::ingot::Stage::Prepared;
                    let mut seen_funcs = rustc_hash::FxHashMap::default();
                    if let Some(iface) = &plan.interface_items
                        && !iface.is_empty()
                    {
                        ctxt.lower_frozen_impl_trait_items(
                            iface,
                            &mut types,
                            &mut consts,
                            &mut rows,
                            &mut seen_funcs,
                            if install_full {
                                super::generated::DerivePhase::PreparedInterface
                            } else {
                                super::generated::DerivePhase::ClosedInterface
                            },
                        );
                    }
                    if !install_full {
                        is_pending_generated = false;
                    } else if let crate::core::generation::RequestEvalOutcome::Ok(derived) =
                        crate::core::generation::eval_derive_body(analysis_db, ingot, slot)
                    {
                        is_pending_generated = false;
                        if !derived.code.is_empty() {
                            ctxt.lower_frozen_impl_trait_items(
                                &derived.code,
                                &mut types,
                                &mut consts,
                                &mut rows,
                                &mut seen_funcs,
                                super::generated::DerivePhase::Implementation,
                            );
                        }
                    }

                    for (name, pending) in seen_funcs {
                        if pending.is_some() {
                            ctxt.report_generation_error(format!(
                                "missing derived definition for {}",
                                name.data(db)
                            ));
                        }
                    }
                    ctxt.active_derive_header_range = prev_header_range;
                    ctxt.generated_origin = prev_origin;
                    ctxt.active_generation_request = prev_request;
                }
            }
        }

        let callable_output_conflicts = callable_shape
            .is_some_and(|shape| shape.ret_ty().is_some())
            && out_types.iter().any(|output| {
                types
                    .iter()
                    .any(|defined| !defined.is_shape && defined.name == output.name)
            });
        out_types.retain(|out_type: &AssocTyDef| {
            !types.iter().any(|defined| defined.name == out_type.name)
        });
        types.extend(out_types);
        let impl_trait = Self::new(
            ctxt.db(),
            id,
            trait_ref,
            ty,
            attributes,
            generic_params,
            where_clause,
            types,
            consts,
            rows,
            crate::hir_def::ImplTraitFlags {
                callable_output_conflicts,
                is_unsafe: ast.unsafe_kw().is_some(),
                derive_provider,
                is_pending_generated,
            },
            ctxt.top_mod(),
            origin,
        );
        if pushed_shadows {
            ctxt.pop_quote_capture_shadows();
        }
        ctxt.leave_item_scope(impl_trait)
    }
}

impl<'db> AssocTyDef<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::TraitTypeItem) -> Self {
        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        AssocTyDef {
            attributes,
            name: lower_declared_name(ctxt, ast.name(), ast.name_hole()),
            type_ref: TypeId::lower_ast_partial(ctxt, ast.ty()),
            is_shape: false,
        }
    }

    pub(super) fn lower_shape_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::TraitShapeItem) -> Self {
        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        AssocTyDef {
            attributes,
            name: lower_declared_name(ctxt, ast.name(), ast.name_hole()),
            type_ref: TypeId::lower_ast_partial(ctxt, ast.ty()),
            is_shape: true,
        }
    }
}

impl<'db> AssocConstDecl<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::TraitConstItem) -> Self {
        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        let name = lower_declared_name(ctxt, ast.name(), ast.name_hole());
        let ty = TypeId::lower_ast_partial(ctxt, ast.ty());
        let default = ast
            .value()
            .map(|expr| crate::hir_def::Partial::Present(Body::lower_ast(ctxt, expr)));
        AssocConstDecl {
            attributes,
            name,
            ty,
            default,
        }
    }
}

impl<'db> AssocConstDef<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::TraitConstItem) -> Self {
        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        let value = ast.value().map(|expr| Body::lower_ast(ctxt, expr)).into();

        AssocConstDef {
            attributes,
            name: lower_declared_name(ctxt, ast.name(), ast.name_hole()),
            ty: TypeId::lower_ast_partial(ctxt, ast.ty()),
            value,
            vis: super::lower_visibility(&ast),
        }
    }
}

impl<'db> Const<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::Const) -> Self {
        let name = lower_declared_name(ctxt, ast.name(), ast.name_hole());
        let id = ctxt.joined_id(TrackedItemVariant::Const(name));
        ctxt.enter_item_scope(id, false);

        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        let ty = TypeId::lower_ast_partial(ctxt, ast.ty());
        let effects = lower_uses_clause_opt(ctxt, ast.uses_clause());
        let body = ast.value().map(|ast| Body::lower_ast(ctxt, ast)).into();
        let vis = super::lower_visibility(&ast);
        let origin = ctxt.origin_for(&ast);

        let const_ = Self::new(
            ctxt.db(),
            id,
            name,
            attributes,
            ty,
            effects,
            body,
            vis,
            ctxt.top_mod(),
            origin,
        );
        ctxt.leave_item_scope(const_)
    }
}

impl<'db> StaticAssert<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::StaticAssert) -> Self {
        let idx = ctxt.next_static_assert_idx();
        let id = ctxt.joined_id(TrackedItemVariant::StaticAssert(idx));
        ctxt.enter_item_scope(id, false);

        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        let condition_ast = ast.condition();
        let condition = Body::lower_ast_with_variant(
            ctxt,
            condition_ast.clone(),
            None,
            TrackedItemVariant::StaticAssertCondition,
            BodyKind::Anonymous,
        );
        let comparison =
            condition_ast.and_then(|expr| StaticAssertComparison::lower_ast(ctxt, expr));
        let origin = ctxt.origin_for(&ast);

        let assert_ = Self::new(
            ctxt.db(),
            id,
            attributes,
            condition,
            comparison,
            ctxt.top_mod(),
            origin,
        );
        ctxt.leave_item_scope(assert_)
    }
}

impl<'db> StaticAssertComparison<'db> {
    fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, expr: ast::Expr) -> Option<Self> {
        let expr = peel_parens(expr);
        let ast::ExprKind::Bin(bin) = expr.kind() else {
            return None;
        };
        let ast::BinOp::Comp(op) = bin.op()? else {
            return None;
        };

        Some(Self {
            op: CompBinOp::lower_ast(op),
            lhs: Body::lower_ast_with_variant(
                ctxt,
                bin.lhs(),
                None,
                TrackedItemVariant::StaticAssertComparisonLhs,
                BodyKind::Anonymous,
            ),
            rhs: Body::lower_ast_with_variant(
                ctxt,
                bin.rhs(),
                None,
                TrackedItemVariant::StaticAssertComparisonRhs,
                BodyKind::Anonymous,
            ),
        })
    }
}

fn peel_parens(mut expr: ast::Expr) -> ast::Expr {
    loop {
        match expr.kind() {
            ast::ExprKind::Paren(paren) => match paren.expr() {
                Some(inner) => expr = inner,
                None => return expr,
            },
            _ => return expr,
        }
    }
}

impl<'db> FieldDefListId<'db> {
    fn lower_ast_with_context(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: ast::RecordFieldDefList,
        field_kind: &'static str,
    ) -> Self {
        let is_tuple = ast.is_tuple();
        let mut fields = Vec::new();
        for child in ast.syntax().children() {
            if let Some(hole) = ast::QuoteHole::cast(child.clone()) {
                if let Some(common::generation::FrozenHoleValue::Code(code)) =
                    ctxt.lookup_quote_hole(hole.syntax().text_range())
                {
                    ctxt.lower_frozen_fields_into(&code, field_kind, &mut fields);
                }
            } else if let Some(field_ast) = ast::RecordFieldDef::cast(child) {
                fields.push(FieldDef::lower_ast_with_context(
                    ctxt, field_ast, field_kind,
                ));
            }
        }
        if is_tuple {
            // Tuple fields are named by their position, which is what `s.0`
            // resolves against. Renumber after splicing so spread fields get
            // consistent sequential indices too.
            for (idx, field) in fields.iter_mut().enumerate() {
                field.name = Partial::Present(IdentId::new(ctxt.db(), idx.to_string()));
            }
        }
        Self::new(ctxt.db(), fields)
    }

    pub(super) fn lower_ast_opt_with_context(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: Option<ast::RecordFieldDefList>,
        field_kind: &'static str,
    ) -> Self {
        ast.map_or(Self::new(ctxt.db(), Vec::new()), |ast| {
            Self::lower_ast_with_context(ctxt, ast, field_kind)
        })
    }
}

impl<'db> FieldDef<'db> {
    pub(super) fn lower_ast_with_context(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: ast::RecordFieldDef,
        field_kind: &'static str,
    ) -> Self {
        validate_member_attrs(ctxt, ast.attr_list(), "field", None);
        report_unsupported_attr(
            ctxt,
            ast.attr_list(),
            "slot",
            target(field_kind, None),
            super::contract::SLOT_TARGETS,
        );
        report_unsupported_field_mut(ctxt, &ast, field_kind);
        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        let name = lower_declared_name(ctxt, ast.name(), ast.name_hole());
        let type_ref = TypeId::lower_ast_partial(ctxt, ast.ty());
        let vis = super::lower_field_visibility(&ast);

        Self {
            is_unsafe: ast.unsafe_kw().is_some(),
            ..Self::new(attributes, name, type_ref, vis, false, false)
        }
    }
}

impl<'db> VariantDefListId<'db> {
    fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::VariantDefList) -> Self {
        let mut variants = Vec::new();
        for child in ast.syntax().children() {
            if let Some(hole) = ast::QuoteHole::cast(child.clone()) {
                if let Some(common::generation::FrozenHoleValue::Code(code)) =
                    ctxt.lookup_quote_hole(hole.syntax().text_range())
                {
                    ctxt.lower_frozen_variants_into(&code, &mut variants);
                }
            } else if let Some(variant) = ast::VariantDef::cast(child) {
                variants.push(VariantDef::lower_ast(ctxt, variant));
            }
        }
        Self::new(ctxt.db(), variants)
    }

    fn lower_ast_opt(ctxt: &mut FileLowerCtxt<'db>, ast: Option<ast::VariantDefList>) -> Self {
        ast.map_or(Self::new(ctxt.db(), Vec::new()), |ast| {
            Self::lower_ast(ctxt, ast)
        })
    }
}

impl<'db> VariantDef<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::VariantDef) -> Self {
        validate_member_attrs(ctxt, ast.attr_list(), "variant", None);
        let attributes = AttrListId::lower_ast_opt(ctxt, ast.attr_list());
        let name = lower_declared_name(ctxt, ast.name(), ast.name_hole());
        let kind = match ast.kind() {
            ast::VariantKind::Unit => VariantKind::Unit,
            ast::VariantKind::Tuple(t) => VariantKind::Tuple(TupleTypeId::lower_ast(ctxt, t)),
            ast::VariantKind::Record(r) => VariantKind::Record(
                FieldDefListId::lower_ast_with_context(ctxt, r, "enum variant field"),
            ),
        };

        Self {
            attributes,
            name,
            kind,
        }
    }
}
