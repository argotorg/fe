use std::{fmt, sync::LazyLock};

use common::compilation::{Arch, Os, Platform, Target};
use parser::{
    TextRange,
    ast::{self, prelude::*},
};

use super::FileLowerCtxt;
use crate::{
    HirDb,
    core::hir_def::{IdentId, LitKind, Partial, PathId, StringId, attr::*},
};

static CFG_EXPECTED: LazyLock<String> = LazyLock::new(|| {
    let forms: Vec<_> = CfgPredicate::all().map(|p| p.to_string()).collect();
    let (last, rest) = forms.split_last().expect("cfg predicates exist");
    format!("{}, or {last}", rest.join(", "))
});

/// A condition a `#[cfg(key = "value")]` attribute names.
#[derive(Debug, Clone, Copy)]
enum CfgPredicate {
    Target(Target),
    Os(Os),
    Arch(Arch),
    UnixFamily,
}

impl CfgPredicate {
    fn all() -> impl Iterator<Item = Self> {
        let targets = Target::ALL.map(Self::Target);
        let oses = Os::ALL.map(Self::Os);
        let arches = Arch::ALL.map(Self::Arch);
        targets
            .into_iter()
            .chain(oses)
            .chain(arches)
            .chain([Self::UnixFamily])
    }

    fn parse(key: &str, value: &str) -> Option<Self> {
        Self::all().find(|p| p.key() == key && p.value() == value)
    }

    fn key(self) -> &'static str {
        match self {
            Self::Target(_) => "target",
            Self::Os(_) => "target_os",
            Self::Arch(_) => "target_arch",
            Self::UnixFamily => "target_family",
        }
    }

    fn value(self) -> &'static str {
        match self {
            Self::Target(target) => target.name(),
            Self::Os(os) => os.name(),
            Self::Arch(arch) => arch.name(),
            Self::UnixFamily => "unix",
        }
    }

    /// Whether code compiled for `machine` on `platform` meets the condition.
    fn holds(self, machine: Target, platform: Option<Platform>) -> bool {
        match self {
            Self::Target(target) => target == machine,
            Self::Os(os) => platform.is_some_and(|platform| platform.os == os),
            Self::Arch(arch) => platform.is_some_and(|platform| platform.arch == arch),
            Self::UnixFamily => platform.is_some_and(|platform| platform.os.is_unix()),
        }
    }
}

impl fmt::Display for CfgPredicate {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "`#[cfg({} = \"{}\")]`", self.key(), self.value())
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct AttrMisuseError {
    pub kind: AttrMisuseErrorKind,
    pub file: common::file::File,
    pub primary_range: TextRange,
    pub attr_name: String,
    pub target: &'static str,
    pub item_name: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum AttrMisuseErrorKind {
    UnsupportedTarget { supported_targets: &'static str },
    InvalidForm { expected_form: &'static str },
    Duplicate,
    UnknownInRestrictedContext { expected_attrs: &'static str },
    Unknown { suggestion: Option<&'static str> },
}

/// Every attribute name the compiler acts on somewhere. Whether one is allowed
/// on a given target is checked by that target's own rules.
const KNOWN_ATTRS: &[&str] = &[
    "abi",
    "arithmetic",
    "cfg",
    "cold",
    "contract_init",
    "contract_runtime",
    "error",
    "event",
    "export",
    "indexed",
    "inline",
    "must_use",
    "payable",
    "pointer",
    "raw_place",
    "selector",
    "slot",
    "test",
    "unroll",
    "view",
];

#[derive(Debug, Clone, Copy)]
pub(super) enum AttrForm {
    Bare,
    SingleArg {
        allow_bare: bool,
        allowed_args: &'static [&'static str],
    },
    /// One expression argument: `#[slot(BASE + 1)]`, `#[slot(BASE)]`.
    SingleExpr,
    /// Bare, or any arguments whose keys are all allowed, with or without
    /// values: `#[test(should_revert, panic = 0x11)]`. The values are checked
    /// where the attribute is used.
    Keys {
        allowed_keys: &'static [&'static str],
    },
    /// `#[import(module = "...")]` on `extern` blocks, or with optional
    /// `name = "..."` on `extern` functions.
    Import {
        allow_name: bool,
    },
}

impl AttrForm {
    fn accepts(self, attr: &AstAttrSpec) -> bool {
        match self {
            Self::Bare => attr.is_bare(),
            Self::SingleArg {
                allow_bare,
                allowed_args,
            } => {
                if attr.is_bare() {
                    return allow_bare;
                }
                if attr.value.is_some() || !attr.has_args || attr.args.len() != 1 {
                    return false;
                }
                let arg = &attr.args[0];
                arg.value.is_none()
                    && arg
                        .key
                        .as_ref()
                        .is_some_and(|key| allowed_args.contains(&key.as_str()))
            }
            Self::SingleExpr => {
                attr.value.is_none()
                    && attr.has_args
                    && matches!(
                        attr.args.as_slice(),
                        [AstAttrArgSpec {
                            key: Some(_),
                            value: None,
                            ..
                        }] | [AstAttrArgSpec {
                            key: None,
                            value: Some(ast::AttrArgValueKind::Expr(_)),
                            ..
                        }]
                    )
            }
            Self::Keys { allowed_keys } => {
                attr.value.is_none()
                    && attr.args.iter().all(|arg| {
                        arg.key
                            .as_ref()
                            .is_some_and(|key| allowed_keys.contains(&key.as_str()))
                    })
            }
            // `validate_attr_rules` owns the entire `#[import(...)]` form check
            // (including rejecting `unsafe(..)`) on both `extern` blocks and
            // `extern fn`.
            Self::Import { allow_name } => {
                parse_import_attr_spec(attr, allow_name, false).is_some()
            }
        }
    }
}

pub(super) struct ParsedImportAttr {
    pub module: Option<String>,
    pub name: Option<String>,
}

fn attr_arg_string_value(arg: &AstAttrArgSpec) -> Option<String> {
    match (&arg.resolved, &arg.value) {
        (Some(ResolvedAttrArgValue::String(text)), _) => Some(text.clone()),
        (Some(_), _) => None,
        (None, Some(ast::AttrArgValueKind::Lit(lit))) => match lit.kind() {
            ast::LitKind::String(value) => value.value().ok(),
            _ => None,
        },
        _ => None,
    }
}

fn parse_import_attr_spec(
    spec: &AstAttrSpec,
    allow_name: bool,
    allow_unsafe: bool,
) -> Option<ParsedImportAttr> {
    if (!allow_unsafe && spec.is_unsafe)
        || spec.value.is_some()
        || !spec.has_args
        || spec.args.is_empty()
    {
        return None;
    }
    let mut module = None;
    let mut name = None;
    for arg in &spec.args {
        let key = arg.key.as_deref()?;
        let value = attr_arg_string_value(arg)?;
        if value.is_empty() {
            return None;
        }
        match key {
            "module" => {
                if module.replace(value).is_some() {
                    return None;
                }
            }
            "name" if allow_name => {
                if name.replace(value).is_some() {
                    return None;
                }
            }
            _ => return None,
        }
    }
    (module.is_some() || name.is_some()).then_some(ParsedImportAttr { module, name })
}

pub(super) fn lower_extern_block_import_module<'db>(
    ctxt: &FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
) -> Option<StringId<'db>> {
    let specs = named_attr_specs(Some(ctxt), attrs, "import");
    let [spec] = specs.as_slice() else {
        return None;
    };
    let parsed = parse_import_attr_spec(spec, false, false)?;
    parsed.module.map(|m| StringId::new(ctxt.db(), m))
}

pub(super) fn lower_extern_func_import<'db>(
    ctxt: &FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
) -> Option<crate::hir_def::ExternImport<'db>> {
    let db = ctxt.db();
    let block_module = ctxt.extern_import_module;
    let specs = named_attr_specs(Some(ctxt), attrs, "import");
    if specs.is_empty() {
        return block_module.map(|module| crate::hir_def::ExternImport {
            module: Some(module),
            name: None,
        });
    }
    let [spec] = specs.as_slice() else {
        return None;
    };
    let parsed = parse_import_attr_spec(spec, true, false)?;
    let module = parsed.module.map(|m| StringId::new(db, m)).or(block_module);
    let name = parsed.name.map(|n| StringId::new(db, n));
    (module.is_some() || name.is_some()).then_some(crate::hir_def::ExternImport { module, name })
}

#[derive(Debug, Clone, Copy)]
pub(super) enum AttrSupport {
    Supported,
    Unsupported { supported_targets: &'static str },
}

#[derive(Debug, Clone, Copy)]
pub(super) struct AttrRule {
    pub name: &'static str,
    pub form: AttrForm,
    pub expected_form: &'static str,
    pub singleton: bool,
    /// Whether it must be written `#[unsafe(name)]`.
    pub requires_unsafe: bool,
    pub support: AttrSupport,
}

#[derive(Debug, Clone)]
pub(super) struct AttrTarget {
    pub kind: &'static str,
    pub name: Option<String>,
}

impl AttrRule {
    pub(super) const fn supported(
        name: &'static str,
        form: AttrForm,
        expected_form: &'static str,
    ) -> Self {
        Self {
            name,
            form,
            expected_form,
            singleton: true,
            requires_unsafe: false,
            support: AttrSupport::Supported,
        }
    }

    /// An attribute whose correctness the compiler can't check, which must be
    /// written `#[unsafe(name)]`.
    pub(super) const fn supported_unsafe(
        name: &'static str,
        form: AttrForm,
        expected_form: &'static str,
    ) -> Self {
        Self {
            requires_unsafe: true,
            ..Self::supported(name, form, expected_form)
        }
    }

    pub(super) const fn unsupported(name: &'static str, supported_targets: &'static str) -> Self {
        Self {
            name,
            form: AttrForm::Bare,
            expected_form: "",
            singleton: true,
            requires_unsafe: false,
            support: AttrSupport::Unsupported { supported_targets },
        }
    }
}

impl AttrTarget {
    pub(super) fn new(kind: &'static str, name: Option<String>) -> Self {
        Self { kind, name }
    }
}

#[derive(Debug, Clone)]
pub(super) enum ResolvedAttrArgValue {
    Ident(String),
    String(String),
    Bool(bool),
    Int(num_bigint::BigUint),
    Byte(u8),
}

impl ResolvedAttrArgValue {
    fn into_hir<'db>(self, db: &'db dyn HirDb) -> AttrArgValue<'db> {
        match self {
            Self::Ident(name) => AttrArgValue::Ident(IdentId::new(db, name)),
            Self::String(text) => AttrArgValue::Lit(LitKind::String(StringId::new(db, text))),
            Self::Bool(b) => AttrArgValue::Lit(LitKind::Bool(b)),
            Self::Int(int) => {
                AttrArgValue::Lit(LitKind::Int(crate::core::hir_def::IntegerId::new(db, int)))
            }
            Self::Byte(b) => AttrArgValue::Lit(LitKind::Byte(b)),
        }
    }
}

#[derive(Debug, Clone)]
pub(super) struct AstAttrArgSpec {
    pub key: Option<String>,
    pub value: Option<ast::AttrArgValueKind>,
    pub resolved: Option<ResolvedAttrArgValue>,
}

#[derive(Debug, Clone)]
pub(super) struct AstAttrSpec {
    pub range: TextRange,
    pub value: Option<ast::AttrArgValueKind>,
    pub has_args: bool,
    pub args: Vec<AstAttrArgSpec>,
    pub is_unsafe: bool,
}

fn attr_arg_hole_value(
    ctxt: &FileLowerCtxt<'_>,
    value: &Option<ast::AttrArgValueKind>,
) -> Option<common::generation::FrozenHoleValue> {
    let Some(ast::AttrArgValueKind::Expr(expr)) = value else {
        return None;
    };
    let ast::ExprKind::QuoteHole(hole) = expr.kind() else {
        return None;
    };
    ctxt.lookup_quote_hole(hole.syntax().text_range())
}

fn resolve_frozen_hole_attr_value(
    db: &dyn HirDb,
    hole: common::generation::FrozenHoleValue,
) -> Option<ResolvedAttrArgValue> {
    use common::generation::{FrozenHoleValue, FrozenScalar};
    match hole {
        FrozenHoleValue::Ident(ident) => Some(ResolvedAttrArgValue::Ident(ident.spelling)),
        FrozenHoleValue::Scalar(FrozenScalar::Bool(b)) => Some(ResolvedAttrArgValue::Bool(b)),
        FrozenHoleValue::Scalar(FrozenScalar::Text(text)) => {
            Some(ResolvedAttrArgValue::String(text))
        }
        FrozenHoleValue::Scalar(FrozenScalar::Int {
            negative: false,
            bytes,
            ..
        }) => Some(ResolvedAttrArgValue::Int(
            num_bigint::BigUint::from_bytes_be(&bytes),
        )),
        FrozenHoleValue::Code(code) => resolve_frozen_code_attr_value(db, &code),
        _ => None,
    }
}

fn resolve_frozen_code_attr_value(
    db: &dyn HirDb,
    code: &common::generation::FrozenCode,
) -> Option<ResolvedAttrArgValue> {
    use common::generation::{FrozenCode, FrozenCodeKind};
    match code {
        FrozenCode::StringLiteral(text) => Some(ResolvedAttrArgValue::String(text.clone())),
        FrozenCode::BindScoped { body, .. } => resolve_frozen_code_attr_value(db, body),
        FrozenCode::Concat {
            kind: FrozenCodeKind::Expr,
            parts,
        } if parts.len() == 1 => resolve_frozen_code_attr_value(db, &parts[0]),
        FrozenCode::Template {
            quote_file,
            quote_range,
            holes,
            ..
        } => {
            let file = db.workspace().get(db, quote_file)?;
            let info = super::generated::quote_template_info(db, file, *quote_range).as_ref()?;
            let quote_expr =
                ast::QuoteExpr::cast(parser::SyntaxNode::new_root(info.green.clone()))?;
            let hole_nodes = crate::core::meta::quote_holes(&quote_expr);
            if hole_nodes.len() != holes.len() {
                return None;
            }
            let block = quote_expr.block()?;
            if block.items().next().is_some() {
                return None;
            }
            let mut stmts = block.stmts();
            let first = stmts.next()?;
            if stmts.next().is_some() {
                return None;
            }
            let ast::StmtKind::Expr(expr_stmt) = first.kind() else {
                return None;
            };
            let expr = expr_stmt.expr()?;
            match expr.kind() {
                ast::ExprKind::QuoteHole(inner_hole) => {
                    let range = inner_hole.syntax().text_range();
                    let idx = hole_nodes.iter().position(|n| n.hole_range == range)?;
                    resolve_frozen_hole_attr_value(db, holes[idx].clone())
                }
                ast::ExprKind::Lit(lit) => {
                    let lit = LitKind::lower_ast_db(db, lit.lit()?)?;
                    Some(match lit {
                        LitKind::String(s) => ResolvedAttrArgValue::String(s.data(db).to_string()),
                        LitKind::Bool(b) => ResolvedAttrArgValue::Bool(b),
                        LitKind::Int(i) => ResolvedAttrArgValue::Int(i.data(db).clone()),
                        LitKind::Byte(b) => ResolvedAttrArgValue::Byte(b),
                    })
                }
                ast::ExprKind::Path(path) => single_segment_ident(path.path()?)
                    .map(|ident| ResolvedAttrArgValue::Ident(ident.text().to_string())),
                _ => None,
            }
        }
        _ => None,
    }
}

fn single_segment_ident(path: ast::Path) -> Option<parser::SyntaxToken> {
    let mut segments = path.segments();
    let segment = segments.next()?;
    if segments.next().is_some() || segment.generic_args().is_some() {
        return None;
    }
    match segment.kind() {
        Some(ast::PathSegmentKind::Ident(ident)) => Some(ident),
        _ => None,
    }
}

fn resolve_attr_arg_hole(
    ctxt: &FileLowerCtxt<'_>,
    value: &Option<ast::AttrArgValueKind>,
) -> Option<ResolvedAttrArgValue> {
    let hole = attr_arg_hole_value(ctxt, value)?;
    resolve_frozen_hole_attr_value(ctxt.db(), hole)
}

impl AstAttrSpec {
    pub(super) fn is_bare(&self) -> bool {
        self.value.is_none() && !self.has_args
    }

    fn lower_ast(ctxt: Option<&FileLowerCtxt<'_>>, ast: ast::NormalAttr) -> Self {
        let args = ast.args();
        Self {
            range: ast.syntax().text_range(),
            is_unsafe: ast.is_unsafe(),
            value: ast.value(),
            has_args: args.is_some(),
            args: args
                .map(|args| {
                    args.into_iter()
                        .map(|arg| {
                            let key = arg.key();
                            let value = arg.value();
                            let resolved =
                                ctxt.and_then(|ctxt| resolve_attr_arg_hole(ctxt, &value));
                            if key.is_none()
                                && let Some(ResolvedAttrArgValue::Ident(spelling)) = resolved
                            {
                                return AstAttrArgSpec {
                                    key: Some(spelling),
                                    value: None,
                                    resolved: None,
                                };
                            }
                            AstAttrArgSpec {
                                key: key.map(|key| key.text().to_string()),
                                value,
                                resolved,
                            }
                        })
                        .collect()
                })
                .unwrap_or_default(),
        }
    }
}

pub(super) fn has_named_attr(attrs: Option<ast::AttrList>, name: &str) -> bool {
    attrs.is_some_and(|attrs| attrs.normal_attrs_named(name).next().is_some())
}

pub(super) fn named_attr_specs(
    ctxt: Option<&FileLowerCtxt<'_>>,
    attrs: Option<ast::AttrList>,
    name: &str,
) -> Vec<AstAttrSpec> {
    attrs
        .into_iter()
        .flatten()
        .filter_map(|attr| match attr.kind() {
            ast::AttrKind::Normal(normal_attr) if normal_attr.is_named(name) => {
                Some(AstAttrSpec::lower_ast(ctxt, normal_attr))
            }
            ast::AttrKind::Normal(_) | ast::AttrKind::DocComment(_) => None,
        })
        .collect()
}

pub(super) fn validate_attr_rules<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    target: AttrTarget,
    rules: &[AttrRule],
) {
    for rule in rules {
        let specs = named_attr_specs(Some(ctxt), attrs.clone(), rule.name);
        if specs.is_empty() {
            continue;
        }

        match rule.support {
            AttrSupport::Unsupported { supported_targets } => {
                for spec in specs {
                    report_attr_misuse(
                        ctxt,
                        spec.range,
                        rule.name.to_string(),
                        target.clone(),
                        AttrMisuseErrorKind::UnsupportedTarget { supported_targets },
                    );
                }
            }
            AttrSupport::Supported => {
                if let Some(spec) = specs.iter().find(|spec| {
                    !rule.form.accepts(spec) || rule.requires_unsafe && !spec.is_unsafe
                }) {
                    report_attr_misuse(
                        ctxt,
                        spec.range,
                        rule.name.to_string(),
                        target.clone(),
                        AttrMisuseErrorKind::InvalidForm {
                            expected_form: rule.expected_form,
                        },
                    );
                }

                if rule.singleton
                    && let Some(spec) = specs.get(1)
                {
                    report_attr_misuse(
                        ctxt,
                        spec.range,
                        rule.name.to_string(),
                        target.clone(),
                        AttrMisuseErrorKind::Duplicate,
                    );
                }
            }
        }
    }
}

/// Whether every `cfg` attribute in `attrs` holds for the compilation's
/// target and platform. A malformed one is an error and doesn't hold.
pub(super) fn cfg_holds<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    target: AttrTarget,
) -> bool {
    let db = ctxt.db();
    named_attr_specs(Some(ctxt), attrs, "cfg")
        .into_iter()
        .fold(true, |holds, spec| {
            let held = cfg_spec_holds(db, &spec);
            if held.is_none() {
                report_attr_misuse(
                    ctxt,
                    spec.range,
                    "cfg".to_string(),
                    target.clone(),
                    AttrMisuseErrorKind::InvalidForm {
                        expected_form: CFG_EXPECTED.as_str(),
                    },
                );
            }
            holds && held == Some(true)
        })
}

/// Whether the `cfg` attribute `spec` holds for the compilation's target and
/// platform, or `None` if it is malformed.
pub(super) fn cfg_spec_holds(db: &dyn HirDb, spec: &AstAttrSpec) -> Option<bool> {
    if spec.value.is_some() {
        return None;
    }
    let settings = db.compilation_settings();
    let (machine, platform) = (settings.target(db), settings.platform(db));
    let [arg] = &spec.args[..] else {
        return None;
    };
    let key = arg.key.as_deref()?;
    let value = attr_arg_string_value(arg)?;
    CfgPredicate::parse(key, &value).map(|p| p.holds(machine, platform))
}

pub(super) fn validate_unknown_attrs_in_restricted_context<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    target: AttrTarget,
    allowed_names: &[&str],
    expected_attrs: &'static str,
) {
    let Some(attrs) = attrs else { return };

    for attr in attrs {
        let ast::AttrKind::Normal(normal_attr) = attr.kind() else {
            continue;
        };
        let attr_name = normal_attr
            .path()
            .map(|path| path.text().to_string())
            .unwrap_or_default();
        if allowed_names.contains(&attr_name.as_str()) {
            continue;
        }
        report_attr_misuse(
            ctxt,
            attr.syntax().text_range(),
            attr_name,
            target.clone(),
            AttrMisuseErrorKind::UnknownInRestrictedContext { expected_attrs },
        );
    }
}

/// Reports each attribute in `attrs` whose name the compiler doesn't know,
/// suggesting the closest known name.
pub(super) fn report_unknown_attrs<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    target: AttrTarget,
) {
    for attr in attrs.iter().flat_map(|attrs| attrs.normal_attrs()) {
        let name = attr
            .path()
            .map(|path| path.text().to_string())
            .unwrap_or_default();
        // A missing name is a parse error, reported by the parser.
        if name.is_empty() || KNOWN_ATTRS.contains(&name.as_str()) {
            continue;
        }
        let suggestion = closest_known_attr(&name);
        report_attr_misuse(
            ctxt,
            attr.syntax().text_range(),
            name,
            target.clone(),
            AttrMisuseErrorKind::Unknown { suggestion },
        );
    }
}

/// The known attribute name closest to `name`, if it is within a third of
/// `name`'s length (at least one edit) of it.
fn closest_known_attr(name: &str) -> Option<&'static str> {
    let max_distance = (name.chars().count() / 3).max(1);
    KNOWN_ATTRS
        .iter()
        .map(|known| (edit_distance(name, known), *known))
        .filter(|(distance, _)| *distance <= max_distance)
        .min_by_key(|(distance, _)| *distance)
        .map(|(_, known)| known)
}

/// The Levenshtein distance between `a` and `b`.
fn edit_distance(a: &str, b: &str) -> usize {
    let b: Vec<char> = b.chars().collect();
    let mut prev: Vec<usize> = (0..=b.len()).collect();
    for (i, ca) in a.chars().enumerate() {
        let mut cur = vec![i + 1];
        for (j, cb) in b.iter().enumerate() {
            let substitute = prev[j] + usize::from(ca != *cb);
            cur.push(substitute.min(prev[j + 1] + 1).min(cur[j] + 1));
        }
        prev = cur;
    }
    prev[b.len()]
}

pub(super) fn report_unsupported_attr<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    attr_name: &'static str,
    target: AttrTarget,
    supported_targets: &'static str,
) {
    validate_attr_rules(
        ctxt,
        attrs,
        target,
        &[AttrRule::unsupported(attr_name, supported_targets)],
    );
}

fn report_attr_misuse<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    range: TextRange,
    attr_name: String,
    target: AttrTarget,
    kind: AttrMisuseErrorKind,
) {
    let (file, primary_range) = ctxt.source_location(range);
    ctxt.report(AttrMisuseError {
        kind,
        file,
        primary_range,
        attr_name,
        target: target.kind,
        item_name: target.name,
    });
}

pub(super) fn lower_attrs_without_named<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    name: &str,
) -> AttrListId<'db> {
    let db = ctxt.db();

    let retained: Vec<Attr<'db>> = attrs
        .into_iter()
        .flatten()
        .enumerate()
        .filter_map(|(source_idx, attr)| match attr.kind() {
            ast::AttrKind::Normal(normal_attr) if normal_attr.is_named(name) => None,
            ast::AttrKind::Normal(_) | ast::AttrKind::DocComment(_) => {
                Some(Attr::lower_ast(ctxt, attr, source_idx))
            }
        })
        .collect();

    AttrListId::new(db, retained)
}

impl<'db> AttrListId<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::AttrList) -> Self {
        let attrs = ast
            .into_iter()
            .enumerate()
            .map(|(source_idx, attr)| Attr::lower_ast(ctxt, attr, source_idx))
            .collect::<Vec<_>>();
        Self::new(ctxt.db(), attrs)
    }

    pub(super) fn lower_ast_merged(
        ctxt: &mut FileLowerCtxt<'db>,
        first: Option<ast::AttrList>,
        second: Option<ast::AttrList>,
    ) -> Self {
        // Outer and inner module attributes have separate source lists.
        let attrs: Vec<_> = [first, second]
            .into_iter()
            .flatten()
            .flat_map(|list| list.into_iter().enumerate())
            .map(|(source_idx, attr)| Attr::lower_ast(ctxt, attr, source_idx))
            .collect();
        Self::new(ctxt.db(), attrs)
    }

    pub(super) fn lower_ast_opt(ctxt: &mut FileLowerCtxt<'db>, ast: Option<ast::AttrList>) -> Self {
        ast.map(|ast| Self::lower_ast(ctxt, ast))
            .unwrap_or_else(|| Self::new(ctxt.db(), vec![]))
    }
}

impl<'db> Attr<'db> {
    pub(super) fn lower_ast(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: ast::Attr,
        source_idx: usize,
    ) -> Self {
        match ast.kind() {
            ast::AttrKind::Normal(attr) => NormalAttr::lower_ast(ctxt, attr, source_idx).into(),
            ast::AttrKind::DocComment(attr) => DocCommentAttr::lower_ast(ctxt, attr).into(),
        }
    }
}

impl<'db> NormalAttr<'db> {
    pub(super) fn lower_ast(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: ast::NormalAttr,
        source_idx: usize,
    ) -> Self {
        let is_unsafe = ast.is_unsafe();
        if is_unsafe && !ast.is_named("export") && !ast.is_named("import") {
            report_attr_misuse(
                ctxt,
                ast.syntax().text_range(),
                ast.path()
                    .map_or_else(String::new, |path| path.text().to_string()),
                AttrTarget::new("item", None),
                AttrMisuseErrorKind::InvalidForm {
                    expected_form: "an attribute without `unsafe(..)`",
                },
            );
        }
        let path = PathId::lower_ast_partial(ctxt, ast.path());
        let value = ast.value();
        let has_value = value.is_some();
        let value = AttrArgValue::lower_ast_opt(ctxt, value);
        let args = ast.args();
        let has_args = args.is_some();
        let args = args
            .map(|args| {
                args.into_iter()
                    .map(|arg| AttrArg::lower_ast(ctxt, arg))
                    .collect()
            })
            .unwrap_or_default();

        Self {
            source_idx: Some(source_idx),
            path,
            value,
            has_value,
            has_args,
            args,
            is_unsafe,
        }
    }
}

impl<'db> DocCommentAttr<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::DocCommentAttr) -> Self {
        let text = ast
            .doc()
            .map(|doc| doc.text()[3..].to_string())
            .unwrap_or_default();
        Self {
            text: StringId::new(ctxt.db(), text),
        }
    }
}

impl<'db> AttrArg<'db> {
    pub(super) fn lower_ast(ctxt: &mut FileLowerCtxt<'db>, ast: ast::AttrArg) -> Self {
        let ast_key = ast.key();
        let ast_value = ast.value();
        if ast_key.is_none()
            && let Some(ResolvedAttrArgValue::Ident(spelling)) =
                resolve_attr_arg_hole(ctxt, &ast_value)
        {
            return Self {
                key: Partial::Present(PathId::from_ident(
                    ctxt.db(),
                    IdentId::new(ctxt.db(), spelling),
                )),
                value: None,
                has_value: false,
            };
        }
        let key = PathId::lower_ast_partial(ctxt, ast_key);
        let has_value = ast_value.is_some();
        let value = AttrArgValue::lower_ast_opt(ctxt, ast_value);
        Self {
            key,
            value,
            has_value,
        }
    }
}

impl<'db> AttrArgValue<'db> {
    pub(super) fn lower_ast_opt(
        ctxt: &mut FileLowerCtxt<'db>,
        ast: Option<ast::AttrArgValueKind>,
    ) -> Option<Self> {
        match ast {
            Some(ast::AttrArgValueKind::Ident(token)) => {
                Some(Self::Ident(IdentId::lower_token(ctxt, token)))
            }
            Some(ast::AttrArgValueKind::Lit(lit)) => LitKind::lower_ast(ctxt, lit).map(Self::Lit),
            Some(ast::AttrArgValueKind::Expr(expr)) => {
                let known = match expr.kind() {
                    ast::ExprKind::QuoteHole(hole) => ctxt
                        .lookup_quote_hole(hole.syntax().text_range())
                        .and_then(|val| resolve_frozen_hole_attr_value(ctxt.db(), val))
                        .map(|resolved| resolved.into_hir(ctxt.db())),
                    ast::ExprKind::Lit(lit) => lit
                        .lit()
                        .and_then(|lit| LitKind::lower_ast(ctxt, lit))
                        .map(Self::Lit),
                    ast::ExprKind::Path(path) => path
                        .path()
                        .and_then(single_segment_ident)
                        .map(|ident| Self::Ident(IdentId::lower_token(ctxt, ident))),
                    _ => None,
                };
                Some(known.unwrap_or_else(|| {
                    Self::Expr(StringId::new(ctxt.db(), expr.syntax().text().to_string()))
                }))
            }
            None => None,
        }
    }
}
