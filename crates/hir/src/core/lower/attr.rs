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
}

#[derive(Debug, Clone, Copy)]
pub(super) enum AttrForm {
    Bare,
    SingleArg {
        allow_bare: bool,
        allowed_args: &'static [&'static str],
    },
    /// One expression argument: `#[slot(BASE + 1)]`, `#[slot(BASE)]`.
    SingleExpr,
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
                            value: None
                        }] | [AstAttrArgSpec {
                            key: None,
                            value: Some(ast::AttrArgValueKind::Expr(_))
                        }]
                    )
            }
        }
    }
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
pub(super) struct AstAttrArgSpec {
    pub key: Option<String>,
    pub value: Option<ast::AttrArgValueKind>,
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
                            if key.is_none()
                                && let Some(ctxt) = ctxt
                                && let Some(common::generation::FrozenHoleValue::Ident(ident)) =
                                    attr_arg_hole_value(ctxt, &value)
                            {
                                return AstAttrArgSpec {
                                    key: Some(ident.spelling),
                                    value: None,
                                };
                            }
                            AstAttrArgSpec {
                                key: key.map(|key| key.text().to_string()),
                                value,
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

/// A header is read from the source module, before resolving a trait or running a
/// provider. An explicit empty list must stay distinct from a missing header.
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub(crate) struct DefaultBounds {
    pub(crate) header: TextRange,
    pub(crate) marker: Option<TextRange>,
}

pub(super) fn read_default_bounds(attr: &ast::NormalAttr, in_core: bool) -> Option<DefaultBounds> {
    if attr.is_unsafe() || attr.value().is_some() {
        return None;
    }
    let args = attr.args()?;
    let mut entries = args.iter();
    let marker = if let Some(arg) = entries.next() {
        if arg.value().is_some() {
            return None;
        }
        let path = arg.key()?;
        let mut segments = path.segments();
        for expected in [
            if in_core { "ingot" } else { "core" },
            "marker",
            "Droppable",
        ] {
            let segment = segments.next()?;
            if segment.generic_args().is_some() || segment.ident()?.text() != expected {
                return None;
            }
        }
        if segments.next().is_some() || entries.next().is_some() {
            return None;
        }
        Some(path.syntax().text_range())
    } else {
        None
    };
    Some(DefaultBounds {
        header: attr.syntax().text_range(),
        marker,
    })
}

fn validate_default_bounds(
    ctxt: &mut FileLowerCtxt<'_>,
    attrs: &ast::AttrList,
    target: &AttrTarget,
) {
    use common::stdlib::{BuiltinLibrary, is_authorized_builtin_library};

    for (index, attr) in attrs.normal_attrs_named("default_bounds").enumerate() {
        let db = ctxt.db();
        let module = ctxt.top_mod();
        let ingot = module.ingot(db);
        let in_core = is_authorized_builtin_library(db, ingot, BuiltinLibrary::Core);
        let root = module.ingot_view(db).root_mod_at(db);
        let file_header = attrs
            .syntax()
            .parent()
            .and_then(ast::ItemList::cast)
            .and_then(|items| items.syntax().parent())
            .and_then(ast::Root::cast)
            .is_some();
        let is_prelude =
            in_core && module.name(db).data(db) == "prelude" && module.parent(db) == Some(root);
        let kind = if !file_header
            || ctxt.generated_origin.is_some()
            || (module != root && !is_prelude)
        {
            AttrMisuseErrorKind::UnsupportedTarget {
                supported_targets: "the ingot root or the builtin core prelude, as an inner attribute",
            }
        } else if index > 0 {
            AttrMisuseErrorKind::Duplicate
        } else if read_default_bounds(&attr, in_core).is_none() {
            AttrMisuseErrorKind::InvalidForm {
                expected_form: if in_core {
                    "`#![default_bounds()]` or `#![default_bounds(ingot::marker::Droppable)]`"
                } else {
                    "`#![default_bounds()]` or `#![default_bounds(core::marker::Droppable)]`"
                },
            }
        } else {
            continue;
        };
        report_attr_misuse(
            ctxt,
            attr.syntax().text_range(),
            "default_bounds".into(),
            target.clone(),
            kind,
        );
    }
}

pub(super) fn validate_attr_rules<'db>(
    ctxt: &mut FileLowerCtxt<'db>,
    attrs: Option<ast::AttrList>,
    target: AttrTarget,
    rules: &[AttrRule],
) {
    if let Some(attrs) = &attrs {
        validate_default_bounds(ctxt, attrs, &target);
    }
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
    let settings = db.compilation_settings();
    let (machine, platform) = (settings.target(db), settings.platform(db));
    let [
        AstAttrArgSpec {
            key: Some(key),
            value: Some(ast::AttrArgValueKind::Lit(lit)),
        },
    ] = &spec.args[..]
    else {
        return None;
    };
    let ast::LitKind::String(value) = lit.kind() else {
        return None;
    };
    let value = value.value().ok().filter(|_| spec.value.is_none())?;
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
        if is_unsafe && !ast.is_named("export") {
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
            && let Some(common::generation::FrozenHoleValue::Ident(ident)) =
                attr_arg_hole_value(ctxt, &ast_value)
        {
            return Self {
                key: Partial::Present(PathId::from_ident(
                    ctxt.db(),
                    IdentId::new(ctxt.db(), ident.spelling),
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
                    ast::ExprKind::QuoteHole(hole) => {
                        use common::generation::{FrozenHoleValue, FrozenScalar};
                        match ctxt.lookup_quote_hole(hole.syntax().text_range()) {
                            Some(FrozenHoleValue::Ident(ident)) => {
                                Some(Self::Ident(IdentId::new(ctxt.db(), ident.spelling)))
                            }
                            Some(FrozenHoleValue::Scalar(FrozenScalar::Bool(b))) => {
                                Some(Self::Lit(LitKind::Bool(b)))
                            }
                            Some(FrozenHoleValue::Scalar(FrozenScalar::Text(text))) => {
                                Some(Self::Lit(LitKind::String(StringId::new(ctxt.db(), text))))
                            }
                            Some(FrozenHoleValue::Scalar(FrozenScalar::Int {
                                negative: false,
                                bytes,
                                ..
                            })) => Some(Self::Lit(LitKind::Int(
                                crate::core::hir_def::IntegerId::new(
                                    ctxt.db(),
                                    num_bigint::BigUint::from_bytes_be(&bytes),
                                ),
                            ))),
                            _ => None,
                        }
                    }
                    ast::ExprKind::Lit(lit) => lit
                        .lit()
                        .and_then(|lit| LitKind::lower_ast(ctxt, lit))
                        .map(Self::Lit),
                    ast::ExprKind::Path(path) => path.path().and_then(|path| {
                        let mut segments = path.segments();
                        let segment = segments.next()?;
                        if segments.next().is_some() || segment.generic_args().is_some() {
                            return None;
                        }
                        match segment.kind() {
                            Some(ast::PathSegmentKind::Ident(ident)) => {
                                Some(Self::Ident(IdentId::lower_token(ctxt, ident)))
                            }
                            _ => None,
                        }
                    }),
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
