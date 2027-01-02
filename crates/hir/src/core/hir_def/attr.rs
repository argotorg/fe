use crate::HirDb;

use super::{IdentId, Partial, PathId, StringId};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum ArithmeticMode {
    Checked,
    Unchecked,
}

impl ArithmeticMode {
    pub fn parse(name: &str) -> Option<Self> {
        match name {
            "checked" => Some(Self::Checked),
            "unchecked" => Some(Self::Unchecked),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum InlineHint {
    Hint,
    Always,
    Never,
}

impl InlineHint {
    pub fn pretty_print(self) -> &'static str {
        match self {
            Self::Hint => "#[inline]",
            Self::Always => "#[inline(always)]",
            Self::Never => "#[inline(never)]",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum InlineAttrErrorKind {
    Duplicate,
    InvalidForm,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum LoopUnrollAttrErrorKind {
    Duplicate,
    InvalidForm,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum MustUseAttrErrorKind {
    Duplicate,
    InvalidForm,
    UnsupportedTarget,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum InlineAttr {
    Hint(InlineHint),
    Error(InlineAttrErrorKind),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum LoopUnrollAttr {
    Hint(bool),
    Error(LoopUnrollAttrErrorKind),
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum ManualContractRootAttr<'db> {
    Init { contract_name: StringId<'db> },
    Runtime { contract_name: StringId<'db> },
    Error(ManualContractRootAttrError),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum ManualContractRootAttrError {
    InvalidForm,
    Duplicate,
    WrongTarget,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct KeywordAttrSpec {
    pub is_unsafe: bool,
    pub has_value: bool,
    pub has_args: bool,
    pub args: Vec<KeywordAttrArgSpec>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct KeywordAttrArgSpec {
    pub key: Option<String>,
    pub has_value: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct InlineAttrParseError {
    pub kind: InlineAttrErrorKind,
    pub attr_index: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct LoopUnrollAttrParseError {
    pub kind: LoopUnrollAttrErrorKind,
    pub attr_index: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct MustUseAttrParseError {
    pub kind: MustUseAttrErrorKind,
    pub attr_index: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct ManualContractRootAttrSite<'db> {
    pub attr_name: &'db str,
    pub source_idx: Option<usize>,
    pub is_unsafe: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct ManualContractRootAttrParseError {
    pub kind: ManualContractRootAttrError,
    pub attr_index: usize,
}

pub(crate) fn parse_inline_attr_specs(
    attrs: impl IntoIterator<Item = KeywordAttrSpec>,
) -> Result<Option<InlineHint>, InlineAttrParseError> {
    let mut inline_hint = None;

    for (attr_index, attr) in attrs.into_iter().enumerate() {
        let parsed_hint = parse_inline_attr_spec(&attr)
            .map_err(|kind| InlineAttrParseError { kind, attr_index })?;

        if inline_hint.is_some() {
            return Err(InlineAttrParseError {
                kind: InlineAttrErrorKind::Duplicate,
                attr_index,
            });
        }

        inline_hint = Some(parsed_hint);
    }

    Ok(inline_hint)
}

pub(crate) fn parse_loop_unroll_attr_specs(
    attrs: impl IntoIterator<Item = KeywordAttrSpec>,
) -> Result<Option<bool>, LoopUnrollAttrParseError> {
    let mut unroll_hint = None;

    for (attr_index, attr) in attrs.into_iter().enumerate() {
        let parsed_hint = parse_keyword_attr_spec(&attr, true, &[("never", false)])
            .map_err(|()| LoopUnrollAttrErrorKind::InvalidForm)
            .map_err(|kind| LoopUnrollAttrParseError { kind, attr_index })?;

        if unroll_hint.is_some() {
            return Err(LoopUnrollAttrParseError {
                kind: LoopUnrollAttrErrorKind::Duplicate,
                attr_index,
            });
        }

        unroll_hint = Some(parsed_hint);
    }

    Ok(unroll_hint)
}

pub(crate) fn parse_must_use_attr_specs(
    attrs: impl IntoIterator<Item = KeywordAttrSpec>,
) -> Result<bool, MustUseAttrParseError> {
    let mut has_must_use = false;

    for (attr_index, attr) in attrs.into_iter().enumerate() {
        parse_marker_attr_spec(&attr)
            .map_err(|()| MustUseAttrErrorKind::InvalidForm)
            .map_err(|kind| MustUseAttrParseError { kind, attr_index })?;

        if has_must_use {
            return Err(MustUseAttrParseError {
                kind: MustUseAttrErrorKind::Duplicate,
                attr_index,
            });
        }

        has_must_use = true;
    }

    Ok(has_must_use)
}

pub(crate) fn parse_manual_contract_root_attr_specs<'db>(
    db: &'db dyn HirDb,
    attrs: impl IntoIterator<Item = (&'db str, KeywordAttrSpec)>,
) -> Result<Option<ManualContractRootAttr<'db>>, ManualContractRootAttrParseError> {
    let mut root_attr = None;

    for (attr_index, (name, attr)) in attrs.into_iter().enumerate() {
        let parsed = parse_manual_contract_root_attr_spec(db, name, &attr)
            .map_err(|kind| ManualContractRootAttrParseError { kind, attr_index })?;

        if root_attr.is_some() {
            return Err(ManualContractRootAttrParseError {
                kind: ManualContractRootAttrError::Duplicate,
                attr_index,
            });
        }

        root_attr = Some(parsed);
    }

    Ok(root_attr)
}

fn parse_inline_attr_spec(attr: &KeywordAttrSpec) -> Result<InlineHint, InlineAttrErrorKind> {
    parse_keyword_attr_spec(
        attr,
        InlineHint::Hint,
        &[("always", InlineHint::Always), ("never", InlineHint::Never)],
    )
    .map_err(|()| InlineAttrErrorKind::InvalidForm)
}

fn parse_manual_contract_root_attr_spec<'db>(
    db: &'db dyn HirDb,
    name: &str,
    attr: &KeywordAttrSpec,
) -> Result<ManualContractRootAttr<'db>, ManualContractRootAttrError> {
    if attr.is_unsafe || attr.has_value || !attr.has_args || attr.args.len() != 1 {
        return Err(ManualContractRootAttrError::InvalidForm);
    }

    let arg = &attr.args[0];
    if arg.has_value {
        return Err(ManualContractRootAttrError::InvalidForm);
    }
    let Some(key) = arg.key.as_deref() else {
        return Err(ManualContractRootAttrError::InvalidForm);
    };
    let contract_name = StringId::new(db, key.to_string());
    match name {
        "contract_init" => Ok(ManualContractRootAttr::Init { contract_name }),
        "contract_runtime" => Ok(ManualContractRootAttr::Runtime { contract_name }),
        _ => Err(ManualContractRootAttrError::InvalidForm),
    }
}

pub(crate) fn parse_marker_attr_spec(attr: &KeywordAttrSpec) -> Result<(), ()> {
    parse_marker_attr_spec_with_unsafe(attr, false)
}

fn parse_marker_attr_spec_with_unsafe(
    attr: &KeywordAttrSpec,
    require_unsafe: bool,
) -> Result<(), ()> {
    if attr.is_unsafe != require_unsafe {
        return Err(());
    }
    parse_keyword_attr_spec_body(attr, (), &[])
}

fn parse_keyword_attr_spec<T: Copy>(
    attr: &KeywordAttrSpec,
    bare: T,
    args: &[(&str, T)],
) -> Result<T, ()> {
    if attr.is_unsafe {
        return Err(());
    }
    parse_keyword_attr_spec_body(attr, bare, args)
}

fn parse_keyword_attr_spec_body<T: Copy>(
    attr: &KeywordAttrSpec,
    bare: T,
    args: &[(&str, T)],
) -> Result<T, ()> {
    if attr.has_value {
        return Err(());
    }
    if !attr.has_args {
        return Ok(bare);
    }
    if attr.args.len() != 1 {
        return Err(());
    }

    let arg = &attr.args[0];
    if arg.has_value {
        return Err(());
    }

    args.iter()
        .find_map(|(name, value)| (arg.key.as_deref() == Some(*name)).then_some(*value))
        .ok_or(())
}

#[salsa::interned]
#[derive(Debug)]
pub struct AttrListId<'db> {
    pub data: Vec<Attr<'db>>,
}

impl<'db> AttrListId<'db> {
    /// Returns true if this attribute list contains an attribute with the given name.
    ///
    /// Only checks simple identifier attributes (e.g., `#[msg]`), not path attributes.
    pub fn has_attr(self, db: &'db dyn HirDb, name: &str) -> bool {
        self.data(db).iter().any(|attr| {
            if let Attr::Normal(normal_attr) = attr
                && let Some(path) = normal_attr.path.to_opt()
                && let Some(ident) = path.as_ident(db)
            {
                ident.data(db) == name
            } else {
                false
            }
        })
    }

    /// Returns true if this attribute list contains a marker attribute with the given name.
    ///
    /// Marker attributes have no arguments, no value, and no `()` in lowered HIR,
    /// for example `#[payable]`.
    pub fn has_marker_attr(self, db: &'db dyn HirDb, name: &str) -> bool {
        self.has_marker_attr_with_unsafe(db, name, false)
    }

    /// Returns true if this attribute list contains an `#[unsafe(name)]` marker attribute.
    pub fn has_unsafe_marker_attr(self, db: &'db dyn HirDb, name: &str) -> bool {
        self.has_marker_attr_with_unsafe(db, name, true)
    }

    fn has_marker_attr_with_unsafe(
        self,
        db: &'db dyn HirDb,
        name: &str,
        require_unsafe: bool,
    ) -> bool {
        self.data(db).iter().any(|attr| {
            let Attr::Normal(normal_attr) = attr else {
                return false;
            };
            if normal_attr
                .path
                .to_opt()
                .and_then(|path| path.as_ident(db))
                .is_none_or(|ident| ident.data(db) != name)
            {
                return false;
            }

            parse_marker_attr_spec_with_unsafe(&normal_attr.keyword_attr_spec(db), require_unsafe)
                .is_ok()
        })
    }

    /// Returns the attribute with the given name, if present.
    pub fn get_attr(self, db: &'db dyn HirDb, name: &str) -> Option<&'db NormalAttr<'db>> {
        self.data(db).iter().find_map(|attr| {
            if let Attr::Normal(normal_attr) = attr
                && let Some(path) = normal_attr.path.to_opt()
                && let Some(ident) = path.as_ident(db)
                && ident.data(db) == name
            {
                Some(normal_attr)
            } else {
                None
            }
        })
    }

    pub fn arithmetic_mode(self, db: &'db dyn HirDb) -> Option<ArithmeticMode> {
        self.data(db)
            .iter()
            .filter_map(|attr| {
                let Attr::Normal(normal_attr) = attr else {
                    return None;
                };
                let path = normal_attr.path.to_opt()?;
                let ident = path.as_ident(db)?;
                if ident.data(db) != "arithmetic" {
                    return None;
                }
                normal_attr.arithmetic_mode_arg(db)
            })
            .last()
    }
    pub fn inline_attr(self, db: &'db dyn HirDb) -> Option<InlineAttr> {
        match parse_inline_attr_specs(self.data(db).iter().filter_map(|attr| {
            let Attr::Normal(normal_attr) = attr else {
                return None;
            };
            if normal_attr
                .path
                .to_opt()
                .and_then(|path| path.as_ident(db))
                .is_none_or(|ident| ident.data(db) != "inline")
            {
                return None;
            }

            Some(normal_attr.keyword_attr_spec(db))
        })) {
            Ok(Some(hint)) => Some(InlineAttr::Hint(hint)),
            Ok(None) => None,
            Err(err) => Some(InlineAttr::Error(err.kind)),
        }
    }

    pub(crate) fn parse_loop_unroll_attr(
        self,
        db: &'db dyn HirDb,
    ) -> Result<Option<bool>, LoopUnrollAttrParseError> {
        parse_loop_unroll_attr_specs(self.data(db).iter().filter_map(|attr| {
            let Attr::Normal(normal_attr) = attr else {
                return None;
            };
            normal_attr.loop_unroll_attr_spec(db)
        }))
    }

    pub fn loop_unroll_attr(self, db: &'db dyn HirDb) -> Option<LoopUnrollAttr> {
        match self.parse_loop_unroll_attr(db) {
            Ok(Some(hint)) => Some(LoopUnrollAttr::Hint(hint)),
            Ok(None) => None,
            Err(err) => Some(LoopUnrollAttr::Error(err.kind)),
        }
    }

    pub fn is_must_use(self, db: &'db dyn HirDb) -> bool {
        parse_must_use_attr_specs(self.data(db).iter().filter_map(|attr| {
            let Attr::Normal(normal_attr) = attr else {
                return None;
            };
            if normal_attr
                .path
                .to_opt()
                .and_then(|path| path.as_ident(db))
                .is_none_or(|ident| ident.data(db) != "must_use")
            {
                return None;
            }

            Some(normal_attr.keyword_attr_spec(db))
        }))
        .unwrap_or(false)
    }

    pub(crate) fn parse_manual_contract_root_attr(
        self,
        db: &'db dyn HirDb,
    ) -> Result<
        Option<(ManualContractRootAttr<'db>, ManualContractRootAttrSite<'db>)>,
        (ManualContractRootAttrError, ManualContractRootAttrSite<'db>),
    > {
        let entries: Vec<_> = self
            .data(db)
            .iter()
            .filter_map(|attr| {
                let Attr::Normal(normal_attr) = attr else {
                    return None;
                };
                let name = normal_attr
                    .path
                    .to_opt()
                    .and_then(|path| path.as_ident(db))
                    .map(|ident| ident.data(db).as_str())?;
                matches!(name, "contract_init" | "contract_runtime").then_some((
                    ManualContractRootAttrSite {
                        attr_name: name,
                        source_idx: normal_attr.source_idx,
                        is_unsafe: normal_attr.is_unsafe,
                    },
                    normal_attr.keyword_attr_spec(db),
                ))
            })
            .collect();
        match parse_manual_contract_root_attr_specs(
            db,
            entries
                .iter()
                .map(|(site, spec)| (site.attr_name, spec.clone())),
        ) {
            Ok(Some(attr)) => Ok(Some((attr, entries[0].0))),
            Ok(None) => Ok(None),
            Err(err) => Err((err.kind, entries[err.attr_index].0)),
        }
    }

    pub fn manual_contract_root_attr(
        self,
        db: &'db dyn HirDb,
    ) -> Option<ManualContractRootAttr<'db>> {
        match self.parse_manual_contract_root_attr(db) {
            Ok(Some((attr, _))) => Some(attr),
            Ok(None) => None,
            Err((err, _)) => Some(ManualContractRootAttr::Error(err)),
        }
    }
}

impl<'db> NormalAttr<'db> {
    /// Returns true if this attribute has an argument with the given key (no value).
    ///
    /// For example, `#[test(should_revert)]` has the argument `should_revert`.
    pub fn has_arg(&self, db: &'db dyn HirDb, key: &str) -> bool {
        self.args.iter().any(|arg| {
            !arg.has_value
                && arg
                    .key
                    .to_opt()
                    .and_then(|p| p.as_ident(db))
                    .is_some_and(|ident| ident.data(db) == key)
        })
    }

    /// Returns the integer value for an attribute argument with the given key.
    ///
    /// For example, `#[test(panic = 0x11)]` with key `"panic"` returns `Some(BigUint(0x11))`.
    pub fn int_arg(&self, db: &'db dyn HirDb, key: &str) -> Option<num_bigint::BigUint> {
        self.args.iter().find_map(|arg| {
            let ident = arg.key.to_opt().and_then(|p| p.as_ident(db))?;
            if ident.data(db) != key {
                return None;
            }
            match &arg.value {
                Some(AttrArgValue::Lit(super::LitKind::Int(int_id))) => {
                    Some(int_id.data(db).clone())
                }
                _ => None,
            }
        })
    }

    pub fn arithmetic_mode_arg(&self, db: &'db dyn HirDb) -> Option<ArithmeticMode> {
        let [arg] = self.args.as_slice() else {
            return None;
        };
        if arg.has_value {
            return None;
        }
        let mode = arg
            .key
            .to_opt()
            .and_then(|path| path.as_ident(db))
            .map(|ident| ident.data(db).as_str())?;
        ArithmeticMode::parse(mode)
    }

    pub(crate) fn keyword_attr_spec(&self, db: &'db dyn HirDb) -> KeywordAttrSpec {
        KeywordAttrSpec {
            is_unsafe: self.is_unsafe,
            has_value: self.has_value,
            has_args: self.has_args,
            args: self
                .args
                .iter()
                .map(|arg| KeywordAttrArgSpec {
                    key: arg.key_str(db).map(str::to_owned),
                    has_value: arg.has_value,
                })
                .collect(),
        }
    }

    pub(crate) fn loop_unroll_attr_spec(&self, db: &'db dyn HirDb) -> Option<KeywordAttrSpec> {
        match self
            .path
            .to_opt()
            .and_then(|path| path.as_ident(db))
            .map(|ident| ident.data(db).as_str())
        {
            Some("unroll") => {}
            Some(_) | None => return None,
        }

        Some(self.keyword_attr_spec(db))
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, derive_more::From, salsa::SalsaValue)]
pub enum Attr<'db> {
    Normal(NormalAttr<'db>),
    DocComment(DocCommentAttr<'db>),
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct NormalAttr<'db> {
    /// Position in the original AST list, including docs and consumed attributes.
    /// Synthetic attributes have no source position.
    pub source_idx: Option<usize>,
    pub path: Partial<PathId<'db>>,
    /// The value after `=` in `#[attr = value]`.
    pub value: Option<AttrArgValue<'db>>,
    /// True when the source contained `= ...`, even if the typed value was not lowerable.
    pub has_value: bool,
    /// True when the source contained `(...)`, even if the lowered arg list is empty.
    pub has_args: bool,
    pub args: Vec<AttrArg<'db>>,
    /// True when the source wrapped the attribute in `#[unsafe(...)]`.
    pub is_unsafe: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct DocCommentAttr<'db> {
    /// This is the text of the doc comment, excluding the `///` prefix.
    pub text: StringId<'db>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct AttrArg<'db> {
    pub key: Partial<PathId<'db>>,
    /// The value after `=` in `#[attr(key = value)]`.
    pub value: Option<AttrArgValue<'db>>,
    /// True when the source contained `= ...`, even if the typed value was not lowerable.
    pub has_value: bool,
}

impl<'db> AttrArg<'db> {
    pub fn key_str(&self, db: &'db dyn HirDb) -> Option<&str> {
        self.key
            .to_opt()
            .and_then(|p| p.as_ident(db))
            .map(|i| i.data(db).as_str())
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum AttrArgValue<'db> {
    Ident(IdentId<'db>),
    Lit(super::LitKind<'db>),
    /// The source of an expression argument, which the attribute's owner
    /// lowers itself (`#[slot(BASE + 1)]`).
    Expr(StringId<'db>),
}
