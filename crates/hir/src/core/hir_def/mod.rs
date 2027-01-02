pub mod attr;
pub mod authored;
pub mod body;
pub mod effects;
pub mod expr;
pub mod ident;
pub mod item;
pub mod params;
pub mod pat;
pub mod path;
pub mod prim_ty;
pub mod scope_graph;
pub mod stmt;
pub mod types;
pub mod use_tree;

mod scope_graph_viz;

pub(crate) mod module_tree;

pub use attr::*;
pub use authored::*;
pub use body::*;
use common::ingot::{Ingot, IngotKind, Stage};
pub use effects::*;
pub use expr::*;
pub use ident::*;
pub use item::*;
pub use module_tree::*;
use num_bigint::BigUint;
pub use params::*;
pub use pat::*;
pub use path::*;
use salsa::SalsaValue;
pub use stmt::*;
pub use types::*;
pub use use_tree::*;

use crate::HirDb;

/// A stage-indexed view of an ingot.
///
/// Intra-ingot analysis preserves `stage`; cross-ingot dependencies always
/// project to `Stage::Prepared`. Intentionally omits `From<Ingot<'db>>` so
/// stage propagation cannot be silently dropped inside HIR analysis.
#[salsa::interned]
#[derive(Debug)]
pub struct IngotView<'db> {
    #[returns(copy)]
    pub ingot: Ingot<'db>,
    #[returns(copy)]
    pub stage: Stage,
}

impl<'db> IngotView<'db> {
    pub fn prepared(db: &'db dyn HirDb, ingot: Ingot<'db>) -> Self {
        Self::new(db, ingot, Stage::Prepared)
    }

    pub fn is_core(self, db: &'db dyn HirDb) -> bool {
        matches!(self.ingot(db).kind(db), IngotKind::Core)
    }

    pub fn module_tree_at(self, db: &'db dyn HirDb) -> &'db ModuleTree<'db> {
        module_tree_at_impl(db, self)
    }

    pub fn all_modules_at(self, db: &'db dyn HirDb) -> &'db Vec<TopLevelMod<'db>> {
        all_modules_at_impl(db, self)
    }

    pub fn root_mod_at(self, db: &'db dyn HirDb) -> TopLevelMod<'db> {
        self.module_tree_at(db)
            .root_data()
            .expect("root_mod called on empty ingot (deleted or no files?)")
            .top_mod
    }

    pub fn resolved_external_ingots_at(
        self,
        db: &'db dyn HirDb,
    ) -> &'db Vec<(IdentId<'db>, IngotView<'db>)> {
        resolved_external_ingots_at_impl(db, self)
    }

    pub fn all_enums_at(self, db: &'db dyn HirDb) -> &'db Vec<Enum<'db>> {
        all_enums_at_impl(db, self)
    }

    pub fn all_impl_traits_at(self, db: &'db dyn HirDb) -> &'db Vec<ImplTrait<'db>> {
        all_impl_traits_at_impl(db, self)
    }

    pub fn all_funcs_at(self, db: &'db dyn HirDb) -> &'db Vec<Func<'db>> {
        all_funcs_at_impl(db, self)
    }

    pub fn all_impls_at(self, db: &'db dyn HirDb) -> &'db Vec<Impl<'db>> {
        all_impls_at_impl(db, self)
    }
}

#[salsa::tracked]
pub(crate) fn all_modules_at_impl<'db>(
    db: &'db dyn HirDb,
    view: IngotView<'db>,
) -> Vec<TopLevelMod<'db>> {
    view.module_tree_at(db).all_modules().collect()
}

#[salsa::tracked]
pub(crate) fn resolved_external_ingots_at_impl<'db>(
    db: &'db dyn HirDb,
    view: IngotView<'db>,
) -> Vec<(IdentId<'db>, IngotView<'db>)> {
    view.ingot(db)
        .dependencies(db)
        .iter()
        .filter_map(|(name, url)| {
            db.workspace()
                .containing_ingot(db, url.clone())
                // Skip ingots with no files (e.g. deleted during incremental
                // workspace change). Name resolution will naturally report
                // "unresolved import" for the missing dependency.
                .map(|dep| IngotView::prepared(db, dep))
                .filter(|dep| dep.module_tree_at(db).root_data().is_some())
                .map(|dep| (IdentId::new(db, name.as_str()), dep))
        })
        .collect()
}

#[salsa::tracked]
pub(crate) fn all_enums_at_impl<'db>(db: &'db dyn HirDb, view: IngotView<'db>) -> Vec<Enum<'db>> {
    view.all_modules_at(db)
        .iter()
        .flat_map(|top_mod| top_mod.all_enums(db).to_vec())
        .collect()
}

#[salsa::tracked]
pub(crate) fn all_impl_traits_at_impl<'db>(
    db: &'db dyn HirDb,
    view: IngotView<'db>,
) -> Vec<ImplTrait<'db>> {
    view.all_modules_at(db)
        .iter()
        .flat_map(|top_mod| top_mod.all_impl_traits(db).to_vec())
        .collect()
}

#[salsa::tracked]
pub(crate) fn all_funcs_at_impl<'db>(db: &'db dyn HirDb, view: IngotView<'db>) -> Vec<Func<'db>> {
    view.all_modules_at(db)
        .iter()
        .flat_map(|top_mod| top_mod.all_funcs(db).to_vec())
        .collect()
}

#[salsa::tracked]
pub(crate) fn all_impls_at_impl<'db>(db: &'db dyn HirDb, view: IngotView<'db>) -> Vec<Impl<'db>> {
    view.all_modules_at(db)
        .iter()
        .flat_map(|top_mod| top_mod.all_impls(db).to_vec())
        .collect()
}

pub trait HirIngot<'db> {
    fn module_tree(self, db: &'db dyn HirDb) -> &'db ModuleTree<'db>;
    fn all_modules(self, db: &'db dyn HirDb) -> &'db Vec<TopLevelMod<'db>>;
    fn root_mod(self, db: &'db dyn HirDb) -> TopLevelMod<'db>;
    fn resolved_external_ingots(self, db: &'db dyn HirDb) -> &'db Vec<(IdentId<'db>, Ingot<'db>)>;
    fn all_enums(self, db: &'db dyn HirDb) -> &'db Vec<Enum<'db>>;
    fn all_impl_traits(self, db: &'db dyn HirDb) -> &'db Vec<ImplTrait<'db>>;
    fn all_funcs(self, db: &'db dyn HirDb) -> &'db Vec<Func<'db>>;
    fn all_impls(self, db: &'db dyn HirDb) -> &'db Vec<Impl<'db>>;
    fn is_core(&self, db: &'db dyn HirDb) -> bool;
}

#[salsa::tracked]
impl<'db> HirIngot<'db> for Ingot<'db> {
    /// Returns a module tree of the given ingot at `Stage::Prepared`.
    fn module_tree(self, db: &'db dyn HirDb) -> &'db ModuleTree<'db> {
        IngotView::prepared(db, self).module_tree_at(db)
    }

    fn all_modules(self, db: &'db dyn HirDb) -> &'db Vec<TopLevelMod<'db>> {
        IngotView::prepared(db, self).all_modules_at(db)
    }

    fn root_mod(self, db: &'db dyn HirDb) -> TopLevelMod<'db> {
        IngotView::prepared(db, self).root_mod_at(db)
    }

    /// Returns the root modules and names of external ingots that the given `ingot`
    /// depends on.
    #[salsa::tracked]
    fn resolved_external_ingots(self, db: &'db dyn HirDb) -> Vec<(IdentId<'db>, Ingot<'db>)> {
        IngotView::prepared(db, self)
            .resolved_external_ingots_at(db)
            .iter()
            .map(|(name, dep)| (*name, dep.ingot(db)))
            .collect()
    }

    fn all_enums(self, db: &'db dyn HirDb) -> &'db Vec<Enum<'db>> {
        IngotView::prepared(db, self).all_enums_at(db)
    }

    fn all_impl_traits(self, db: &'db dyn HirDb) -> &'db Vec<ImplTrait<'db>> {
        IngotView::prepared(db, self).all_impl_traits_at(db)
    }

    fn all_funcs(self, db: &'db dyn HirDb) -> &'db Vec<Func<'db>> {
        IngotView::prepared(db, self).all_funcs_at(db)
    }

    fn all_impls(self, db: &'db dyn HirDb) -> &'db Vec<Impl<'db>> {
        IngotView::prepared(db, self).all_impls_at(db)
    }

    fn is_core(&self, db: &'db dyn HirDb) -> bool {
        matches!(self.kind(db), IngotKind::Core)
    }
}

#[salsa::interned]
#[derive(Debug)]
pub struct IntegerId<'db> {
    pub data: BigUint,
}

impl<'db> IntegerId<'db> {
    pub fn from_usize(db: &'db dyn HirDb, value: usize) -> Self {
        let data = BigUint::from(value);
        Self::new(db, data)
    }
}

#[salsa::interned]
#[derive(Debug)]
pub struct StringId<'db> {
    /// The decoded UTF-8 text of the string literal, without the quotes.
    pub data: String,
}

impl<'db> StringId<'db> {
    pub fn from_str(db: &'db dyn HirDb, value: &str) -> Self {
        let data = value.to_string();
        Self::new(db, data)
    }

    pub fn len_bytes(&self, db: &dyn HirDb) -> usize {
        self.data(db).len()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, derive_more::From, salsa::SalsaValue)]
pub enum LitKind<'db> {
    Int(IntegerId<'db>),
    String(StringId<'db>),
    Bool(bool),
    /// A byte literal, `b'x'`, of type `u8`.
    Byte(u8),
}

/// `Partial<T>` is a type that explicitly indicates the possibility that an HIR
/// node cannot be generated due to syntax errors in the source file.
///
/// If a node is `Partial::Absent`, it means that the corresponding AST either
/// does not exist or is erroneous. When a `Partial::Absent` is generated, the
/// relevant error is always generated by the parser, so in Analysis phases, it
/// can often be ignored.
///
/// This type is clearly distinguished from `Option<T>`. The
/// `Option<T>` type is used to hold syntactically valid optional nodes, while
/// `Partial<T>` means that a syntactically required element may be missing.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default, SalsaValue)]
pub enum Partial<T> {
    Present(T),
    #[default]
    Absent,
}

impl<T> Partial<T> {
    pub fn unwrap(self) -> T {
        match self {
            Self::Present(value) => value,
            Self::Absent => panic!("unwrap called on absent value"),
        }
    }

    pub fn unwrap_ref(&self) -> &T {
        match self {
            Self::Present(value) => value,
            Self::Absent => panic!("unwrap called on absent value"),
        }
    }

    pub fn to_opt(self) -> Option<T> {
        match self {
            Self::Present(value) => Some(value),
            Self::Absent => None,
        }
    }

    pub fn is_present(&self) -> bool {
        matches!(self, Self::Present(_))
    }

    pub fn borrowed(&self) -> Partial<&T> {
        match self {
            Self::Present(value) => Partial::Present(value),
            Self::Absent => Partial::Absent,
        }
    }
}

impl<T> PartialEq<T> for Partial<T>
where
    T: PartialEq,
{
    fn eq(&self, other: &T) -> bool {
        match self {
            Self::Present(a) => a == other,
            _ => false,
        }
    }
}

impl<T> From<Option<T>> for Partial<T> {
    fn from(value: Option<T>) -> Self {
        if let Some(value) = value {
            Self::Present(value)
        } else {
            Self::Absent
        }
    }
}

impl<T> From<Partial<T>> for Option<T> {
    fn from(value: Partial<T>) -> Option<T> {
        value.to_opt()
    }
}
