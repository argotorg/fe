//! References from generated code to declarations and lexical producer scopes.
//!
//! Generated code is lowered into the module that receives it, while naming
//! declarations written elsewhere (reflected subjects, dependency types, and
//! quoting producer scopes). Authored references carry a `TopLevelMod` and
//! syntax `TextRange` so their `ScopeId` resolves lazily without crossing DBs.

use common::ingot::Ingot;
use parser::TextRange;

use super::{ItemKind, TopLevelMod, scope_graph::ScopeId};
use crate::HirDb;

#[salsa::interned]
#[derive(Debug)]
pub struct AuthoredScope<'db> {
    #[returns(copy)]
    pub top_mod: TopLevelMod<'db>,
    #[returns(copy)]
    pub locator: AuthoredLocator<'db>,
}

/// One copy of a quotation in the destination HIR.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub struct QuotedPathOrigin<'db> {
    pub(crate) producer: AuthoredScope<'db>,
    pub(crate) range: TextRange,
    pub(crate) frame_id: usize,
}

/// The scope named by a generated reference.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum AuthoredLocator<'db> {
    /// The struct, enum, trait, or module declared by the item node at this range.
    Item(TextRange),
    /// A declaration checked against a prepared dependency publication.
    Completed(ItemKind<'db>),
    /// The generic parameter at `index` of the implementation header written at `item`.
    GenericParam { item: TextRange, index: u16 },
    /// The lexical scope where a quotation was written.
    Producer {
        module: Option<TextRange>,
        block: Option<TextRange>,
    },
}

impl<'db> AuthoredScope<'db> {
    pub fn item(db: &'db dyn HirDb, top_mod: TopLevelMod<'db>, range: TextRange) -> Self {
        Self::new(db, top_mod, AuthoredLocator::Item(range))
    }

    pub fn generic_param(
        db: &'db dyn HirDb,
        top_mod: TopLevelMod<'db>,
        item: TextRange,
        index: u16,
    ) -> Self {
        Self::new(db, top_mod, AuthoredLocator::GenericParam { item, index })
    }

    pub fn producer(
        db: &'db dyn HirDb,
        top_mod: TopLevelMod<'db>,
        module: Option<TextRange>,
        block: Option<TextRange>,
    ) -> Self {
        Self::new(db, top_mod, AuthoredLocator::Producer { module, block })
    }

    /// Resolves this reference lazily to its `ScopeId`.
    pub fn resolve(self, db: &'db dyn HirDb) -> ScopeId<'db> {
        crate::core::lower::resolve_authored_scope(db, self)
    }

    pub fn ingot(self, db: &'db dyn HirDb) -> Ingot<'db> {
        self.top_mod(db).ingot(db)
    }

    pub fn ingot_view(self, db: &'db dyn HirDb) -> super::IngotView<'db> {
        self.top_mod(db).ingot_view(db)
    }
}
