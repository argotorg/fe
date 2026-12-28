use super::{AuthoredScope, GenericArgListId, IdentId, QuotedPathOrigin, TraitRefId, TypeId};
use crate::{HirDb, hir_def::Partial};

#[salsa::interned(constructor = intern)]
#[derive(Debug)]
pub struct PathId<'db> {
    #[returns(copy)]
    pub kind: PathKind<'db>,
    #[returns(copy)]
    pub parent: Option<PathId<'db>>,
    #[returns(copy)]
    pub(crate) local_quote_origin: Option<QuotedPathOrigin<'db>>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum BoundTarget<'db> {
    Authored(AuthoredScope<'db>),
    Primitive(super::prim_ty::PrimTy),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum PathKind<'db> {
    Ident {
        ident: Partial<IdentId<'db>>,
        generic_args: GenericArgListId<'db>,
    },
    /// A direct declaration or header-parameter reference lowered from `FrozenTy` /
    /// `FrozenDeclRef` (bypasses consumer-scope name lookup).
    BoundItem {
        item: BoundTarget<'db>,
        /// The supplied arguments are the captured constructor's exact
        /// prefix. No new application was written at the splice site.
        exact_constructor: bool,
        generic_args: GenericArgListId<'db>,
        display: IdentId<'db>,
    },
    QualifiedType {
        type_: TypeId<'db>,
        trait_: TraitRefId<'db>,
    },
    Type(TypeId<'db>),
}

impl<'db> PathId<'db> {
    pub fn new(db: &'db dyn HirDb, kind: PathKind<'db>, parent: Option<Self>) -> Self {
        Self::intern(db, kind, parent, None)
    }

    pub fn new_quoted(
        db: &'db dyn HirDb,
        kind: PathKind<'db>,
        parent: Option<Self>,
        origin: Option<QuotedPathOrigin<'db>>,
    ) -> Self {
        Self::intern(db, kind, parent, origin)
    }

    pub fn bound_primitive(
        db: &'db dyn HirDb,
        primitive: common::generation::FrozenPrimitive,
        generic_args: GenericArgListId<'db>,
    ) -> Self {
        let prim = super::prim_ty::PrimTy::from(primitive);
        Self::new(
            db,
            PathKind::BoundItem {
                item: BoundTarget::Primitive(prim),
                exact_constructor: false,
                generic_args,
                display: prim.name(db),
            },
            None,
        )
    }

    pub fn bound_item(
        db: &'db dyn HirDb,
        item: AuthoredScope<'db>,
        generic_args: GenericArgListId<'db>,
        display: IdentId<'db>,
    ) -> Self {
        Self::intern(
            db,
            PathKind::BoundItem {
                item: BoundTarget::Authored(item),
                exact_constructor: false,
                generic_args,
                display,
            },
            None,
            None,
        )
    }

    pub fn root_quote_origin(self, db: &'db dyn HirDb) -> Option<QuotedPathOrigin<'db>> {
        if let Some(parent) = self.parent(db) {
            parent.root_quote_origin(db)
        } else {
            self.local_quote_origin(db)
        }
    }
    pub fn from_str(db: &'db dyn HirDb, s: &str) -> Self {
        Self::from_ident(db, IdentId::new(db, s.to_string()))
    }

    pub fn from_ident(db: &'db dyn HirDb, ident: IdentId<'db>) -> Self {
        Self::new(
            db,
            PathKind::Ident {
                ident: Partial::Present(ident),
                generic_args: GenericArgListId::none(db),
            },
            None,
        )
    }

    pub fn from_segments(db: &'db dyn HirDb, segments: &[&str]) -> Self {
        debug_assert!(!segments.is_empty());
        let mut segs = segments.iter();
        let mut path = PathId::from_ident(db, IdentId::new(db, segs.next().unwrap().to_string()));
        for s in segs {
            path = path.push_ident(db, IdentId::new(db, s.to_string()));
        }
        path
    }

    pub fn self_ty(db: &'db dyn HirDb, args: GenericArgListId<'db>) -> Self {
        Self::new(
            db,
            PathKind::Ident {
                ident: Partial::Present(IdentId::make_self_ty(db)),
                generic_args: args,
            },
            None,
        )
    }

    pub fn len(self, db: &dyn HirDb) -> usize {
        if let Some(parent) = self.parent(db) {
            parent.len(db) + 1
        } else {
            1
        }
    }

    pub fn segment_index(self, db: &dyn HirDb) -> usize {
        self.len(db) - 1
    }

    pub fn segment(self, db: &'db dyn HirDb, idx: usize) -> Option<PathId<'db>> {
        if idx == self.segment_index(db) {
            Some(self)
        } else {
            self.parent(db).and_then(|p| p.segment(db, idx))
        }
    }

    pub fn root_ident(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        if let Some(parent) = self.parent(db) {
            parent.root_ident(db)
        } else {
            match self.kind(db) {
                PathKind::Ident { ident, .. } => ident.to_opt(),
                PathKind::BoundItem { display, .. } => Some(display),
                PathKind::QualifiedType { .. } | PathKind::Type(_) => None,
            }
        }
    }

    pub fn as_ident(self, db: &'db dyn HirDb) -> Option<IdentId<'db>> {
        if self.parent(db).is_none() {
            match self.kind(db) {
                PathKind::Ident {
                    ident,
                    generic_args,
                } if generic_args.is_empty(db) => ident.to_opt(),
                _ => None,
            }
        } else {
            None
        }
    }

    pub fn is_bare_ident(self, db: &dyn HirDb) -> bool {
        self.as_ident(db).is_some()
    }

    pub fn is_self_ty(self, db: &dyn HirDb) -> bool {
        if self.parent(db).is_none() {
            match self.kind(db) {
                PathKind::Ident { ident, .. } if ident.is_present() => {
                    ident.unwrap().is_self_ty(db)
                }
                _ => false,
            }
        } else {
            false
        }
    }

    pub fn replace_root(
        self,
        from: IdentId<'db>,
        to: IdentId<'db>,
        db: &'db dyn HirDb,
    ) -> PathId<'db> {
        if let Some(parent) = self.parent(db) {
            parent.replace_root(from, to, db).push(db, self.kind(db))
        } else {
            let kind = match self.kind(db) {
                PathKind::Ident {
                    ident,
                    generic_args,
                } if ident == from => PathKind::Ident {
                    ident: Partial::Present(to),
                    generic_args,
                },
                kind => kind,
            };
            PathId::intern(db, kind, None, self.local_quote_origin(db))
        }
    }

    pub fn is_core_lib_path(self, db: &'db dyn HirDb) -> bool {
        match self.parent(db) {
            Some(parent) => parent.is_core_lib_path(db),
            None => self
                .as_ident(db)
                .map(|id| id.data(db) == "core")
                .unwrap_or_default(),
        }
    }

    pub fn push(self, db: &'db dyn HirDb, kind: PathKind<'db>) -> Self {
        Self::new(db, kind, Some(self))
    }

    pub fn push_str(self, db: &'db dyn HirDb, s: &str) -> Self {
        self.push_ident(db, IdentId::new(db, s.to_string()))
    }

    pub fn push_ident(self, db: &'db dyn HirDb, ident: IdentId<'db>) -> Self {
        self.push(
            db,
            PathKind::Ident {
                ident: Partial::Present(ident),
                generic_args: GenericArgListId::none(db),
            },
        )
    }

    pub fn push_str_args(
        self,
        db: &'db dyn HirDb,
        s: &str,
        generic_args: GenericArgListId<'db>,
    ) -> Self {
        self.push_ident_args(db, IdentId::new(db, s.to_string()), generic_args)
    }

    pub fn push_ident_args(
        self,
        db: &'db dyn HirDb,
        ident: IdentId<'db>,
        generic_args: GenericArgListId<'db>,
    ) -> Self {
        self.push(
            db,
            PathKind::Ident {
                ident: Partial::Present(ident),
                generic_args,
            },
        )
    }

    pub fn ident(self, db: &'db dyn HirDb) -> Partial<IdentId<'db>> {
        match self.kind(db) {
            PathKind::Ident { ident, .. } => ident,
            PathKind::BoundItem { display, .. } => Partial::Present(display),
            PathKind::QualifiedType { .. } | PathKind::Type(_) => Partial::Absent,
        }
    }

    pub fn generic_args(self, db: &'db dyn HirDb) -> GenericArgListId<'db> {
        match self.kind(db) {
            PathKind::Ident { generic_args, .. } | PathKind::BoundItem { generic_args, .. } => {
                generic_args
            }
            PathKind::QualifiedType { .. } | PathKind::Type(_) => GenericArgListId::none(db),
        }
    }

    pub fn strip_generic_args(self, db: &'db dyn HirDb) -> PathId<'db> {
        let parent = self.parent(db).map(|p| p.strip_generic_args(db));
        let kind = match self.kind(db) {
            PathKind::Ident { ident, .. } => PathKind::Ident {
                ident,
                generic_args: GenericArgListId::none(db),
            },
            PathKind::BoundItem {
                item,
                display,
                exact_constructor,
                ..
            } => PathKind::BoundItem {
                item,
                exact_constructor,
                generic_args: GenericArgListId::none(db),
                display,
            },
            kind @ (PathKind::QualifiedType { .. } | PathKind::Type(_)) => kind,
        };
        PathId::intern(db, kind, parent, self.local_quote_origin(db))
    }

    pub fn pretty_print(self, db: &dyn HirDb) -> String {
        fn space_adjacent_angles(s: &str) -> String {
            let mut out = String::with_capacity(s.len());
            let mut prev: Option<char> = None;
            for ch in s.chars() {
                if matches!((prev, ch), (Some('<'), '<') | (Some('>'), '>')) {
                    out.push(' ');
                }
                out.push(ch);
                prev = Some(ch);
            }
            out
        }

        let this = match self.kind(db) {
            PathKind::Ident {
                ident,
                generic_args,
            } => {
                format!(
                    "{}{}",
                    ident.to_opt().map_or("_", |id| id.data(db)),
                    generic_args.pretty_print(db)
                )
            }
            PathKind::BoundItem {
                display,
                generic_args,
                ..
            } => {
                format!("{}{}", display.data(db), generic_args.pretty_print(db))
            }
            PathKind::QualifiedType { type_, trait_ } => {
                format!(
                    "<{} as {}>",
                    type_.pretty_print(db),
                    trait_.pretty_print(db)
                )
            }
            PathKind::Type(type_) => {
                let printed = type_.pretty_print(db);
                if matches!(type_.data(db), super::TypeKind::Expr(_, _))
                    && (printed.starts_with("if ") || printed.starts_with("match "))
                {
                    format!("({printed})")
                } else {
                    printed
                }
            }
        };

        if let Some(parent) = self.parent(db) {
            space_adjacent_angles(&(parent.pretty_print(db) + "::" + &this))
        } else {
            space_adjacent_angles(&this)
        }
    }
}
