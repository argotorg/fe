use super::{Body, GenericArg, IdentId, Partial, PathId};
use crate::HirDb;

/// The root of a lowered type. A captured name is written syntax. A hole
/// supplying a type value is a splice. A code fragment keeps its root's form.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum TypeSource<'db> {
    Written(TypeId<'db>),
    Spliced(TypeId<'db>),
}

impl<'db> TypeSource<'db> {
    pub(crate) fn ty(self) -> TypeId<'db> {
        match self {
            Self::Written(ty) | Self::Spliced(ty) => ty,
        }
    }
}

#[salsa::interned]
#[derive(Debug)]
pub struct TypeId<'db> {
    pub data: TypeKind<'db>,
}

impl<'db> TypeId<'db> {
    pub fn as_path(self, db: &'db dyn HirDb) -> Option<PathId<'db>> {
        match self.data(db) {
            TypeKind::Path(path) => path.to_opt(),
            _ => None,
        }
    }

    /// The type under a parameter's outer mode: `T` for `mut T`, `ref T`
    /// and `own T`.
    pub fn without_mode(self, db: &'db dyn HirDb) -> Partial<Self> {
        match self.data(db) {
            TypeKind::Mode(_, inner) => *inner,
            _ => Partial::Present(self),
        }
    }

    /// Whether the type mentions `mut?` anywhere.
    pub fn mentions_maybe_mut(self, db: &dyn HirDb) -> bool {
        let mentions =
            |ty: &Partial<TypeId>| ty.to_opt().is_some_and(|ty| ty.mentions_maybe_mut(db));
        match self.data(db) {
            TypeKind::Mode(TypeMode::MaybeMut, _) => true,
            TypeKind::Mode(_, inner) | TypeKind::Ptr(inner) | TypeKind::Array(inner, _) => {
                mentions(inner)
            }
            TypeKind::Tuple(elems) => elems.data(db).iter().any(mentions),
            TypeKind::Path(path) => path.to_opt().is_some_and(|path| {
                (0..path.len(db)).any(|idx| {
                    path.segment(db, idx).is_some_and(|segment| {
                        segment
                            .generic_args(db)
                            .data(db)
                            .iter()
                            .any(|arg| match arg {
                                GenericArg::Type(arg) => mentions(&arg.ty),
                                GenericArg::AssocType(arg) => mentions(&arg.ty),
                                GenericArg::Const(_)
                                | GenericArg::Mode(_)
                                | GenericArg::Infer
                                | GenericArg::Kind(_) => false,
                            })
                    })
                })
            }),
            TypeKind::Never | TypeKind::TraitFamily(_) | TypeKind::Expr(..) => false,
        }
    }

    pub fn is_self_ty(self, db: &dyn HirDb) -> bool {
        match self.data(db) {
            TypeKind::Path(path) => {
                (|| Some(path.to_opt()?.as_ident(db)?.data(db) == "Self"))().unwrap_or(false)
            }
            TypeKind::Mode(_, inner) => inner.to_opt().is_some_and(|ty| ty.is_self_ty(db)),
            _ => false,
        }
    }

    pub fn fallback_self_ty(db: &'db dyn HirDb) -> Self {
        Self::new(
            db,
            TypeKind::Path(Partial::Present(PathId::from_ident(
                db,
                IdentId::make_self_ty(db),
            ))),
        )
    }

    pub fn pretty_print(self, db: &'db dyn HirDb) -> String {
        let print_ty = |t: &Partial<TypeId>| {
            t.to_opt()
                .map_or("<missing>".into(), |t| t.pretty_print(db))
        };

        match self.data(db) {
            TypeKind::Ptr(t) => format!("*{}", print_ty(t)),
            TypeKind::Mode(mode, t) => format!("{} {}", mode.keyword(), print_ty(t)),
            TypeKind::Path(p) => p
                .to_opt()
                .map_or_else(|| "<missing>".into(), |p| p.pretty_print(db)),
            TypeKind::Tuple(tup) => {
                let elems = tup
                    .data(db)
                    .iter()
                    .map(print_ty)
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("({elems})")
            }
            TypeKind::Array(t, len_body) => {
                let elem_ty = print_ty(t);
                let len_str = len_body.to_opt().map_or_else(
                    || "<missing>".into(),
                    |body| {
                        use crate::hir_def::{Expr, LitKind};
                        // Try to get the body expression and print it
                        let expr_id = body.expr(db);
                        match body.exprs(db).get(expr_id).and_then(|e| e.clone().to_opt()) {
                            Some(Expr::Lit(LitKind::Int(int_id))) => int_id.data(db).to_string(),
                            _ => "<expr>".into(),
                        }
                    },
                );
                format!("[{elem_ty}; {len_str}]")
            }
            TypeKind::Never => "!".into(),
            TypeKind::Expr(..) => "<type expr>".into(),
            TypeKind::TraitFamily(reference) => reference.to_opt().map_or_else(
                || "<missing>".into(),
                |reference| format!("trait {}", reference.pretty_print(db)),
            ),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TypeMode {
    Mut,
    /// `mut?`: the item's mode, `ref` or `mut` by its use.
    MaybeMut,
    Ref,
    Own,
}

impl TypeMode {
    pub fn keyword(self) -> &'static str {
        match self {
            TypeMode::Mut => "mut",
            TypeMode::MaybeMut => "mut?",
            TypeMode::Ref => "ref",
            TypeMode::Own => "own",
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, salsa::SalsaValue)]
pub enum TypeKind<'db> {
    Ptr(Partial<TypeId<'db>>),
    Mode(TypeMode, Partial<TypeId<'db>>),
    Path(Partial<PathId<'db>>),
    TraitFamily(Partial<super::TraitRefId<'db>>),
    Tuple(TupleTypeId<'db>),
    /// The first `TypeId` is the element type, the second `Body` is the length.
    Array(Partial<TypeId<'db>>, Partial<Body<'db>>),
    /// A compile-time expression producing a `Type` value, with optional
    /// trailing generic arguments (e.g., `Tree(u256, 3)`, `if BIG { u256 } else { u64 }`,
    /// or `rpow(Pair, 2)<u32>`).
    Expr(Partial<Body<'db>>, super::GenericArgListId<'db>),
    Never,
}

#[salsa::interned]
#[derive(Debug)]
pub struct TupleTypeId<'db> {
    pub data: Vec<Partial<TypeId<'db>>>,
}

impl<'db> TupleTypeId<'db> {
    pub fn to_ty(self, db: &'db dyn HirDb) -> TypeId<'db> {
        TypeId::new(db, TypeKind::Tuple(self))
    }

    pub fn len(self, db: &dyn HirDb) -> usize {
        self.data(db).len()
    }
}
