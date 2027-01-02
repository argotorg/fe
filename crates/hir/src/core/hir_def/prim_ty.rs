use salsa::SalsaValue;

use super::IdentId;
use crate::HirDb;

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash, SalsaValue)]
pub enum PrimTy {
    Bool,
    Int(IntTy),
    Uint(UintTy),
    String,
    Type,
    // Structural heads are bound directly by quotation, never by name.
    Tuple(usize),
    Array,
    Ptr,
}

impl PrimTy {
    pub fn name(self, db: &dyn HirDb) -> IdentId<'_> {
        IdentId::new(db, self.as_str())
    }

    /// The builtin type named `name`, matched without interning every
    /// builtin name.
    pub fn from_name(db: &dyn HirDb, name: IdentId<'_>) -> Option<Self> {
        let name = name.data(db);
        Self::all_types()
            .iter()
            .copied()
            .find(|prim| prim.as_str() == name)
    }

    fn as_str(self) -> &'static str {
        match self {
            PrimTy::Bool => "bool",
            PrimTy::Int(IntTy::I8) => "i8",
            PrimTy::Int(IntTy::I16) => "i16",
            PrimTy::Int(IntTy::I32) => "i32",
            PrimTy::Int(IntTy::I64) => "i64",
            PrimTy::Int(IntTy::I128) => "i128",
            PrimTy::Int(IntTy::I256) => "i256",
            PrimTy::Int(IntTy::Isize) => "isize",
            PrimTy::Uint(UintTy::U8) => "u8",
            PrimTy::Uint(UintTy::U16) => "u16",
            PrimTy::Uint(UintTy::U32) => "u32",
            PrimTy::Uint(UintTy::U64) => "u64",
            PrimTy::Uint(UintTy::U128) => "u128",
            PrimTy::Uint(UintTy::U256) => "u256",
            PrimTy::Uint(UintTy::Usize) => "usize",
            PrimTy::String => "String",
            PrimTy::Type => "Type",
            PrimTy::Tuple(_) => "tuple",
            PrimTy::Array => "array",
            PrimTy::Ptr => "ptr",
        }
    }

    pub fn all_types() -> &'static [PrimTy] {
        &[
            PrimTy::Bool,
            PrimTy::Int(IntTy::I8),
            PrimTy::Int(IntTy::I16),
            PrimTy::Int(IntTy::I32),
            PrimTy::Int(IntTy::I64),
            PrimTy::Int(IntTy::I128),
            PrimTy::Int(IntTy::I256),
            PrimTy::Int(IntTy::Isize),
            PrimTy::Uint(UintTy::U8),
            PrimTy::Uint(UintTy::U16),
            PrimTy::Uint(UintTy::U32),
            PrimTy::Uint(UintTy::U64),
            PrimTy::Uint(UintTy::U128),
            PrimTy::Uint(UintTy::U256),
            PrimTy::Uint(UintTy::Usize),
            PrimTy::String,
            PrimTy::Type,
        ]
    }
}

use common::generation::FrozenPrimitive;
pub use common::generation::{IntTy, UintTy};

impl From<FrozenPrimitive> for PrimTy {
    fn from(value: FrozenPrimitive) -> Self {
        match value {
            FrozenPrimitive::Int(int) => Self::Int(int),
            FrozenPrimitive::Uint(uint) => Self::Uint(uint),
            FrozenPrimitive::Bool => Self::Bool,
            FrozenPrimitive::String => Self::String,
            FrozenPrimitive::Tuple(n) => Self::Tuple(n),
            FrozenPrimitive::Array => Self::Array,
            FrozenPrimitive::Ptr => Self::Ptr,
        }
    }
}
