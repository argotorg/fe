//! The plans the `Prepared` stage reads (see `Stage`). No semantic context or
//! proof authority lives here: source identity uses existing file URLs and
//! authored syntax ranges.

use parser::TextRange;
use rustc_hash::FxHashMap;
use salsa::{Durability, Setter};
use url::Url;

use crate::{InputDb, file::File, ingot::Stage, stdlib::is_embedded_builtin};

/// One authored lexical provider operand. Ranges belong to unchanged source
/// text in a preparation transaction; semantic IDs never cross database views.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct ScopedDeriveOpeningKey {
    pub file: Url,
    pub binding_range: TextRange,
}

/// An exact authored trait declaration, never a path to resolve by spelling.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct FrozenTraitRef {
    pub file: Url,
    pub range: TextRange,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum ScopedDeriveMode {
    Ref,
    Mut,
}

/// Candidate availability requested by the ordinary evidence engine. Provider
/// identity is retained by the checked opening in the current database view.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct ScopedDeriveDemand {
    pub mode: ScopedDeriveMode,
    pub opening: ScopedDeriveOpeningKey,
    pub trait_ref: FrozenTraitRef,
    /// The non-subject arguments of the goal in declaration order.
    pub trait_args: Vec<FrozenGenericArg>,
    pub target: FrozenRecordRef,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum FrozenScalar {
    Bool(bool),
    Int {
        negative: bool,
        bytes: Vec<u8>,
        primitive: String,
    },
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct FrozenFunctionTemplate {
    pub target_file: Url,
    pub quote_range: TextRange,
    pub producer_module: Option<TextRange>,
    pub producer_block: Option<TextRange>,
    pub holes: Vec<FrozenScalar>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum FrozenCodeKind {
    Item,
    Expr,
    Pat,
    Arm,
    Where,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum FrozenRecordOwnerKind {
    Struct,
    Enum,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct FrozenRecordRef {
    pub owner_kind: FrozenRecordOwnerKind,
    pub target_file: Url,
    pub target_range: TextRange,
    pub variant_index: Option<usize>,
    /// The record's actual arguments, or `None` for the record over its own
    /// parameters, which a generated item then declares.
    pub args: Option<Vec<FrozenGenericArg>>,
}

/// An authored type declaration, by its file and syntax range.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct FrozenDeclRef {
    pub file: Url,
    pub range: TextRange,
}

/// A type of the authored view by declaration identity: the actual type and
/// constant arguments of a reflected record or field, ground except for the
/// parameters of the request's own header, rebound by the same declarations
/// in the output view.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum FrozenTy {
    /// An authored struct or enum applied to its arguments.
    Declared {
        decl: FrozenDeclRef,
        args: Vec<FrozenGenericArg>,
    },
    /// A builtin type by its name, such as `u8` or `String`, applied to its
    /// arguments.
    Primitive {
        name: String,
        args: Vec<FrozenGenericArg>,
    },
    Tuple(Vec<FrozenTy>),
    Array {
        elem: Box<FrozenTy>,
        len: FrozenConst,
    },
    Ptr(Box<FrozenTy>),
    Never,
    /// A type parameter of the request's own authored header, by position.
    HeaderParam(usize),
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum FrozenGenericArg {
    Type(FrozenTy),
    Const(FrozenConst),
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum FrozenConst {
    Value(FrozenScalar),
    /// A const parameter of the request's own authored header, by position.
    HeaderParam(usize),
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct FrozenFieldRef {
    pub record: FrozenRecordRef,
    pub index: usize,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum FrozenHoleValue {
    Scalar(FrozenScalar),
    Record(FrozenRecordRef),
    Field(FrozenFieldRef),
    /// A field's declared type, over the record's own parameters.
    FieldType(FrozenFieldRef),
    /// Ordered field types as written on a record over its own parameters.
    FieldTypes {
        record: FrozenRecordRef,
        count: usize,
    },
    /// A ground type: the instantiated type of a field of a record with
    /// actual arguments.
    Type(FrozenTy),
    Code(FrozenCode),
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum FrozenCode {
    Template {
        kind: FrozenCodeKind,
        quote_file: Url,
        quote_range: TextRange,
        producer_module: Option<TextRange>,
        producer_block: Option<TextRange>,
        holes: Vec<FrozenHoleValue>,
    },
    Empty {
        kind: FrozenCodeKind,
    },
    VariantBinders {
        record: FrozenRecordRef,
        group: usize,
    },
    VariantBinderField {
        record: FrozenRecordRef,
        group: usize,
        field_index: usize,
    },
    /// A value of `record`, a struct or a selected variant, built from one
    /// initializer per field in declaration order. Lowering writes the
    /// record's own constructor: `R { .. }`, `R(..)`, `E::V { .. }`,
    /// `E::V(..)` or `E::V`.
    Construct {
        record: FrozenRecordRef,
        fields: Vec<FrozenCode>,
    },
    /// An ordered, unit-valued block of checked expressions.
    FieldStatements {
        fields: Vec<FrozenCode>,
    },
}

/// A checked scoped output binds one lexical opening and ground goal to a
/// compiler-private named implementation in this immutable output view.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct FrozenScopedImpl {
    pub demand: ScopedDeriveDemand,
    pub selection_name: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct FrozenGenerationRequest {
    pub target_file: Url,
    pub scoped_impl: Option<FrozenScopedImpl>,
    /// Authored derive header receiving this generated method.
    pub request_impl: Option<TextRange>,
    /// The slot of a short form (`#[abi]`, `#[error]`) whose attribute is at
    /// `request_impl`; `None` for a written header.
    pub request_slot: Option<u8>,
    pub code: FrozenCode,
}

/// The plans of generation, by the file they target.
///
/// The plans that target the embedded `core` and `std` files are kept apart
/// from the others, at high durability, so that a change to the user's plans
/// leaves every query that reads only the builtins verified without walking
/// its dependencies. A plan belongs in the field of its target file's kind;
/// `set_plans` places each one.
#[salsa::input]
#[derive(Debug)]
pub struct GenerationInputs {
    #[returns(ref)]
    pub builtin_functions: Vec<FrozenFunctionTemplate>,
    #[returns(ref)]
    pub builtin_requests: Vec<FrozenGenerationRequest>,
    #[returns(ref)]
    pub functions: Vec<FrozenFunctionTemplate>,
    #[returns(ref)]
    pub requests: Vec<FrozenGenerationRequest>,
}

impl GenerationInputs {
    /// Inputs without plans.
    pub fn empty(db: &dyn InputDb) -> Self {
        GenerationInputs::builder(vec![], vec![], vec![], vec![])
            .builtin_functions_durability(Durability::HIGH)
            .builtin_requests_durability(Durability::HIGH)
            .new(db)
    }

    /// Replaces the plans of the requests by the file kind they target. Each
    /// field is only written when it changes, so the queries that do not read
    /// a changed field keep their memos; writing a high-durability input
    /// invalidates every query.
    pub fn set_requests_by_target(
        self,
        db: &mut dyn InputDb,
        requests: &[FrozenGenerationRequest],
    ) {
        let (builtin, other): (Vec<_>, Vec<_>) = requests
            .iter()
            .cloned()
            .partition(|plan| is_embedded_builtin(&plan.target_file));
        if *self.builtin_requests(db) != builtin {
            self.set_builtin_requests(db)
                .with_durability(Durability::HIGH)
                .to(builtin);
        }
        if *self.requests(db) != other {
            self.set_requests(db).to(other);
        }
    }

    /// Whether there are no plans.
    pub fn is_empty(self, db: &dyn InputDb) -> bool {
        self.is_empty_for(db, true) && self.is_empty_for(db, false)
    }

    /// The number of request plans.
    pub fn request_count(self, db: &dyn InputDb) -> usize {
        self.builtin_requests(db).len() + self.requests(db).len()
    }

    /// Whether no plan targets the builtin libraries (`builtin`) or any other
    /// file.
    pub fn is_empty_for(self, db: &dyn InputDb, builtin: bool) -> bool {
        if builtin {
            self.builtin_functions(db).is_empty() && self.builtin_requests(db).is_empty()
        } else {
            self.functions(db).is_empty() && self.requests(db).is_empty()
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct FileGeneration {
    pub functions: Vec<FrozenFunctionTemplate>,
    pub items: Vec<FrozenGenerationRequest>,
    /// The output of each written header, by the range of the header.
    pub members: FxHashMap<TextRange, FrozenGenerationRequest>,
    /// The output of each short form (`#[abi]`, `#[error]`), by the range of its
    /// attribute and its slot.
    pub slots: FxHashMap<(TextRange, u8), FrozenGenerationRequest>,
}

fn collect_by_file(
    functions: &[FrozenFunctionTemplate],
    requests: &[FrozenGenerationRequest],
) -> FxHashMap<Url, FileGeneration> {
    let mut files = FxHashMap::<Url, FileGeneration>::default();
    for plan in functions {
        files
            .entry(plan.target_file.clone())
            .or_default()
            .functions
            .push(plan.clone());
    }
    for plan in requests {
        let output = files.entry(plan.target_file.clone()).or_default();
        match (plan.request_impl, plan.request_slot) {
            (Some(range), Some(slot)) => {
                output
                    .slots
                    .entry((range, slot))
                    .or_insert_with(|| plan.clone());
            }
            (Some(range), None) => {
                output.members.entry(range).or_insert_with(|| plan.clone());
            }
            (None, _) => output.items.push(plan.clone()),
        }
    }
    files
}

#[salsa::tracked(returns(ref))]
fn generation_by_file(
    db: &dyn InputDb,
    inputs: GenerationInputs,
) -> FxHashMap<Url, FileGeneration> {
    collect_by_file(inputs.functions(db), inputs.requests(db))
}

#[salsa::tracked(returns(ref))]
fn builtin_generation_by_file(
    db: &dyn InputDb,
    inputs: GenerationInputs,
) -> FxHashMap<Url, FileGeneration> {
    collect_by_file(inputs.builtin_functions(db), inputs.builtin_requests(db))
}

/// The plans a file of `url` reads: a builtin file reads only the
/// high-durability plans.
fn plans_by_file<'db>(db: &'db dyn InputDb, url: &Url) -> &'db FxHashMap<Url, FileGeneration> {
    let inputs = db.generation_inputs();
    if is_embedded_builtin(url) {
        builtin_generation_by_file(db, inputs)
    } else {
        generation_by_file(db, inputs)
    }
}

/// Backdate an unchanged file's output when another file is prepared. A
/// builtin file reads only the high-durability plans.
#[salsa::tracked(returns(ref))]
pub(crate) fn file_generation(db: &dyn InputDb, file: File) -> Option<FileGeneration> {
    let url = file.url(db)?;
    plans_by_file(db, &url).get(&url).cloned()
}

/// What a file's generation adds to its module graph: module-level functions
/// and items. The members of a derive header are not among them, so that a
/// change to a header's output leaves this value, and the lowering of the
/// module, as they were.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct ModuleGeneration {
    pub functions: Vec<FrozenFunctionTemplate>,
    pub items: Vec<FrozenGenerationRequest>,
}

/// The module-level part of a file's generation, `None` when it has none.
#[salsa::tracked(returns(ref))]
pub(crate) fn file_module_generation(db: &dyn InputDb, file: File) -> Option<ModuleGeneration> {
    let url = file.url(db)?;
    let generation = plans_by_file(db, &url).get(&url)?;
    (!generation.functions.is_empty() || !generation.items.is_empty()).then(|| ModuleGeneration {
        functions: generation.functions.clone(),
        items: generation.items.clone(),
    })
}

/// The plans a module of `stage` reads. The `ProviderInput` stage reads none:
/// a provider runs against authored text only. This is the one place a plan
/// enters the analysis of a module.
pub fn plans_for(db: &dyn InputDb, file: File, stage: Stage) -> Option<&FileGeneration> {
    match stage {
        Stage::ProviderInput => None,
        Stage::Prepared => file_generation(db, file).as_ref(),
    }
}

/// The module-level plans a module of `stage` reads; see [`plans_for`].
pub fn module_generation_for(
    db: &dyn InputDb,
    file: File,
    stage: Stage,
) -> Option<&ModuleGeneration> {
    match stage {
        Stage::ProviderInput => None,
        Stage::Prepared => file_module_generation(db, file).as_ref(),
    }
}

#[cfg(test)]
mod tests {
    use salsa::Setter;

    use super::*;
    use crate::define_input_db;

    define_input_db!(TestDatabase);

    #[test]
    fn file_generation_tracks_removal_and_distinguishes_equal_ranges() {
        let mut db = TestDatabase::default();
        let first_url = Url::parse("file:///first.fe").unwrap();
        let second_url = Url::parse("file:///second.fe").unwrap();
        let workspace = db.workspace();
        let first = workspace.touch(&mut db, first_url.clone(), None);
        let second = workspace.touch(&mut db, second_url.clone(), None);
        let range = TextRange::empty(1.into());
        let plan = |target_file, request_impl, kind| FrozenGenerationRequest {
            target_file,
            scoped_impl: None,
            request_impl,
            request_slot: None,
            code: FrozenCode::Empty { kind },
        };
        let first_members = plan(first_url, Some(range), FrozenCodeKind::Item);
        let second_members = plan(second_url.clone(), Some(range), FrozenCodeKind::Expr);
        let second_item = plan(second_url, None, FrozenCodeKind::Item);
        let inputs = db.generation_inputs();
        inputs.set_requests(&mut db).to(vec![
            first_members.clone(),
            second_members.clone(),
            second_item.clone(),
        ]);

        assert_eq!(
            file_generation(&db, first).as_ref().unwrap().members[&range],
            first_members
        );
        let output = file_generation(&db, second).as_ref().unwrap();
        assert_eq!(output.members[&range], second_members);
        assert_eq!(output.items, [second_item]);

        inputs.set_requests(&mut db).to(vec![first_members.clone()]);
        assert!(file_generation(&db, second).is_none());
        assert_eq!(
            file_generation(&db, first).as_ref().unwrap().members[&range],
            first_members
        );
    }

    #[test]
    fn a_short_form_is_filed_by_slot_and_is_not_a_written_header() {
        let mut db = TestDatabase::default();
        let url = Url::parse("file:///short.fe").unwrap();
        let file = db.workspace().touch(&mut db, url.clone(), None);
        let range = TextRange::empty(1.into());
        let plan = |request_slot, kind| FrozenGenerationRequest {
            target_file: url.clone(),
            scoped_impl: None,
            request_impl: Some(range),
            request_slot,
            code: FrozenCode::Empty { kind },
        };
        let header = plan(None, FrozenCodeKind::Item);
        let first = plan(Some(0), FrozenCodeKind::Expr);
        let second = plan(Some(1), FrozenCodeKind::Pat);
        db.generation_inputs().set_requests(&mut db).to(vec![
            first.clone(),
            second.clone(),
            header.clone(),
        ]);

        let output = file_generation(&db, file).as_ref().unwrap();
        assert_eq!(output.members[&range], header);
        assert_eq!(output.slots[&(range, 0)], first);
        assert_eq!(output.slots[&(range, 1)], second);
        assert!(output.items.is_empty());
    }

    #[test]
    fn builtin_plans_are_kept_apart_and_still_reach_their_file() {
        let mut db = TestDatabase::default();
        let builtin_url = Url::parse("builtin-core:/src/lib.fe").unwrap();
        let user_url = Url::parse("file:///user.fe").unwrap();
        let workspace = db.workspace();
        let builtin = workspace.touch(&mut db, builtin_url.clone(), None);
        let user = workspace.touch(&mut db, user_url.clone(), None);
        let plan = |target_file| FrozenGenerationRequest {
            target_file,
            request_impl: None,
            request_slot: None,
            scoped_impl: None,
            code: FrozenCode::Empty {
                kind: FrozenCodeKind::Item,
            },
        };
        let (builtin_plan, user_plan) = (plan(builtin_url), plan(user_url));
        let inputs = db.generation_inputs();
        assert!(inputs.is_empty(&db));
        inputs.set_requests_by_target(&mut db, &[builtin_plan.clone(), user_plan.clone()]);

        assert_eq!(
            inputs.builtin_requests(&db),
            std::slice::from_ref(&builtin_plan)
        );
        assert_eq!(inputs.requests(&db), std::slice::from_ref(&user_plan));
        assert_eq!(inputs.request_count(&db), 2);
        assert_eq!(
            file_generation(&db, builtin).as_ref().unwrap().items,
            std::slice::from_ref(&builtin_plan)
        );
        assert_eq!(
            file_generation(&db, user).as_ref().unwrap().items,
            [user_plan]
        );

        inputs.set_requests_by_target(&mut db, std::slice::from_ref(&builtin_plan));
        assert!(inputs.is_empty_for(&db, false));
        assert!(!inputs.is_empty_for(&db, true));
        assert!(file_generation(&db, user).is_none());
        assert_eq!(
            file_generation(&db, builtin).as_ref().unwrap().items,
            [builtin_plan]
        );
    }
}
