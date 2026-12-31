//! Lexical destruction: each scope destroys the owners it holds where control
//! leaves it.
//!
//! A binding belongs to the block or arm that declares it, and a temporary to
//! the scope it is allocated in: the statement, the block tail, a condition
//! or an arm. A scope ends where its code falls through, or where `break`,
//! `continue`, `return`, `?` or a failed condition leaves it, or where a
//! projection's session resumes from a yield in it: one in a `yield`
//! statement's operand leaves the operand's scopes, any other every scope.
//! The value a scope ends with passes to the enclosing scope. A `Drop` is
//! placed for every owner at each such exit, and drop elaboration decides
//! what of the owner is still initialized there. A `with` block's scope
//! likewise keeps the providers it opens open to each exit with a `Hold`.
use cranelift_entity::EntityRef;

use super::{body::SmirLowerCtxt, elaborate::Hold};
use crate::analysis::{
    semantic::{
        SBlockId, SExpr, SLocalId, SOperand, SPlace, SStmtKind, STerminatorKind, SemOrigin,
        SemanticLocalRole, ValueProvenance, capability::semantics::holds_carrier,
    },
    ty::{
        drop_glue::{DestructorStatus, ty_destructor_status},
        ty_check::LocalBinding,
        ty_def::TyId,
    },
};
use crate::hir_def::{Partial, Pat, PatId, params::FuncParamMode};
use crate::projection::Projection;

pub(super) struct DropScope {
    id: u32,
    /// Whether bindings bound in the scope are its own, as a block's or an
    /// arm's are, or belong to an enclosing one, as a statement's do.
    bindings: bool,
    owners: Vec<SLocalId>,
    /// The carrier of the access held open until control leaves the scope:
    /// the projection result a `with` block's provider opened. Every owner
    /// of the scope is newer than it.
    held: Option<SLocalId>,
}

/// What leaving a scope does to one of its owners or held accesses.
enum Exit {
    Drop(SLocalId),
    Hold(SLocalId),
}

impl DropScope {
    /// Leaving the scope destroys its owners newest first, then ends the
    /// held access, which is older than all of them. `value` leaves with the
    /// path.
    fn exits(&self, value: Option<SLocalId>) -> Vec<Exit> {
        let drops = self
            .owners
            .iter()
            .rev()
            .filter(|owner| Some(**owner) != value);
        drops
            .map(|&owner| Exit::Drop(owner))
            .chain(self.held.map(Exit::Hold))
            .collect()
    }
}

impl<'db> SmirLowerCtxt<'_, 'db> {
    pub(super) fn push_drop_scope(&mut self, bindings: bool) {
        self.drop_scopes.push(DropScope {
            id: self.next_drop_scope,
            bindings,
            owners: Vec::new(),
            held: None,
        });
        self.next_drop_scope += 1;
    }

    /// Begins a `with` block's scope, which holds the access `carrier`
    /// carries, and what the later providers' expressions bind.
    pub(super) fn push_with_scope(&mut self, carrier: SLocalId) {
        debug_assert!(
            holds_carrier(self.db, self.locals[carrier.index()].ty),
            "a `with` scope holds a carrier"
        );
        self.push_drop_scope(true);
        self.drop_scopes
            .last_mut()
            .expect("a scope was pushed")
            .held = Some(carrier);
    }

    /// Ends the innermost scope; a path falling through it destroys its
    /// owners and holds what it holds. `value`, what the scope evaluates to,
    /// passes to the enclosing scope instead.
    pub(super) fn pop_drop_scope(&mut self, value: Option<SLocalId>) {
        let scope = self
            .drop_scopes
            .pop()
            .expect("lowering ends only the scopes it begins");
        if let Some(value) = value
            && scope.owners.contains(&value)
        {
            self.hold_in_innermost(value);
        }
        self.leave(scope.exits(value), SemOrigin::Synthetic);
    }

    /// Ends the innermost scope without destroying its owners, which the
    /// caller hands on.
    pub(super) fn take_drop_scope(&mut self) -> Vec<SLocalId> {
        self.drop_scopes
            .pop()
            .expect("lowering ends only the scopes it begins")
            .owners
    }

    /// Destroys the owners of the scopes from `depth` in, and holds what
    /// they hold, innermost first, for a path leaving them; `value` leaves
    /// with the path.
    pub(super) fn destroy_scopes_from(
        &mut self,
        depth: usize,
        value: Option<SLocalId>,
        origin: SemOrigin<'db>,
    ) {
        let exits = self.drop_scopes[depth..]
            .iter()
            .rev()
            .flat_map(|scope| scope.exits(value))
            .collect();
        self.leave(exits, origin);
    }

    /// Whether a binding of `pat` holds an access, which may borrow the
    /// statement's temporaries.
    pub(super) fn pattern_holds_access(&self, pat: PatId) -> bool {
        if let Some(binding) = self.typed_body.pat_binding(pat)
            && let Some(local) = self.binding_locals.get(&binding)
            && holds_carrier(self.db, self.locals[local.index()].ty)
        {
            return true;
        }
        match pat.data(self.db, self.body) {
            Partial::Present(Pat::Tuple(pats) | Pat::PathTuple(_, pats)) => {
                pats.iter().any(|pat| self.pattern_holds_access(*pat))
            }
            Partial::Present(Pat::Record(_, fields)) => fields
                .iter()
                .any(|field| self.pattern_holds_access(field.pat)),
            Partial::Present(Pat::Or(lhs, rhs)) => {
                self.pattern_holds_access(*lhs) || self.pattern_holds_access(*rhs)
            }
            _ => false,
        }
    }

    /// Allocates the locals of the bindings `pat` declares without a value,
    /// and holds the `var` ones in the block declaring them, in declaration
    /// order. An assignment in a nested scope then gives a binding its value
    /// without making that scope its owner; drop elaboration finds whether
    /// it has one at each exit. A `let` declared without a value can never
    /// be given one.
    pub(super) fn hold_declared(&mut self, pat: PatId) {
        if let Some(binding) = self.typed_body.pat_binding(pat) {
            let local = self.alloc_binding_local(binding);
            if binding.is_mut() {
                self.hold_defined(local);
            }
        }
        match pat.data(self.db, self.body) {
            Partial::Present(Pat::Tuple(pats) | Pat::PathTuple(_, pats)) => {
                for &pat in pats {
                    self.hold_declared(pat);
                }
            }
            Partial::Present(Pat::Record(_, fields)) => {
                for field in fields {
                    self.hold_declared(field.pat);
                }
            }
            Partial::Present(Pat::Or(lhs, rhs)) => {
                self.hold_declared(*lhs);
                self.hold_declared(*rhs);
            }
            _ => {}
        }
    }

    /// Hands what the innermost scope, a statement's, holds to the scope of
    /// the statement's bindings: they live as long as the bindings that may
    /// borrow them.
    pub(super) fn extend_temporaries(&mut self) {
        let owners = std::mem::take(
            &mut self
                .drop_scopes
                .last_mut()
                .expect("a statement has its scope")
                .owners,
        );
        if let Some(depth) = self.drop_scopes.iter().rposition(|scope| scope.bindings) {
            self.drop_scopes[depth].owners.extend(owners);
        }
    }

    /// The owners each scope holds so far.
    pub(super) fn held_counts(&self) -> Vec<usize> {
        self.drop_scopes
            .iter()
            .map(|scope| scope.owners.len())
            .collect()
    }

    /// Lowers `f` without the owners the scopes came to hold since `counts`:
    /// it lowers a path they are not defined on, as a `let`'s `else` lies
    /// outside the scope of the pattern's bindings.
    pub(super) fn without_held_since(&mut self, counts: &[usize], f: impl FnOnce(&mut Self)) {
        let held: Vec<_> = self
            .drop_scopes
            .iter_mut()
            .zip(counts)
            .map(|(scope, &count)| scope.owners.split_off(count))
            .collect();
        f(self);
        for (scope, owners) in self.drop_scopes.iter_mut().zip(held) {
            scope.owners.extend(owners);
        }
    }

    /// A block a failed condition takes on its way to `else_bb`, destroying
    /// `owners` and what the scope at `held` holds so far: the bindings and
    /// scrutinees of the conditions before it. A condition that diverged
    /// never fails, so it gets none.
    pub(super) fn condition_exit(
        &mut self,
        else_bb: SBlockId,
        held: Option<usize>,
        owners: &[SLocalId],
    ) -> SBlockId {
        let owners: Vec<_> = held
            .into_iter()
            .flat_map(|depth| self.drop_scopes[depth].owners.iter())
            .chain(owners)
            .copied()
            .collect();
        if owners.is_empty() || self.is_terminated(self.current) {
            return else_bb;
        }
        let current = self.current;
        let exit = self.new_block();
        // The caller's branch from `current`, which is live, leads here.
        self.mark_reached(exit);
        self.switch_to(exit);
        self.destroy(&owners);
        self.set_synthetic_terminator(exit, STerminatorKind::Goto(else_bb));
        self.switch_to(current);
        exit
    }

    /// A write of a value of type `ty` destroys what its place held, as part
    /// of the write. A raw pointer's pointee is written as it is: raw memory
    /// is outside the analysis.
    pub(super) fn drop_before_write(
        &mut self,
        origin: SemOrigin<'db>,
        place: &SPlace<'db>,
        ty: TyId<'db>,
    ) {
        if (self.needs_destroying(ty) || self.may_be_linear(ty))
            && !place
                .path
                .iter()
                .any(|projection| matches!(projection, Projection::Deref))
        {
            self.push_stmt(
                origin,
                SStmtKind::Drop {
                    place: place.clone(),
                },
            );
        }
    }

    fn destroy(&mut self, owners: &[SLocalId]) {
        for &owner in owners.iter().rev() {
            self.push_synthetic_stmt(SStmtKind::Drop {
                place: SPlace::new(owner),
            });
        }
    }

    /// Keeps what the scopes outside `depth` hold open at `position` of
    /// `block`, on a path that never leaves them.
    pub(super) fn hold_scopes(&mut self, depth: usize, block: SBlockId, position: usize) {
        let held = self.drop_scopes[..depth]
            .iter()
            .filter_map(|scope| scope.held);
        self.holds.extend(held.map(|local| Hold {
            block,
            position,
            local,
        }));
    }

    /// Destroys the owners and keeps the held accesses open to here, in the
    /// order `exits` gives, on a path that is still live.
    fn leave(&mut self, exits: Vec<Exit>, origin: SemOrigin<'db>) {
        if self.is_terminated(self.current) {
            return;
        }
        for exit in exits {
            match exit {
                Exit::Drop(owner) => self.push_stmt(
                    origin,
                    SStmtKind::Drop {
                        place: SPlace::new(owner),
                    },
                ),
                Exit::Hold(local) => self.holds.push(Hold {
                    block: self.current,
                    position: self.blocks[self.current.index()].stmts.len(),
                    local,
                }),
            }
        }
    }

    /// The scope a temporary is allocated in, which holds it.
    pub(super) fn allocation_scope(&self) -> Option<u32> {
        self.drop_scopes.last().map(|scope| scope.id)
    }

    /// Holds what an assignment defines, unless it reads a place in place
    /// or projects a value no scope owns, such as an inspected one.
    pub(super) fn hold_assigned(&mut self, kind: &SStmtKind<'db>) {
        if let SStmtKind::Assign { dst, expr } = kind
            && !matches!(expr, SExpr::InspectPlace { .. } | SExpr::Borrow { .. })
            && !matches!(
                expr,
                SExpr::Field { base, .. }
                    | SExpr::Index { base, .. }
                    | SExpr::ExtractEnumField { value: base, .. }
                    if !self.is_held(base.value)
            )
        {
            self.hold_defined(*dst);
        }
    }

    /// Holds `local` in the scope it belongs to: a binding's block, or the
    /// scope a temporary is allocated in.
    pub(super) fn hold_defined(&mut self, local: SLocalId) {
        let depth = match self.locals[local.index()].source {
            Some(LocalBinding::Local { .. }) => {
                self.drop_scopes.iter().rposition(|scope| scope.bindings)
            }
            _ => self.temp_scopes[local.index()]
                .and_then(|id| self.drop_scopes.iter().position(|scope| scope.id == id)),
        };
        match depth {
            Some(depth) => self.hold_in(local, depth),
            None => self.hold_in_innermost(local),
        }
    }

    /// Passes a branch's value to `result`, the value of its `if` or
    /// `match`. No scope holds `result` until the join defines it on every
    /// path reaching it: another branch may leave the scopes before then.
    pub(super) fn assign_branch_result(&mut self, result: SLocalId, value: SOperand) {
        self.push_synthetic_stmt(SStmtKind::Assign {
            dst: result,
            expr: SExpr::Forward(value),
        });
        for scope in &mut self.drop_scopes {
            scope.owners.retain(|owner| *owner != result);
        }
    }

    /// Holds the owners of an entry: its `own` parameters, the product
    /// parameters its parts are gathered into, and the fields a receive arm
    /// binds.
    pub(super) fn hold_entry(&mut self) {
        for local in self.entry_locals.clone() {
            let owner = match self.locals[local.index()].source {
                Some(
                    LocalBinding::Local { .. }
                    | LocalBinding::Param {
                        mode: FuncParamMode::Own,
                        ..
                    },
                ) => local,
                // A product is held where its first part is passed.
                Some(LocalBinding::ParamPart {
                    site, idx, part: 0, ..
                }) => {
                    let product = (0..)
                        .map_while(|param| self.typed_body.param_binding(param))
                        .find(|binding| {
                            matches!(binding, LocalBinding::Param { site: param_site, idx: param, .. }
                                if *param_site == site && *param == idx)
                        })
                        .expect("a part's parameter is bound");
                    self.binding_locals[&product]
                }
                _ => continue,
            };
            self.hold_in(owner, 0);
        }
    }

    /// Whether destroying a value of `ty` may run a `Drop` implementation
    /// (or cannot yet be proved trivial).
    pub(super) fn needs_destroying(&self, ty: TyId<'db>) -> bool {
        ty_destructor_status(self.db, self.body.scope(), self.assumptions, ty)
            != DestructorStatus::Trivial
    }

    /// Whether a value of `ty` lacks a proof of `Droppable`, so normal
    /// exits and overwrites must be tracked for consumption.
    pub(super) fn may_be_linear(&self, ty: TyId<'db>) -> bool {
        crate::analysis::ty::disposal::ty_discard_status(
            self.db,
            self.body.scope(),
            self.assumptions,
            ty,
        )
        .may_be_linear()
    }

    fn is_held(&self, local: SLocalId) -> bool {
        self.drop_scopes
            .iter()
            .any(|scope| scope.owners.contains(&local))
    }

    pub(super) fn hold_in_innermost(&mut self, local: SLocalId) {
        if let Some(depth) = self.drop_scopes.len().checked_sub(1) {
            self.hold_in(local, depth);
        }
    }

    /// Makes the scope at `depth` the owner of `local`'s value, if the value
    /// may need destroying or linear consumption tracking and no scope holds
    /// it yet.
    pub(super) fn hold_in(&mut self, local: SLocalId, depth: usize) {
        let data = &self.locals[local.index()];
        if matches!(
            data.role,
            SemanticLocalRole::DirectValue {
                provenance: ValueProvenance::Ordinary
            }
        ) && (self.needs_destroying(data.ty) || self.may_be_linear(data.ty))
            && !self.is_held(local)
        {
            self.drop_scopes[depth].owners.push(local);
        }
    }
}
