use std::collections::BTreeSet;

use common::graph::ControlFlowAnalysis;
use cranelift_entity::EntityRef;
use trace_facts::{
    BlockFact, CfgEdgeFact, CfgEdgeKind, CompilerEventFact, CompilerEventKind, CompilerPhase,
    CompilerReason, DisplayNameFact, DisplayNameKind, FunctionFact, InstructionFact, LoopBlockFact,
    LoopBlockRole, LoopConfidence, LoopDerivation, LoopFact, OriginEdgeFact, OriginEdgeLabel,
    OriginNodeFact, OriginNodeKind, StorageFact, StorageLocation, StorageReason, TraceFact,
    TypeFact, TypeKind, ValueProperty, ValuePropertyFact, VariableFact, VariableStorageClass,
};

use crate::runtime::lower::semantic_body::RuntimeSemanticBody;
use crate::{
    MirDb, RuntimeInstance, RuntimePackage,
    instance::RuntimeInstanceSource,
    origin::{
        RUNTIME_BLOCK_EXPORT_KIND, RUNTIME_FUNCTION_EXPORT_KIND, RUNTIME_LOCAL_EXPORT_KIND,
        RUNTIME_LOOP_EXPORT_KIND, RUNTIME_STMT_EXPORT_KIND, RUNTIME_TERMINATOR_EXPORT_KIND,
        RUNTIME_TYPE_EXPORT_KIND, RuntimeBlockOrigin, RuntimeFunctionOrigin,
        RuntimeInstanceOwnerKey, RuntimeLocalOrigin, RuntimeLoopOrigin, RuntimeLoopSite,
        RuntimeStmtIndex, RuntimeStmtOrigin, RuntimeStmtSite, RuntimeTerminatorOrigin,
        RuntimeTerminatorSite,
    },
    runtime::{
        DispatchDefault, RBlockId, RExpr, RLocalId, RStmt, RTerminator, RuntimeBody,
        RuntimeCarrier, RuntimeLocalRoot, RuntimeSyntheticSpec, runtime_instance_display_name,
    },
};
use hir::{
    analysis::{semantic::SemOrigin, ty::ty_check::LocalBinding},
    hir_def::{Partial, Pat},
    origin::{HIR_EXPR_EXPORT_KIND, HIR_STMT_EXPORT_KIND, HirOriginBodyOwnerKey},
};

/// Emit MIR/runtime-owned trace facts for a runtime package.
///
/// MIR owns runtime statement and terminator identity. Backend storage slots,
/// registers, final instructions, and codegen events are emitted by codegen.
pub fn emit_mir_facts<'db>(db: &'db dyn MirDb, package: RuntimePackage<'db>) -> Vec<TraceFact> {
    let mut facts = Vec::new();
    let mut emitted_source_file_nodes = BTreeSet::new();
    let mut emitted_source_file_records = BTreeSet::new();
    let mut emitted_hir_body_facts = BTreeSet::new();
    // A package can contain the same source function monomorphized more than
    // once (one copy per monomorphization root, e.g. per contract in a
    // module). Those copies are distinct compiled functions but one source
    // entity, so they share an origin owner key and their facts must be
    // emitted once; every bytecode copy links back to the same origins.
    let mut emitted_instances = BTreeSet::new();
    for function in package.functions(db) {
        let instance = function.instance(db);
        let owner_key = RuntimeInstanceOwnerKey::for_instance(db, instance);
        if !emitted_instances.insert(owner_key.as_str().to_string()) {
            continue;
        }
        let body = instance.body(db);
        let hir_body = hir_body_for_instance(db, instance);
        let hir_owner_key = hir_origin_body_owner_key(db, instance);
        if let (Some(hir_owner_key), Some(hir_body)) = (&hir_owner_key, hir_body) {
            extend_with_hir_body_facts_once(
                db,
                &mut facts,
                &mut emitted_hir_body_facts,
                &mut emitted_source_file_nodes,
                &mut emitted_source_file_records,
                hir_owner_key,
                hir_body,
            );
        }
        let synthetic_context_hir_roots = synthetic_context_hir_roots(
            db,
            instance,
            &mut facts,
            &mut emitted_hir_body_facts,
            &mut emitted_source_file_nodes,
            &mut emitted_source_file_records,
        );
        let function_key = RuntimeFunctionOrigin::new(instance).export_key(&owner_key);
        facts.push(origin_node(
            function_key.clone(),
            RUNTIME_FUNCTION_EXPORT_KIND,
        ));
        facts.push(TraceFact::Function(FunctionFact::new(
            function_key.clone(),
            runtime_instance_display_name(db, instance),
            None,
            None,
        )));
        let semantic_local_info = semantic_local_trace_info(db, instance);
        for (local_index, local) in body.locals.iter().enumerate() {
            let local_key = RuntimeLocalOrigin::new(
                instance,
                crate::runtime::RLocalId::from_u32(local_index as u32),
            )
            .export_key(&owner_key);
            facts.push(origin_node(local_key.clone(), RUNTIME_LOCAL_EXPORT_KIND));
            let source_is_mut = semantic_local_info
                .get(local_index)
                .and_then(|info| info.as_ref())
                .is_some_and(|info| info.is_mut);
            if let Some(Some(info)) = semantic_local_info.get(local_index) {
                facts.push(TraceFact::DisplayName(DisplayNameFact::new(
                    local_key.clone(),
                    DisplayNameKind::SourceLocal,
                    info.name.clone(),
                )));
                let type_key = runtime_type_key(&owner_key, local_index);
                facts.push(origin_node(type_key.clone(), RUNTIME_TYPE_EXPORT_KIND));
                facts.push(TraceFact::Type(TypeFact::new(
                    type_key.clone(),
                    TypeKind::Unknown,
                    None,
                    None,
                    Vec::new(),
                )));
                facts.push(TraceFact::Variable(VariableFact::new(
                    local_key.clone(),
                    info.name.clone(),
                    type_key,
                    local_key.clone(),
                    None,
                    info.storage_class,
                )));
                if info.is_mut {
                    facts.push(TraceFact::ValueProperty(ValuePropertyFact::new(
                        local_key.clone(),
                        CompilerPhase::Mir,
                        ValueProperty::SourceMutable,
                        Some(CompilerReason::new("source binding is mutable")),
                    )));
                }
            }
            let storage_location = mir_storage_location(local);
            let storage_reason = mir_storage_reason(&storage_location, source_is_mut);
            facts.push(TraceFact::Storage(StorageFact::new(
                local_key.clone(),
                CompilerPhase::Mir,
                storage_location.clone(),
                storage_reason,
            )));
            facts.push(TraceFact::ValueProperty(ValuePropertyFact::new(
                local_key.clone(),
                CompilerPhase::Mir,
                match storage_location {
                    StorageLocation::MemoryPlace => ValueProperty::MemoryBacked,
                    StorageLocation::SsaValue => ValueProperty::SsaValue,
                    _ => continue,
                },
                Some(CompilerReason::new("MIR storage classification")),
            )));
            let event_key = compiler_event_key(
                &owner_key,
                format!("mir:local:{local_index}:storage_classification"),
            );
            facts.push(origin_node(event_key.clone(), "compiler.event"));
            facts.push(TraceFact::CompilerEvent(CompilerEventFact::new(
                event_key,
                CompilerPhase::Mir,
                CompilerEventKind::Lowering,
                Vec::new(),
                vec![local_key],
                Some(CompilerReason::new(mir_storage_event_reason(
                    &storage_location,
                    storage_reason,
                ))),
            )));
        }
        let cfg = runtime_cfg(body);
        let indexed_predecessors = cfg
            .predecessors
            .iter()
            .map(|preds| preds.iter().map(|pred| pred.index()).collect())
            .collect::<Vec<Vec<usize>>>();
        let analysis = ControlFlowAnalysis::new(0, &indexed_predecessors);
        let mut instruction_index = 0u32;
        for (block_index, runtime_block) in body.blocks.iter().enumerate() {
            let block = RBlockId::from_u32(block_index as u32);
            let block_key = RuntimeBlockOrigin::new(instance, block).export_key(&owner_key);
            facts.push(origin_node(block_key.clone(), RUNTIME_BLOCK_EXPORT_KIND));
            facts.push(TraceFact::Block(BlockFact::new(
                block_key,
                function_key.clone(),
                CompilerPhase::Mir,
                block_index as u32,
                Some(format!("bb{block_index}")),
            )));
            for (stmt_index, stmt) in runtime_block.stmts.iter().enumerate() {
                let site =
                    RuntimeStmtSite::new(block, RuntimeStmtIndex::from_u32(stmt_index as u32));
                let stmt_key = RuntimeStmtOrigin::new(instance, site).export_key(&owner_key);
                facts.push(origin_node(stmt_key.clone(), RUNTIME_STMT_EXPORT_KIND));
                facts.push(TraceFact::Instruction(InstructionFact::new(
                    stmt_key.clone(),
                    function_key.clone(),
                    instruction_index,
                    runtime_stmt_display(stmt),
                )));
                instruction_index += 1;
                if let Some(hir_key) = body
                    .stmt_origins
                    .get(block_index)
                    .and_then(|origins| origins.get(stmt_index))
                    .and_then(|origin| sem_origin_hir_key(*origin, hir_owner_key.as_ref()?))
                {
                    facts.push(TraceFact::OriginEdge(OriginEdgeFact::new(
                        stmt_key.clone(),
                        hir_key,
                        OriginEdgeLabel::LoweredFrom,
                        Some(CompilerPhase::Mir),
                    )));
                } else if body
                    .stmt_origins
                    .get(block_index)
                    .and_then(|origins| origins.get(stmt_index))
                    .is_some_and(|origin| {
                        matches!(origin, SemOrigin::Synthetic | SemOrigin::Body(_))
                    })
                {
                    for hir_key in &synthetic_context_hir_roots {
                        facts.push(TraceFact::OriginEdge(OriginEdgeFact::new(
                            stmt_key.clone(),
                            hir_key.clone(),
                            OriginEdgeLabel::SyntheticFor,
                            Some(CompilerPhase::Mir),
                        )));
                    }
                }
            }
            let terminator_site = RuntimeTerminatorSite::new(block);
            let terminator_key =
                RuntimeTerminatorOrigin::new(instance, terminator_site).export_key(&owner_key);
            facts.push(origin_node(
                terminator_key.clone(),
                RUNTIME_TERMINATOR_EXPORT_KIND,
            ));
            facts.push(TraceFact::Instruction(InstructionFact::new(
                terminator_key.clone(),
                function_key.clone(),
                instruction_index,
                runtime_terminator_display(&runtime_block.terminator),
            )));
            instruction_index += 1;
            if let Some(hir_key) = body
                .terminator_origins
                .get(block_index)
                .and_then(|origin| sem_origin_hir_key(*origin, hir_owner_key.as_ref()?))
            {
                facts.push(TraceFact::OriginEdge(OriginEdgeFact::new(
                    terminator_key.clone(),
                    hir_key,
                    OriginEdgeLabel::LoweredFrom,
                    Some(CompilerPhase::Mir),
                )));
            } else if body
                .terminator_origins
                .get(block_index)
                .is_some_and(|origin| matches!(origin, SemOrigin::Synthetic | SemOrigin::Body(_)))
            {
                for hir_key in &synthetic_context_hir_roots {
                    facts.push(TraceFact::OriginEdge(OriginEdgeFact::new(
                        terminator_key.clone(),
                        hir_key.clone(),
                        OriginEdgeLabel::SyntheticFor,
                        Some(CompilerPhase::Mir),
                    )));
                }
            }
        }
        for edge in &cfg.edges {
            let from_key = RuntimeBlockOrigin::new(instance, edge.from).export_key(&owner_key);
            let to_key = RuntimeBlockOrigin::new(instance, edge.to).export_key(&owner_key);
            let condition_origin = edge
                .condition
                .map(|local| RuntimeLocalOrigin::new(instance, local).export_key(&owner_key));
            facts.push(TraceFact::CfgEdge(CfgEdgeFact::new(
                function_key.clone(),
                from_key,
                to_key,
                cfg_edge_kind(edge, &analysis),
                condition_origin,
            )));
        }
        let cfg_hash = runtime_cfg_hash(body.blocks.len(), &cfg.edges, &analysis);
        for natural_loop in natural_loops(&indexed_predecessors, &cfg.edges, &analysis) {
            let loop_key = RuntimeLoopOrigin::new(
                instance,
                RuntimeLoopSite::new(natural_loop.header, natural_loop.latch),
            )
            .export_key(&owner_key);
            let header_key =
                RuntimeBlockOrigin::new(instance, natural_loop.header).export_key(&owner_key);
            facts.push(origin_node(loop_key.clone(), RUNTIME_LOOP_EXPORT_KIND));
            facts.push(TraceFact::Loop(LoopFact::new(
                loop_key.clone(),
                function_key.clone(),
                CompilerPhase::Mir,
                header_key.clone(),
                LoopDerivation::NaturalLoopAnalysis {
                    cfg_hash: cfg_hash.clone(),
                },
                LoopConfidence::MirCfg,
            )));
            facts.push(TraceFact::LoopBlock(LoopBlockFact::new(
                loop_key.clone(),
                header_key,
                LoopBlockRole::Header,
            )));
            for block in &natural_loop.members {
                if *block == natural_loop.header {
                    continue;
                }
                let role = if *block == natural_loop.latch {
                    LoopBlockRole::Latch
                } else {
                    LoopBlockRole::Body
                };
                facts.push(TraceFact::LoopBlock(LoopBlockFact::new(
                    loop_key.clone(),
                    RuntimeBlockOrigin::new(instance, *block).export_key(&owner_key),
                    role,
                )));
            }
        }
    }
    facts
}

fn runtime_stmt_display(stmt: &RStmt<'_>) -> String {
    match stmt {
        RStmt::Assign { dst, expr } => format!("{dst:?} = {}", runtime_expr_display(expr)),
        RStmt::AssertIndexInBounds { index, len } => {
            format!("assert_index_in_bounds {index:?}, len {len}")
        }
        RStmt::EnumAssertVariant { value, variant } => {
            format!("assert_variant {value:?}, {variant:?}")
        }
        RStmt::Store { dst, src } => format!("store {dst:?}, {src:?}"),
        RStmt::CopyInto { dst, src } => format!("copy_into {dst:?}, {src:?}"),
        RStmt::EnumSetTag { root, variant } => format!("set_tag {root:?}, {variant:?}"),
        RStmt::EnumWriteVariant {
            root,
            variant,
            fields,
        } => format!("write_variant {root:?}, {variant:?}, {fields:?}"),
        RStmt::End { session } => format!("end {session:?}"),
        RStmt::HoldLane { copy, flush } => format!(
            "hold_lane {copy:?} {{ {} }}",
            flush
                .iter()
                .map(runtime_stmt_display)
                .collect::<Vec<_>>()
                .join("; ")
        ),
        RStmt::ReleaseLane { copy } => format!("release_lane {copy:?}"),
    }
}

// Keep these projections exhaustive: a compiler IR change must force an
// explicit instrumentation update instead of silently dropping a new case.
fn runtime_expr_display(expr: &RExpr<'_>) -> String {
    match expr {
        RExpr::Use(value) => format!("{value:?}"),
        RExpr::ConstScalar(value) => format!("const {value:?}"),
        RExpr::Placeholder { class } => format!("placeholder {class:?}"),
        RExpr::Builtin(builtin) => format!("builtin {builtin:?}"),
        RExpr::Unary { op, value } => format!("{op:?} {value:?}"),
        RExpr::Binary { op, lhs, rhs } => format!("{op:?} {lhs:?}, {rhs:?}"),
        RExpr::Cast { value, to } => format!("cast {value:?} to {to:?}"),
        RExpr::ConstRef { region, layout } => format!("const_ref {region:?} as {layout:?}"),
        RExpr::AllocObject { layout } => format!("alloc_object {layout:?}"),
        RExpr::MaterializeToObject { src } => format!("materialize {src:?}"),
        RExpr::MaterializePlaceToObject { place } => format!("materialize_place {place:?}"),
        RExpr::ProviderRefFromRaw {
            raw,
            provider_ty,
            space,
        } => format!("provider_ref_from_raw {raw:?}, {provider_ty:?}, {space:?}"),
        RExpr::ObjectFromRaw { raw } => format!("object_from_raw {raw:?}"),
        RExpr::WordToRawAddr { value, space } => {
            format!("word_to_raw_addr {value:?}, {space:?}")
        }
        RExpr::ProviderRefToRaw { value } => format!("provider_ref_to_raw {value:?}"),
        RExpr::NativeRef { value } => format!("native_ref {value:?}"),
        RExpr::RetagRef { value } => format!("retag_ref {value:?}"),
        RExpr::AddrOf { place } => format!("addr_of {place:?}"),
        RExpr::Load { place } => format!("load {place:?}"),
        RExpr::AggregateExtract { value, index } => {
            format!("aggregate_extract {value:?}[{index}]")
        }
        RExpr::AggregateMake { layout, fields } => {
            format!("aggregate_make {layout:?}, {fields:?}")
        }
        RExpr::ZeroAggregate { layout } => format!("zero_aggregate {layout:?}"),
        RExpr::Call { callee, args } => format!("call {callee:?}({args:?})"),
        RExpr::EnumMake {
            layout,
            variant,
            fields,
        } => format!("enum_make {layout:?}, {variant:?}, {fields:?}"),
        RExpr::EnumTagOfValue { value } => format!("enum_tag {value:?}"),
        RExpr::EnumIsVariant { value, variant } => {
            format!("enum_is_variant {value:?}, {variant:?}")
        }
        RExpr::EnumExtract {
            value,
            variant,
            field,
        } => format!("enum_extract {value:?}, {variant:?}, {field:?}"),
        RExpr::EnumGetTag { place } => format!("enum_get_tag {place:?}"),
        RExpr::EnumAssertVariantRef { root, variant } => {
            format!("enum_assert_variant_ref {root:?}, {variant:?}")
        }
    }
}

fn runtime_terminator_display(terminator: &RTerminator<'_>) -> String {
    match terminator {
        RTerminator::Goto(block) => format!("goto bb{}", block.index()),
        RTerminator::Branch {
            cond,
            then_bb,
            else_bb,
        } => format!(
            "branch {cond:?}, bb{}, bb{}",
            then_bb.index(),
            else_bb.index()
        ),
        RTerminator::SwitchScalar {
            discr,
            cases,
            default,
        } => format!("switch {discr:?}, {cases:?}, default bb{}", default.index()),
        RTerminator::MatchEnumTag {
            tag,
            enum_layout,
            cases,
            default,
        } => format!("match_enum {tag:?}, {enum_layout:?}, {cases:?}, default {default:?}"),
        RTerminator::TerminalCall { callee, args } => format!("tail_call {callee:?}({args:?})"),
        RTerminator::ReturnData { offset, len } => format!("return_data {offset:?}, {len:?}"),
        RTerminator::Approve {
            offset, len, scope, ..
        } => {
            format!("approve {offset:?}, {len:?}, {scope:?}")
        }
        RTerminator::ReturnCode { offset, len } => format!("return_code {offset:?}, {len:?}"),
        RTerminator::Revert { offset, len } => format!("revert {offset:?}, {len:?}"),
        RTerminator::RevertEmpty => "revert_empty".to_string(),
        RTerminator::Panic { code } => format!("panic {code:?}"),
        RTerminator::SelfDestruct { beneficiary } => format!("selfdestruct {beneficiary:?}"),
        RTerminator::SetSelfDelegate { delegate } => format!("setselfdelegate {delegate:?}"),
        RTerminator::Trap(kind) => format!("trap({})", kind.as_str()),
        RTerminator::Return(value) => format!("return {value:?}"),
        RTerminator::Yield { value, resume } => {
            format!("yield {value:?}, resume bb{}", resume.index())
        }
        RTerminator::Stop => "stop".to_string(),
    }
}

#[derive(Clone, Debug)]
struct RuntimeCfg {
    edges: Vec<RuntimeCfgEdge>,
    predecessors: Vec<Vec<RBlockId>>,
}

#[derive(Clone, Copy, Debug)]
struct RuntimeCfgEdge {
    from: RBlockId,
    to: RBlockId,
    kind: CfgEdgeKind,
    condition: Option<RLocalId>,
}

#[derive(Clone, Debug)]
struct NaturalLoop {
    header: RBlockId,
    latch: RBlockId,
    members: Vec<RBlockId>,
}

fn runtime_cfg(body: &RuntimeBody<'_>) -> RuntimeCfg {
    let mut edges = Vec::new();
    let mut predecessors = vec![Vec::new(); body.blocks.len()];
    for (block_index, block) in body.blocks.iter().enumerate() {
        let from = RBlockId::from_u32(block_index as u32);
        for edge in terminator_edges(from, &block.terminator) {
            if let Some(preds) = predecessors.get_mut(edge.to.index()) {
                preds.push(edge.from);
            }
            edges.push(edge);
        }
    }
    RuntimeCfg {
        edges,
        predecessors,
    }
}

fn terminator_edges(from: RBlockId, terminator: &RTerminator<'_>) -> Vec<RuntimeCfgEdge> {
    match terminator {
        RTerminator::Goto(to) => vec![RuntimeCfgEdge {
            from,
            to: *to,
            kind: CfgEdgeKind::Jump,
            condition: None,
        }],
        RTerminator::Branch {
            cond,
            then_bb,
            else_bb,
        } => vec![
            RuntimeCfgEdge {
                from,
                to: *then_bb,
                kind: CfgEdgeKind::BranchTrue,
                condition: Some(*cond),
            },
            RuntimeCfgEdge {
                from,
                to: *else_bb,
                kind: CfgEdgeKind::BranchFalse,
                condition: Some(*cond),
            },
        ],
        RTerminator::SwitchScalar {
            discr,
            cases,
            default,
        } => {
            let mut edges = cases
                .iter()
                .map(|(_, to)| RuntimeCfgEdge {
                    from,
                    to: *to,
                    kind: CfgEdgeKind::BranchTrue,
                    condition: Some(*discr),
                })
                .collect::<Vec<_>>();
            edges.push(RuntimeCfgEdge {
                from,
                to: *default,
                kind: CfgEdgeKind::BranchFalse,
                condition: Some(*discr),
            });
            edges
        }
        RTerminator::MatchEnumTag {
            tag,
            cases,
            default,
            ..
        } => {
            let mut edges = cases
                .iter()
                .map(|(_, to)| RuntimeCfgEdge {
                    from,
                    to: *to,
                    kind: CfgEdgeKind::BranchTrue,
                    condition: Some(*tag),
                })
                .collect::<Vec<_>>();
            if let Some(default) = default {
                edges.push(RuntimeCfgEdge {
                    from,
                    to: *default,
                    kind: CfgEdgeKind::BranchFalse,
                    condition: Some(*tag),
                });
            }
            edges
        }
        RTerminator::Yield { resume, .. } => vec![RuntimeCfgEdge {
            from,
            to: *resume,
            kind: CfgEdgeKind::Jump,
            condition: None,
        }],
        RTerminator::TerminalCall { .. }
        | RTerminator::ReturnData { .. }
        | RTerminator::Approve { .. }
        | RTerminator::ReturnCode { .. }
        | RTerminator::Revert { .. }
        | RTerminator::RevertEmpty
        | RTerminator::Panic { .. }
        | RTerminator::SelfDestruct { .. }
        | RTerminator::SetSelfDelegate { .. }
        | RTerminator::Trap(_)
        | RTerminator::Return(_)
        | RTerminator::Stop => Vec::new(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::runtime::RValueId;
    use hir::analysis::ty::AddressSpace;

    #[test]
    fn raw_pointer_operations_have_explicit_trace_displays() {
        let value = RValueId::new(0);
        assert_eq!(
            runtime_expr_display(&RExpr::ProviderRefToRaw { value }),
            format!("provider_ref_to_raw {value:?}")
        );
        assert_eq!(
            runtime_expr_display(&RExpr::WordToRawAddr {
                value,
                space: AddressSpace::Memory,
            }),
            format!("word_to_raw_addr {value:?}, Memory")
        );
    }

    #[test]
    fn empty_revert_is_visible_and_has_no_cfg_successor() {
        assert_eq!(
            runtime_terminator_display(&RTerminator::RevertEmpty),
            "revert_empty"
        );
        assert!(terminator_edges(RBlockId::new(0), &RTerminator::RevertEmpty).is_empty());
    }

    #[test]
    fn cfg_hash_uses_the_emitted_backedge_kind() {
        let edge = RuntimeCfgEdge {
            from: RBlockId::new(1),
            to: RBlockId::new(0),
            kind: CfgEdgeKind::Jump,
            condition: None,
        };
        let analysis = ControlFlowAnalysis::new(0, &[vec![1], vec![0]]);
        let actual = runtime_cfg_hash(2, &[edge], &analysis);

        let mut expected = blake3::Hasher::new();
        hash_u32(&mut expected, 2);
        hash_u32(&mut expected, 1);
        hash_u32(&mut expected, 0);
        hash_bytes(&mut expected, b"backedge");
        hash_bytes(&mut expected, b"none");
        assert_eq!(actual, format!("blake3:{}", expected.finalize().to_hex()));
    }
}

fn cfg_edge_kind(edge: &RuntimeCfgEdge, analysis: &ControlFlowAnalysis) -> CfgEdgeKind {
    let from = edge.from.index();
    let to = edge.to.index();
    if analysis.is_backedge(from, to) {
        CfgEdgeKind::Backedge
    } else {
        edge.kind
    }
}

fn natural_loops(
    predecessors: &[Vec<usize>],
    edges: &[RuntimeCfgEdge],
    analysis: &ControlFlowAnalysis,
) -> Vec<NaturalLoop> {
    let mut seen = BTreeSet::new();
    let mut loops = Vec::new();
    for edge in edges {
        let from = edge.from.index();
        let to = edge.to.index();
        if !analysis.is_backedge(from, to) || !seen.insert((to, from)) {
            continue;
        }
        loops.push(NaturalLoop {
            header: edge.to,
            latch: edge.from,
            members: analysis
                .natural_loop_members(predecessors, to, from)
                .into_iter()
                .map(|block| RBlockId::from_u32(block as u32))
                .collect(),
        });
    }
    loops
}

fn runtime_cfg_hash(
    block_count: usize,
    edges: &[RuntimeCfgEdge],
    analysis: &ControlFlowAnalysis,
) -> String {
    let mut hasher = blake3::Hasher::new();
    hash_u32(&mut hasher, block_count as u32);
    for edge in edges {
        hash_u32(&mut hasher, edge.from.index() as u32);
        hash_u32(&mut hasher, edge.to.index() as u32);
        hash_bytes(
            &mut hasher,
            cfg_edge_kind_name(cfg_edge_kind(edge, analysis)).as_bytes(),
        );
        match edge.condition {
            Some(condition) => hash_u32(&mut hasher, condition.index() as u32),
            None => hash_bytes(&mut hasher, b"none"),
        }
    }
    format!("blake3:{}", hasher.finalize().to_hex())
}

fn cfg_edge_kind_name(kind: CfgEdgeKind) -> &'static str {
    match kind {
        CfgEdgeKind::Fallthrough => "fallthrough",
        CfgEdgeKind::BranchTrue => "branch_true",
        CfgEdgeKind::BranchFalse => "branch_false",
        CfgEdgeKind::Jump => "jump",
        CfgEdgeKind::Backedge => "backedge",
        CfgEdgeKind::Return => "return",
        CfgEdgeKind::Unwind => "unwind",
        CfgEdgeKind::Unknown => "unknown",
    }
}

fn hash_u32(hasher: &mut blake3::Hasher, value: u32) {
    hasher.update(&value.to_le_bytes());
}

fn hash_bytes(hasher: &mut blake3::Hasher, bytes: &[u8]) {
    hash_u32(hasher, bytes.len() as u32);
    hasher.update(bytes);
}

fn mir_storage_location(local: &crate::runtime::RLocal<'_>) -> StorageLocation {
    match (&local.carrier, &local.root) {
        (
            _,
            RuntimeLocalRoot::Slot(_) | RuntimeLocalRoot::Ref(_) | RuntimeLocalRoot::Ptr { .. },
        ) => StorageLocation::MemoryPlace,
        (RuntimeCarrier::Value(_), RuntimeLocalRoot::None) => StorageLocation::SsaValue,
        _ => StorageLocation::Unknown,
    }
}

fn mir_storage_reason(location: &StorageLocation, source_is_mut: bool) -> StorageReason {
    if matches!(location, StorageLocation::MemoryPlace) && source_is_mut {
        return StorageReason::MutableLocalLowering;
    }
    StorageReason::Unknown
}

fn mir_storage_event_reason(location: &StorageLocation, reason: StorageReason) -> &'static str {
    match (location, reason) {
        (StorageLocation::MemoryPlace, StorageReason::MutableLocalLowering) => {
            "semantic local lowered to MIR memory place"
        }
        (StorageLocation::SsaValue, _) => "semantic local kept as MIR SSA value",
        _ => "runtime local storage classified by MIR lowering",
    }
}

#[derive(Clone, Debug)]
struct SemanticLocalTraceInfo {
    name: String,
    is_mut: bool,
    storage_class: VariableStorageClass,
}

fn semantic_local_trace_info<'db>(
    db: &'db dyn MirDb,
    instance: crate::RuntimeInstance<'db>,
) -> Vec<Option<SemanticLocalTraceInfo>> {
    let Some(semantic) = instance.key(db).semantic(db) else {
        return Vec::new();
    };
    let typed_body = semantic.key(db).typed_body(db);
    let Some(body) = typed_body.body() else {
        return Vec::new();
    };
    let Ok(normalized) = RuntimeSemanticBody::admitted(db, semantic) else {
        return Vec::new();
    };
    normalized
        .locals
        .iter()
        .map(|local| {
            local
                .source
                .map(|binding| local_binding_trace_info(db, body, binding))
        })
        .collect()
}

fn local_binding_trace_info<'db>(
    db: &'db dyn MirDb,
    body: hir::hir_def::Body<'db>,
    binding: LocalBinding<'db>,
) -> SemanticLocalTraceInfo {
    SemanticLocalTraceInfo {
        name: local_binding_name(db, body, binding),
        is_mut: binding.is_mut(),
        storage_class: match binding {
            LocalBinding::Local { .. } => VariableStorageClass::Local,
            LocalBinding::Param { .. }
            | LocalBinding::ParamPart { .. }
            | LocalBinding::EffectParam { .. } => VariableStorageClass::Parameter,
        },
    }
}

fn local_binding_name<'db>(
    db: &'db dyn MirDb,
    body: hir::hir_def::Body<'db>,
    binding: LocalBinding<'db>,
) -> String {
    match binding {
        LocalBinding::Local { pat, .. } => {
            let Partial::Present(Pat::Path(Partial::Present(path), ..)) = pat.data(db, body) else {
                return "_".to_string();
            };
            path.ident(db)
                .to_opt()
                .map(|ident| ident.data(db).to_string())
                .unwrap_or_else(|| "_".to_string())
        }
        LocalBinding::Param { idx, .. } => format!("%param{idx}"),
        LocalBinding::ParamPart { idx, part, .. } => format!("%param{idx}.{part}"),
        LocalBinding::EffectParam {
            binding_name, idx, ..
        } => {
            if binding_name.data(db).is_empty() {
                format!("%effect{idx}")
            } else {
                binding_name.data(db).to_string()
            }
        }
    }
}

fn compiler_event_key(
    owner_key: &RuntimeInstanceOwnerKey,
    local_key: impl AsRef<str>,
) -> common::origin::OriginExportKey {
    common::origin::OriginExportKey::try_from_raw_parts(
        "compiler.event",
        owner_key.as_str(),
        local_key.as_ref(),
    )
    .expect("MIR compiler event key must be valid")
}

fn runtime_type_key(
    owner_key: &RuntimeInstanceOwnerKey,
    local_index: usize,
) -> common::origin::OriginExportKey {
    common::origin::OriginExportKey::try_from_raw_parts(
        RUNTIME_TYPE_EXPORT_KIND,
        owner_key.as_str(),
        format!("local:{local_index}:type"),
    )
    .expect("MIR runtime type key must be valid")
}

fn origin_node(key: common::origin::OriginExportKey, kind: &str) -> TraceFact {
    TraceFact::OriginNode(OriginNodeFact::new(key, OriginNodeKind::new(kind)))
}

fn extend_with_deduped_source_files(
    facts: &mut Vec<TraceFact>,
    emitted_source_file_nodes: &mut BTreeSet<common::origin::OriginExportKey>,
    emitted_source_file_records: &mut BTreeSet<common::origin::OriginExportKey>,
    new_facts: Vec<TraceFact>,
) {
    for fact in new_facts {
        match &fact {
            TraceFact::OriginNode(node) if node.key.kind() == "source.file" => {
                if emitted_source_file_nodes.insert(node.key.clone()) {
                    facts.push(fact);
                }
            }
            TraceFact::SourceFile(source_file) => {
                if emitted_source_file_records.insert(source_file.file_key.clone()) {
                    facts.push(fact);
                }
            }
            _ => facts.push(fact),
        }
    }
}

fn extend_with_hir_body_facts_once<'db>(
    db: &'db dyn MirDb,
    facts: &mut Vec<TraceFact>,
    emitted_hir_body_facts: &mut BTreeSet<String>,
    emitted_source_file_nodes: &mut BTreeSet<common::origin::OriginExportKey>,
    emitted_source_file_records: &mut BTreeSet<common::origin::OriginExportKey>,
    hir_owner_key: &HirOriginBodyOwnerKey,
    hir_body: hir::hir_def::Body<'db>,
) {
    if !emitted_hir_body_facts.insert(hir_owner_key.as_str().to_string()) {
        return;
    }
    extend_with_deduped_source_files(
        facts,
        emitted_source_file_nodes,
        emitted_source_file_records,
        hir::trace::emit_hir_body_facts_with_source_spans(db, hir_owner_key, hir_body),
    );
}

fn hir_body_for_instance<'db>(
    db: &'db dyn MirDb,
    instance: crate::RuntimeInstance<'db>,
) -> Option<hir::hir_def::Body<'db>> {
    instance.key(db).semantic(db)?.key(db).typed_body(db).body()
}

fn synthetic_context_hir_roots<'db>(
    db: &'db dyn MirDb,
    instance: RuntimeInstance<'db>,
    facts: &mut Vec<TraceFact>,
    emitted_hir_body_facts: &mut BTreeSet<String>,
    emitted_source_file_nodes: &mut BTreeSet<common::origin::OriginExportKey>,
    emitted_source_file_records: &mut BTreeSet<common::origin::OriginExportKey>,
) -> Vec<common::origin::OriginExportKey> {
    let mut roots = Vec::new();
    let mut visited = BTreeSet::new();
    collect_synthetic_context_hir_roots(
        db,
        instance,
        facts,
        emitted_hir_body_facts,
        emitted_source_file_nodes,
        emitted_source_file_records,
        &mut visited,
        &mut roots,
    );
    // Context instances sharing a body now resolve to the same root key.
    roots.sort();
    roots.dedup();
    roots
}

#[allow(clippy::too_many_arguments)]
fn collect_synthetic_context_hir_roots<'db>(
    db: &'db dyn MirDb,
    instance: RuntimeInstance<'db>,
    facts: &mut Vec<TraceFact>,
    emitted_hir_body_facts: &mut BTreeSet<String>,
    emitted_source_file_nodes: &mut BTreeSet<common::origin::OriginExportKey>,
    emitted_source_file_records: &mut BTreeSet<common::origin::OriginExportKey>,
    visited: &mut BTreeSet<String>,
    roots: &mut Vec<common::origin::OriginExportKey>,
) {
    let owner_key = RuntimeInstanceOwnerKey::for_instance(db, instance);
    if !visited.insert(owner_key.as_str().to_string()) {
        return;
    }
    match instance.key(db).source(db) {
        RuntimeInstanceSource::Semantic(_) => {
            let Some(hir_body) = hir_body_for_instance(db, instance) else {
                return;
            };
            let Some(hir_owner_key) = hir_origin_body_owner_key(db, instance) else {
                return;
            };
            extend_with_hir_body_facts_once(
                db,
                facts,
                emitted_hir_body_facts,
                emitted_source_file_nodes,
                emitted_source_file_records,
                &hir_owner_key,
                hir_body,
            );
            roots.push(hir_root_expr_key(db, hir_body, &hir_owner_key));
        }
        RuntimeInstanceSource::Synthetic(synthetic) => {
            for context in synthetic_context_instances(synthetic.spec(db).clone()) {
                collect_synthetic_context_hir_roots(
                    db,
                    context,
                    facts,
                    emitted_hir_body_facts,
                    emitted_source_file_nodes,
                    emitted_source_file_records,
                    visited,
                    roots,
                );
            }
        }
    }
}

fn synthetic_context_instances<'db>(spec: RuntimeSyntheticSpec<'db>) -> Vec<RuntimeInstance<'db>> {
    match spec {
        RuntimeSyntheticSpec::MainRoot { callee, .. }
        | RuntimeSyntheticSpec::TestRoot { callee, .. }
        | RuntimeSyntheticSpec::ExportRoot { callee, .. }
        | RuntimeSyntheticSpec::ManualContractRoot { callee, .. } => vec![callee],
        RuntimeSyntheticSpec::ContractInitAbi { plan } => plan.user_init.into_iter().collect(),
        RuntimeSyntheticSpec::ContractRecvAbi { plan } => vec![plan.user_recv],
        RuntimeSyntheticSpec::ContractInitRoot { init_abi, .. } => vec![init_abi],
        RuntimeSyntheticSpec::TestSuiteRoot { dispatch } => {
            dispatch.iter().map(|arm| arm.wrapper).collect()
        }
        RuntimeSyntheticSpec::ContractRuntimeRoot {
            dispatch, default, ..
        } => {
            let mut contexts = dispatch
                .into_vec()
                .into_iter()
                .map(|arm| arm.wrapper)
                .collect::<Vec<_>>();
            if let DispatchDefault::Call { wrapper } = default {
                contexts.push(wrapper);
            }
            contexts
        }
    }
}

fn hir_root_expr_key(
    db: &dyn MirDb,
    hir_body: hir::hir_def::Body<'_>,
    stable_body_key: &HirOriginBodyOwnerKey,
) -> common::origin::OriginExportKey {
    common::origin::OriginExportKey::try_from_raw_parts(
        HIR_EXPR_EXPORT_KIND,
        stable_body_key.as_str(),
        hir_body.expr(db).index().to_string(),
    )
    .expect("HIR root expr origin key must be valid")
}

/// HIR origin owner key for the body an instance was lowered from. Shared by
/// every instantiation of that body: the identity is generics-free and spells
/// impl contexts out textually, so the HIR layer neither duplicates facts per
/// instantiation nor rests on the instance fingerprint. Returns `None` for
/// synthetic instances, which have no HIR body.
fn hir_origin_body_owner_key<'db>(
    db: &'db dyn MirDb,
    instance: crate::RuntimeInstance<'db>,
) -> Option<HirOriginBodyOwnerKey> {
    let semantic = instance.key(db).semantic(db)?;
    let owner = semantic.key(db).owner(db);
    Some(HirOriginBodyOwnerKey::new(format!(
        "hir-body:{}",
        crate::runtime::stable_key::body_owner_trace_identity(db, owner)
    )))
}

fn sem_origin_hir_key(
    origin: SemOrigin<'_>,
    stable_body_key: &HirOriginBodyOwnerKey,
) -> Option<common::origin::OriginExportKey> {
    match origin {
        SemOrigin::Expr(expr) => Some(
            common::origin::OriginExportKey::try_from_raw_parts(
                HIR_EXPR_EXPORT_KIND,
                stable_body_key.as_str(),
                expr.index().to_string(),
            )
            .expect("HIR expr origin key must be valid"),
        ),
        SemOrigin::Stmt(stmt) => Some(
            common::origin::OriginExportKey::try_from_raw_parts(
                HIR_STMT_EXPORT_KIND,
                stable_body_key.as_str(),
                stmt.index().to_string(),
            )
            .expect("HIR stmt origin key must be valid"),
        ),
        SemOrigin::Pat(_) | SemOrigin::Body(_) | SemOrigin::Synthetic => None,
    }
}
