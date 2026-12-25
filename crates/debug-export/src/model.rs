use std::{
    cell::{Cell, RefCell},
    collections::{BTreeMap, BTreeSet},
};

use common::origin::OriginExportKey;
use serde::{Deserialize, Serialize};
use trace_facts::trace_index::{TraceIndex as SemanticTraceIndex, TraceReachabilityPolicy};
use trace_facts::{
    CodeObjectFact, CodeObjectKind, FunctionFact, GasCostFact, GasKind, InstructionCategory,
    InstructionExtentFact, InstructionFact, LocationRangeFact, OpcodeFact, OriginEdgeFact,
    OriginEdgeTraversalClass, PcRange, SourceSpanFact, StaticGasFact, TraceDataSource, TraceFact,
    TraceSnapshot,
};

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct DebugBundle {
    pub trace_hash: String,
    pub compiler: CompilerInfo,
    pub sources: Vec<DebugSourceFile>,
    pub source_spans: Vec<DebugSourceSpan>,
    pub code_objects: Vec<DebugCodeObject>,
    pub functions: Vec<DebugFunction>,
    pub scopes: Vec<DebugScope>,
    pub variables: Vec<DebugVariable>,
    pub types: Vec<DebugType>,
    pub instructions: Vec<DebugInstruction>,
    pub locations: Vec<DebugLocationRange>,
    pub gas: Vec<DebugGasRecord>,
    pub attribution_policy: AttributionPolicyVersion,
}

impl DebugBundle {
    pub fn from_snapshot(snapshot: &TraceSnapshot) -> Self {
        build_debug_bundle(snapshot)
    }
}

pub fn build_debug_bundle(snapshot: &TraceSnapshot) -> DebugBundle {
    let index = DebugFactIndex::new(snapshot);
    DebugBundle {
        trace_hash: snapshot.trace_hash().to_string(),
        compiler: CompilerInfo {
            commit: snapshot.metadata().compiler_commit.clone(),
            target: snapshot.metadata().target.clone(),
            command: snapshot.metadata().command.clone(),
            flags: snapshot.metadata().flags.clone(),
            input_path: snapshot.metadata().input_path.clone(),
            data_source: match snapshot.metadata().data_source {
                TraceDataSource::Fixture => "fixture",
                TraceDataSource::CompilerEmitted => "compiler_emitted",
            }
            .to_string(),
        },
        sources: index.sources(),
        source_spans: index.source_spans(),
        code_objects: index.code_objects(),
        functions: index.functions(),
        scopes: index.scopes(),
        variables: index.variables(),
        types: index.types(),
        instructions: index.instructions(),
        locations: index.locations(),
        gas: index.gas(),
        attribution_policy: AttributionPolicyVersion::PrimarySourceV1,
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct CompilerInfo {
    pub commit: String,
    pub target: String,
    pub command: Vec<String>,
    pub flags: Vec<String>,
    pub input_path: String,
    pub data_source: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct DebugSourceFile {
    pub file_key: OriginExportKey,
    pub uri: String,
    pub display_name: String,
    pub content_hash: String,
    pub source_id: Option<u32>,
    /// The full source text, when the trace records it.
    pub contents: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct DebugSourceSpan {
    pub origin: OriginExportKey,
    pub file: OriginExportKey,
    pub start_byte: u32,
    pub end_byte: u32,
    pub start_line: u32,
    pub start_column: u32,
    pub end_line: u32,
    pub end_column: u32,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct DebugCodeObject {
    pub key: OriginExportKey,
    pub kind: CodeObjectKind,
    pub owner_function_or_contract: Option<OriginExportKey>,
    pub target: String,
    pub code_hash: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct DebugFunction {
    pub key: OriginExportKey,
    pub name: String,
    pub source_origin: Option<OriginExportKey>,
    pub code_object: Option<OriginExportKey>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct DebugScope {
    pub key: OriginExportKey,
    pub parent: Option<OriginExportKey>,
    pub function: OriginExportKey,
    pub source_origin: Option<OriginExportKey>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct DebugVariable {
    pub key: OriginExportKey,
    pub name: String,
    pub ty: OriginExportKey,
    pub declaration_origin: OriginExportKey,
    pub scope: Option<OriginExportKey>,
    pub storage_class: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct DebugType {
    pub key: OriginExportKey,
    pub kind: String,
    pub name: Option<String>,
    pub bit_width: Option<u32>,
    pub fields: Vec<DebugTypeField>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct DebugTypeField {
    pub name: String,
    pub ty: OriginExportKey,
    pub offset_bits: Option<u32>,
    pub width_bits: Option<u32>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct DebugInstruction {
    pub key: OriginExportKey,
    pub function: OriginExportKey,
    pub code_object: Option<OriginExportKey>,
    pub pc_range: PcRange,
    pub opcode_or_mnemonic: String,
    /// The immediate of a `PUSHn` as `0x`-prefixed hex, when the trace records the opcode.
    pub immediate: Option<String>,
    pub primary_source: Option<OriginExportKey>,
    pub all_origins: Vec<OriginExportKey>,
    pub classification: InstructionClassification,
    pub classification_reason: Option<String>,
    pub category: Option<InstructionCategory>,
    pub confidence: AttributionConfidence,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct DebugLocationRange {
    pub subject: OriginExportKey,
    pub code_object: OriginExportKey,
    pub pc_range: PcRange,
    pub location: String,
    pub reason: String,
    pub confidence: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct DebugGasRecord {
    pub instruction: OriginExportKey,
    pub schedule: String,
    pub gas: u64,
    pub kind: String,
    pub confidence: String,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum AttributionPolicyVersion {
    PrimarySourceV1,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum AttributionConfidence {
    High,
    Ambiguous,
    Unmapped,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum InstructionClassification {
    SourceMapped,
    Synthetic,
    Ambiguous,
    Unmapped,
}

/// Serde-facing label for wire-visible enum values so the bundle, artifact,
/// and attribution details all speak the same snake_case vocabulary instead of Rust
/// Debug formatting.
pub(crate) fn wire_enum_label<T: serde::Serialize + std::fmt::Debug>(value: &T) -> String {
    serde_json::to_value(value)
        .ok()
        .and_then(|rendered| rendered.as_str().map(str::to_string))
        .unwrap_or_else(|| format!("{value:?}"))
}

struct DebugFactIndex<'a> {
    facts: &'a [TraceFact],
    semantic_index: SemanticTraceIndex<'a>,
    source_spans: BTreeMap<OriginExportKey, &'a SourceSpanFact>,
    outgoing_edges: BTreeMap<OriginExportKey, Vec<&'a OriginEdgeFact>>,
    opcodes: BTreeMap<OriginExportKey, &'a OpcodeFact>,
    instruction_extents: BTreeMap<OriginExportKey, &'a InstructionExtentFact>,
    function_facts: BTreeMap<OriginExportKey, &'a FunctionFact>,
    function_code_objects: BTreeMap<OriginExportKey, OriginExportKey>,
    categories: BTreeMap<OriginExportKey, InstructionCategory>,
    attribution_gaps: BTreeMap<OriginExportKey, trace_facts::AttributionGapReason>,
    source_candidate_cache: RefCell<BTreeMap<OriginExportKey, SourceCandidateResult>>,
    source_candidate_walks: Cell<usize>,
}

impl<'a> DebugFactIndex<'a> {
    fn new(snapshot: &'a TraceSnapshot) -> Self {
        let mut source_spans = BTreeMap::new();
        let mut outgoing_edges: BTreeMap<OriginExportKey, Vec<&OriginEdgeFact>> = BTreeMap::new();
        let mut opcodes = BTreeMap::new();
        let mut instruction_extents = BTreeMap::new();
        let mut function_facts = BTreeMap::new();
        let mut function_code_objects = BTreeMap::new();
        let mut categories = BTreeMap::new();
        let mut attribution_gaps = BTreeMap::new();

        for fact in snapshot.facts() {
            match fact {
                TraceFact::SourceSpan(span) => {
                    source_spans.insert(span.origin.clone(), span);
                }
                TraceFact::OriginEdge(edge) => {
                    outgoing_edges
                        .entry(edge.from.clone())
                        .or_default()
                        .push(edge);
                }
                TraceFact::Opcode(opcode) => {
                    opcodes.insert(opcode.pc.clone(), opcode);
                }
                TraceFact::InstructionExtent(extent) => {
                    instruction_extents.insert(extent.instruction.clone(), extent);
                }
                TraceFact::Function(function) => {
                    if let Some(code_object) = &function.code_object {
                        function_code_objects
                            .insert(function.function.clone(), code_object.clone());
                    }
                    function_facts.insert(function.function.clone(), function);
                }
                TraceFact::InstructionCategory(category) => {
                    categories.insert(category.instruction.clone(), category.category);
                }
                TraceFact::AttributionGap(gap) => {
                    attribution_gaps.insert(gap.instruction.clone(), gap.reason);
                }
                _ => {}
            }
        }

        Self {
            facts: snapshot.facts(),
            semantic_index: SemanticTraceIndex::new(snapshot),
            source_spans,
            outgoing_edges,
            opcodes,
            instruction_extents,
            function_facts,
            function_code_objects,
            categories,
            attribution_gaps,
            source_candidate_cache: RefCell::new(BTreeMap::new()),
            source_candidate_walks: Cell::new(0),
        }
    }

    fn sources(&self) -> Vec<DebugSourceFile> {
        self.facts
            .iter()
            .filter_map(|fact| {
                if let TraceFact::SourceFile(source) = fact {
                    Some(DebugSourceFile {
                        file_key: source.file_key.clone(),
                        uri: source.uri.clone(),
                        display_name: source.display_name.clone(),
                        content_hash: source.content_hash.clone(),
                        source_id: source.source_id,
                        contents: source.contents.clone(),
                    })
                } else {
                    None
                }
            })
            .collect()
    }

    fn source_spans(&self) -> Vec<DebugSourceSpan> {
        self.source_spans
            .values()
            .map(|span| DebugSourceSpan {
                origin: span.origin.clone(),
                file: span.file.clone(),
                start_byte: span.start_byte,
                end_byte: span.end_byte,
                start_line: span.start_line,
                start_column: span.start_column,
                end_line: span.end_line,
                end_column: span.end_column,
            })
            .collect()
    }

    fn code_objects(&self) -> Vec<DebugCodeObject> {
        self.facts
            .iter()
            .filter_map(|fact| {
                if let TraceFact::CodeObject(code_object) = fact {
                    Some(debug_code_object(code_object))
                } else {
                    None
                }
            })
            .collect()
    }

    fn functions(&self) -> Vec<DebugFunction> {
        let mut functions: BTreeMap<OriginExportKey, DebugFunction> = self
            .function_facts
            .values()
            .map(|function| {
                (
                    function.function.clone(),
                    DebugFunction {
                        key: function.function.clone(),
                        name: function.name.clone(),
                        source_origin: function.source_origin.clone(),
                        code_object: function.code_object.clone(),
                    },
                )
            })
            .collect();

        for fact in self.facts {
            if let TraceFact::Instruction(instruction) = fact {
                functions
                    .entry(instruction.function.clone())
                    .or_insert_with(|| DebugFunction {
                        key: instruction.function.clone(),
                        name: instruction.function.display_label(),
                        source_origin: None,
                        code_object: self
                            .function_code_objects
                            .get(&instruction.function)
                            .cloned(),
                    });
            }
        }

        functions.into_values().collect()
    }

    fn scopes(&self) -> Vec<DebugScope> {
        self.facts
            .iter()
            .filter_map(|fact| {
                if let TraceFact::LexicalScope(scope) = fact {
                    Some(DebugScope {
                        key: scope.scope.clone(),
                        parent: scope.parent.clone(),
                        function: scope.function.clone(),
                        source_origin: scope.source_origin.clone(),
                    })
                } else {
                    None
                }
            })
            .collect()
    }

    fn variables(&self) -> Vec<DebugVariable> {
        self.facts
            .iter()
            .filter_map(|fact| {
                if let TraceFact::Variable(variable) = fact {
                    Some(DebugVariable {
                        key: variable.variable.clone(),
                        name: variable.name.clone(),
                        ty: variable.ty.clone(),
                        declaration_origin: variable.declaration_origin.clone(),
                        scope: variable.scope.clone(),
                        storage_class: wire_enum_label(&variable.storage_class),
                    })
                } else {
                    None
                }
            })
            .collect()
    }

    fn types(&self) -> Vec<DebugType> {
        self.facts
            .iter()
            .filter_map(|fact| {
                if let TraceFact::Type(ty) = fact {
                    Some(DebugType {
                        key: ty.ty.clone(),
                        kind: wire_enum_label(&ty.kind),
                        name: ty.name.clone(),
                        bit_width: ty.bit_width,
                        fields: ty
                            .fields
                            .iter()
                            .map(|field| DebugTypeField {
                                name: field.name.clone(),
                                ty: field.ty.clone(),
                                offset_bits: field.offset_bits,
                                width_bits: field.width_bits,
                            })
                            .collect(),
                    })
                } else {
                    None
                }
            })
            .collect()
    }

    fn instructions(&self) -> Vec<DebugInstruction> {
        self.facts
            .iter()
            .filter_map(|fact| {
                if let TraceFact::Instruction(instruction) = fact {
                    Some(self.debug_instruction(instruction))
                } else {
                    None
                }
            })
            .collect()
    }

    fn debug_instruction(&self, instruction: &InstructionFact) -> DebugInstruction {
        let source_candidates = self.source_candidates(&instruction.instruction);
        // Explicit backend gaps prohibit exact attribution even if another
        // producer supplied a source edge for this instruction.
        let (classification, classification_reason) =
            match self.attribution_gaps.get(&instruction.instruction) {
                Some(reason) => (
                    InstructionClassification::Unmapped,
                    Some(reason.wire_enum_label().to_string()),
                ),
                None => self.classification(&source_candidates),
            };
        let primary_source = (classification == InstructionClassification::SourceMapped
            && source_candidates.exact_origins.len() == 1)
            .then(|| source_candidates.exact_origins.iter().next().cloned())
            .flatten();
        let confidence = match classification {
            InstructionClassification::SourceMapped => AttributionConfidence::High,
            InstructionClassification::Ambiguous => AttributionConfidence::Ambiguous,
            InstructionClassification::Synthetic | InstructionClassification::Unmapped => {
                AttributionConfidence::Unmapped
            }
        };

        DebugInstruction {
            key: instruction.instruction.clone(),
            function: instruction.function.clone(),
            code_object: self
                .instruction_extents
                .get(&instruction.instruction)
                .map(|extent| &extent.code_object)
                .or_else(|| self.function_code_objects.get(&instruction.function))
                .cloned(),
            pc_range: self.instruction_pc_range(instruction),
            opcode_or_mnemonic: instruction.mnemonic.clone(),
            immediate: self
                .opcodes
                .get(&instruction.instruction)
                .and_then(|opcode| opcode.immediate.clone()),
            primary_source,
            all_origins: source_candidates.all_origins(),
            classification,
            classification_reason,
            category: self.categories.get(&instruction.instruction).copied(),
            confidence,
        }
    }

    fn instruction_pc_range(&self, instruction: &InstructionFact) -> PcRange {
        if let Some(extent) = self.instruction_extents.get(&instruction.instruction) {
            return extent.pc_range;
        }
        self.legacy_instruction_pc_range(instruction)
    }

    fn legacy_instruction_pc_range(&self, instruction: &InstructionFact) -> PcRange {
        if instruction.instruction.kind() == "bytecode.pc"
            && let Some(start) = instruction
                .instruction
                .local_key()
                .strip_prefix("pc:")
                .and_then(|pc| pc.parse::<u32>().ok())
        {
            let byte_len = self
                .opcodes
                .get(&instruction.instruction)
                .map_or(1, |opcode| 1 + immediate_byte_len(opcode));
            return PcRange::new(start, start.saturating_add(byte_len));
        }
        PcRange::new(instruction.index, instruction.index.saturating_add(1))
    }

    fn source_candidates(&self, instruction: &OriginExportKey) -> SourceCandidateResult {
        if let Some(cached) = self
            .source_candidate_cache
            .borrow()
            .get(instruction)
            .cloned()
        {
            return cached;
        }
        self.source_candidate_walks
            .set(self.source_candidate_walks.get() + 1);
        let exact_origins = self
            .semantic_index
            .source_candidates_for_instruction(instruction, TraceReachabilityPolicy::ExactOnly)
            .into_iter()
            .collect();
        let mut result = SourceCandidateResult {
            exact_origins,
            ..SourceCandidateResult::default()
        };
        if self.source_attribution_origin(instruction) {
            result.exact_origins.insert(instruction.clone());
        }

        result.generated_origins = self
            .semantic_index
            .source_candidates_for_instruction(
                instruction,
                TraceReachabilityPolicy::ExactPlusSynthetic,
            )
            .into_iter()
            .filter(|origin| !result.exact_origins.contains(origin))
            .collect();

        let mut explanation_frontier = self
            .semantic_index
            .reachable_targets(instruction, TraceReachabilityPolicy::ExactPlusSynthetic);
        explanation_frontier.insert(instruction.clone());
        for current in explanation_frontier {
            for edge in self.outgoing_edges.get(&current).into_iter().flatten() {
                match edge.traversal_class() {
                    OriginEdgeTraversalClass::Synthetic => {
                        result.synthetic_reasons.insert("SyntheticFor".to_string());
                    }
                    OriginEdgeTraversalClass::Contextual
                        if edge.is_backend_prepared_semantic_edge() =>
                    {
                        result
                            .synthetic_reasons
                            .insert("BackendPrepared".to_string());
                    }
                    OriginEdgeTraversalClass::Unmapped => {
                        result.saw_unmapped = true;
                    }
                    _ => {}
                }
            }
        }

        self.source_candidate_cache
            .borrow_mut()
            .insert(instruction.clone(), result.clone());
        result
    }

    fn source_attribution_origin(&self, origin: &OriginExportKey) -> bool {
        is_precise_source_candidate(origin) && self.source_spans.contains_key(origin)
    }

    fn classification(
        &self,
        source_candidates: &SourceCandidateResult,
    ) -> (InstructionClassification, Option<String>) {
        match source_candidates.exact_origins.len() {
            1 => (InstructionClassification::SourceMapped, None),
            n if n > 1 => (InstructionClassification::Ambiguous, None),
            _ if let Some(reason) = source_candidates.synthetic_reasons.iter().next() => {
                (InstructionClassification::Synthetic, Some(reason.clone()))
            }
            _ if source_candidates.saw_unmapped => (
                InstructionClassification::Unmapped,
                Some("Unmapped".to_string()),
            ),
            _ => (
                InstructionClassification::Unmapped,
                Some("NoSourceAttributionEvidence".to_string()),
            ),
        }
    }

    fn locations(&self) -> Vec<DebugLocationRange> {
        self.facts
            .iter()
            .filter_map(|fact| {
                if let TraceFact::LocationRange(location) = fact {
                    Some(debug_location(location))
                } else {
                    None
                }
            })
            .collect()
    }

    fn gas(&self) -> Vec<DebugGasRecord> {
        let mut records = BTreeMap::new();
        let mut canonical_static_sites = BTreeSet::new();
        for fact in self.facts {
            if let TraceFact::StaticGas(static_gas) = fact {
                let site = static_gas_site(&static_gas.instruction, static_gas.schedule.as_str());
                canonical_static_sites.insert(site.clone());
                records.insert(site, debug_static_gas(static_gas));
            }
        }
        for fact in self.facts {
            if let TraceFact::GasCost(gas_cost) = fact
                && gas_cost.gas_kind == GasKind::OpcodeStatic
            {
                let site = static_gas_site(&gas_cost.subject, gas_cost.schedule.as_str());
                if !canonical_static_sites.contains(&site) {
                    records
                        .entry(site)
                        .or_insert_with(|| debug_legacy_static_gas(gas_cost));
                }
            }
        }
        records.into_values().collect()
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
struct SourceCandidateResult {
    exact_origins: BTreeSet<OriginExportKey>,
    generated_origins: BTreeSet<OriginExportKey>,
    synthetic_reasons: BTreeSet<String>,
    saw_unmapped: bool,
}

impl SourceCandidateResult {
    fn all_origins(self) -> Vec<OriginExportKey> {
        let mut origins = self.exact_origins;
        origins.extend(self.generated_origins);
        origins.into_iter().collect()
    }
}

fn is_precise_source_candidate(origin: &OriginExportKey) -> bool {
    origin.kind() != "code.object" && origin.kind() != "source.file"
}

fn debug_code_object(code_object: &CodeObjectFact) -> DebugCodeObject {
    DebugCodeObject {
        key: code_object.code_object.clone(),
        kind: code_object.kind,
        owner_function_or_contract: code_object.owner_function_or_contract.clone(),
        target: code_object.target.clone(),
        code_hash: code_object.code_hash.clone(),
    }
}

fn debug_location(location: &LocationRangeFact) -> DebugLocationRange {
    DebugLocationRange {
        subject: location.subject.clone(),
        code_object: location.code_object.clone(),
        pc_range: location.pc_range,
        location: wire_enum_label(&location.location),
        reason: wire_enum_label(&location.reason),
        confidence: wire_enum_label(&location.confidence),
    }
}

fn debug_static_gas(static_gas: &StaticGasFact) -> DebugGasRecord {
    DebugGasRecord {
        instruction: static_gas.instruction.clone(),
        schedule: static_gas.schedule.to_string(),
        gas: static_gas.base_cost,
        kind: "opcode_static".to_string(),
        confidence: wire_enum_label(&static_gas.confidence),
    }
}

fn debug_legacy_static_gas(gas_cost: &GasCostFact) -> DebugGasRecord {
    DebugGasRecord {
        instruction: gas_cost.subject.clone(),
        schedule: gas_cost.schedule.to_string(),
        gas: gas_cost.gas,
        kind: wire_enum_label(&gas_cost.gas_kind),
        confidence: wire_enum_label(&gas_cost.confidence),
    }
}

fn static_gas_site(instruction: &OriginExportKey, schedule: &str) -> (OriginExportKey, String) {
    (instruction.clone(), schedule.to_string())
}

fn immediate_byte_len(opcode: &OpcodeFact) -> u32 {
    opcode
        .immediate
        .as_deref()
        .and_then(|value| value.strip_prefix("0x"))
        .map_or(0, |hex| (hex.len() / 2) as u32)
}

#[cfg(test)]
mod tests {
    use common::origin::OriginExportKey;
    use trace_facts::{
        CodeObjectKind, CompilerPhase, EvmSchedule, FunctionFact, InstructionFact, OriginEdgeFact,
        OriginEdgeLabel, OriginNodeFact, OriginNodeKind, PcRange, SourceFileFact, SourceSpanFact,
        StaticGasFact, TraceBundle, TraceFact, TraceMetadata, TraceSnapshot, TraceValidator,
    };

    use super::{AttributionConfidence, DebugBundle, DebugFactIndex, InstructionClassification};

    fn key(kind: &str, owner: &str, local: &str) -> OriginExportKey {
        OriginExportKey::try_from_raw_parts(kind, owner, local).unwrap()
    }

    fn node(key: OriginExportKey) -> TraceFact {
        let kind = OriginNodeKind::new(key.kind());
        TraceFact::OriginNode(OriginNodeFact::new(key, kind))
    }

    fn snapshot(facts: Vec<TraceFact>) -> TraceSnapshot {
        TraceSnapshot::new(TraceBundle::new(
            TraceMetadata::compiler_emitted(
                "abc123",
                "evm/sonatina",
                vec!["fe".to_string(), "dev".to_string(), "trace".to_string()],
                "src/main.fe",
                vec![],
            ),
            facts,
        ))
        .unwrap()
    }

    fn source_file_and_span(
        source_file: OriginExportKey,
        source_expr: OriginExportKey,
    ) -> Vec<TraceFact> {
        vec![
            node(source_file.clone()),
            node(source_expr.clone()),
            TraceFact::SourceFile(SourceFileFact::new(
                source_file.clone(),
                "file:///src/main.fe",
                "src/main.fe",
                "blake3:0000000000000000000000000000000000000000000000000000000000001234",
                Some(0),
            )),
            TraceFact::SourceSpan(SourceSpanFact::new(
                source_expr,
                source_file,
                10,
                13,
                1,
                10,
                1,
                13,
            )),
        ]
    }

    #[test]
    fn debug_bundle_does_not_promote_contextual_bytecode_frontend_edge() {
        let source_file = key("source.file", "demo", "src/main.fe");
        let source_expr = key("hir.expr", "demo", "expr:add");
        let function = key("bytecode.function", "demo", "runtime");
        let instruction = key("bytecode.pc", "demo", "pc:4");
        let mut facts = source_file_and_span(source_file, source_expr.clone());
        facts.extend([
            node(function.clone()),
            node(instruction.clone()),
            TraceFact::Instruction(InstructionFact::new(
                instruction.clone(),
                function,
                0,
                "ADD",
            )),
            TraceFact::OriginEdge(OriginEdgeFact::new(
                instruction,
                source_expr,
                OriginEdgeLabel::LoweredFrom,
                Some(CompilerPhase::BytecodeEmission),
            )),
        ]);
        let bundle = DebugBundle::from_snapshot(&snapshot(facts));

        assert_eq!(
            bundle.instructions[0].classification,
            InstructionClassification::Unmapped
        );
        assert_eq!(bundle.instructions[0].primary_source, None);
        assert!(bundle.instructions[0].all_origins.is_empty());
    }

    #[test]
    fn debug_bundle_does_not_promote_prepared_bytecode_without_postopt_lineage() {
        let source_file = key("source.file", "demo", "src/main.fe");
        let source_expr = key("hir.expr", "demo", "expr:add");
        let postopt = key("sonatina.postopt.inst", "demo", "inst:7");
        let prepared = key("sonatina.evm.prepared.inst", "demo", "inst:7");
        let vcode = key("evm.vcode.inst", "demo", "inst:7");
        let function = key("bytecode.function", "demo", "runtime");
        let instruction = key("bytecode.pc", "demo", "pc:4");
        let mut facts = source_file_and_span(source_file, source_expr.clone());
        facts.extend([
            node(postopt.clone()),
            node(prepared.clone()),
            node(vcode.clone()),
            node(function.clone()),
            node(instruction.clone()),
            TraceFact::Instruction(InstructionFact::new(
                instruction.clone(),
                function,
                0,
                "ADD",
            )),
            TraceFact::OriginEdge(OriginEdgeFact::new(
                postopt,
                source_expr,
                OriginEdgeLabel::LoweredFrom,
                Some(CompilerPhase::SonatinaPostOpt),
            )),
            TraceFact::OriginEdge(OriginEdgeFact::new(
                instruction,
                vcode.clone(),
                OriginEdgeLabel::EmittedFrom,
                Some(CompilerPhase::BytecodeEmission),
            )),
            TraceFact::OriginEdge(OriginEdgeFact::new(
                vcode,
                prepared,
                OriginEdgeLabel::LoweredFrom,
                Some(CompilerPhase::BytecodeEmission),
            )),
        ]);
        let bundle = DebugBundle::from_snapshot(&snapshot(facts));

        assert_eq!(
            bundle.instructions[0].classification,
            InstructionClassification::Unmapped
        );
        assert_eq!(bundle.instructions[0].primary_source, None);
        assert!(bundle.instructions[0].all_origins.is_empty());
    }

    #[test]
    fn debug_bundle_maps_instruction_to_primary_source_without_inventing_identity() {
        let source_file = key("source.file", "demo", "src/main.fe");
        let source_expr = key("hir.expr", "demo", "expr:add");
        let code_object = key("code.object", "demo", "runtime");
        let function = key("bytecode.function", "demo", "runtime");
        let instruction = key("bytecode.pc", "demo", "pc:4");

        let facts = vec![
            node(source_file.clone()),
            node(source_expr.clone()),
            node(code_object.clone()),
            node(function.clone()),
            node(instruction.clone()),
            TraceFact::SourceFile(SourceFileFact::new(
                source_file.clone(),
                "file:///src/main.fe",
                "src/main.fe",
                "blake3:0000000000000000000000000000000000000000000000000000000000001234",
                Some(0),
            )),
            TraceFact::SourceSpan(SourceSpanFact::new(
                source_expr.clone(),
                source_file.clone(),
                10,
                13,
                1,
                10,
                1,
                13,
            )),
            TraceFact::SourceSpan(SourceSpanFact::new(
                code_object.clone(),
                source_file,
                0,
                100,
                1,
                1,
                9,
                1,
            )),
            TraceFact::CodeObject(trace_facts::CodeObjectFact::new(
                code_object.clone(),
                CodeObjectKind::EvmRuntimeBytecode,
                Some(function.clone()),
                "evm/sonatina",
                Some(
                    "blake3:000000000000000000000000000000000000000000000000000000000000beef"
                        .to_string(),
                ),
            )),
            TraceFact::Function(FunctionFact::new(
                function.clone(),
                "runtime",
                None,
                Some(code_object.clone()),
            )),
            TraceFact::Instruction(InstructionFact::new(
                instruction.clone(),
                function,
                0,
                "ADD",
            )),
            TraceFact::OriginEdge(OriginEdgeFact::new(
                instruction.clone(),
                code_object.clone(),
                OriginEdgeLabel::EmittedFrom,
                None,
            )),
            TraceFact::OriginEdge(OriginEdgeFact::new(
                instruction.clone(),
                source_expr.clone(),
                OriginEdgeLabel::LoweredFrom,
                None,
            )),
            TraceFact::StaticGas(StaticGasFact::new(
                instruction,
                EvmSchedule::new("cancun"),
                3,
                None,
            )),
        ];
        TraceValidator::validate(&facts).unwrap();
        let snapshot = TraceSnapshot::new(TraceBundle::new(
            TraceMetadata::compiler_emitted(
                "abc123",
                "evm/sonatina",
                vec!["fe".to_string(), "dev".to_string(), "trace".to_string()],
                "src/main.fe",
                vec![],
            ),
            facts,
        ))
        .unwrap();

        let bundle = DebugBundle::from_snapshot(&snapshot);

        assert_eq!(bundle.sources.len(), 1);
        assert_eq!(bundle.code_objects.len(), 1);
        assert_eq!(bundle.gas.len(), 1);
        assert_eq!(bundle.instructions[0].primary_source, Some(source_expr));
        assert!(
            bundle.instructions[0]
                .all_origins
                .iter()
                .all(|origin| origin.kind() != "code.object")
        );
        assert_eq!(
            bundle.instructions[0].classification,
            InstructionClassification::SourceMapped
        );
        assert_eq!(
            bundle.instructions[0].confidence,
            AttributionConfidence::High
        );
        assert_eq!(bundle.instructions[0].code_object, Some(code_object));
    }

    #[test]
    fn attribution_gap_reasons_survive_facts_bundle_and_attribution_details() {
        use trace_facts::{AttributionGapFact, AttributionGapReason};

        for reason in [
            AttributionGapReason::MissingProvenance,
            AttributionGapReason::NoMachineInst,
            AttributionGapReason::LabelOrFixupOnly,
            AttributionGapReason::Synthetic,
            AttributionGapReason::Unknown,
            AttributionGapReason::MissingPcMapEntry,
        ] {
            let source_file = key("source.file", "demo", "demo.fe");
            let text = "contract Demo {}\n";
            let contract = key("bytecode.contract", "demo", "Demo");
            let object = key("code.object", "demo", "runtime");
            let function = key("bytecode.function", "demo", "runtime");
            let instruction = key("bytecode.pc", "demo", "pc:0");
            let facts = vec![
                node(contract.clone()),
                node(object.clone()),
                node(function.clone()),
                node(instruction.clone()),
                node(source_file.clone()),
                TraceFact::SourceFile(
                    SourceFileFact::new(
                        source_file.clone(),
                        "file:///demo.fe",
                        "demo.fe",
                        format!("blake3:{}", blake3::hash(text.as_bytes()).to_hex()),
                        None,
                    )
                    .with_contents(text),
                ),
                TraceFact::SourceSpan(SourceSpanFact::new(
                    contract.clone(),
                    source_file,
                    0,
                    16,
                    1,
                    1,
                    1,
                    17,
                )),
                TraceFact::CodeObject(trace_facts::CodeObjectFact::new(
                    object.clone(),
                    CodeObjectKind::EvmRuntimeBytecode,
                    Some(contract),
                    "evm/sonatina",
                    None,
                )),
                TraceFact::Instruction(InstructionFact::new(
                    instruction.clone(),
                    function,
                    0,
                    "STOP",
                )),
                TraceFact::InstructionExtent(trace_facts::InstructionExtentFact::new(
                    instruction.clone(),
                    object,
                    PcRange::new(0, 1),
                    1,
                )),
                TraceFact::AttributionGap(AttributionGapFact::new(instruction, reason)),
            ];
            // Exercise the fact wire representation before projecting it.
            let facts = serde_json::from_slice(&serde_json::to_vec(&facts).unwrap()).unwrap();
            let bundle = DebugBundle::from_snapshot(&snapshot(facts));
            let expected = super::wire_enum_label(&reason);
            let debug = &bundle.instructions[0];
            assert_eq!(debug.classification, InstructionClassification::Unmapped);
            assert_eq!(
                debug.classification_reason.as_deref(),
                Some(expected.as_str())
            );
            assert!(debug.primary_source.is_none());
            let artifact = crate::ethdebug::emit_ethdebug_artifact(&bundle).unwrap();
            assert!(artifact.programs[0].instructions[0].context.is_none());
            let index = crate::ethdebug::ethdebug_origin_attribution_index(&bundle).unwrap();
            assert_eq!(index[0].classification_reason, debug.classification_reason);
            let encoded = serde_json::to_value(&index).unwrap();
            assert_eq!(encoded[0]["classification_reason"], expected);
            let original_hash = crate::ethdebug::ethdebug_origin_attribution_hash(&index);
            let mut tampered = index;
            tampered[0].classification_reason = None;
            assert_ne!(
                original_hash,
                crate::ethdebug::ethdebug_origin_attribution_hash(&tampered)
            );
        }
    }

    #[test]
    fn debug_bundle_marks_missing_source_as_unmapped() {
        let function = key("function", "demo", "main");
        let instruction = key("asm.inst", "demo", "inst:0");
        let facts = vec![
            node(function.clone()),
            node(instruction.clone()),
            TraceFact::Instruction(InstructionFact::new(instruction, function, 0, "mv")),
        ];
        let snapshot = TraceSnapshot::new(TraceBundle::new(
            TraceMetadata::compiler_emitted(
                "abc123",
                "riscv64",
                vec!["fe".to_string()],
                "main.fe",
                vec![],
            ),
            facts,
        ))
        .unwrap();

        let bundle = DebugBundle::from_snapshot(&snapshot);

        assert_eq!(
            bundle.instructions[0].classification,
            InstructionClassification::Unmapped
        );
        assert_eq!(bundle.instructions[0].primary_source, None);
        assert_eq!(
            bundle.instructions[0].classification_reason.as_deref(),
            Some("NoSourceAttributionEvidence")
        );
    }

    #[test]
    fn instruction_extent_wins_over_legacy_local_key_pc_parsing() {
        let code_object = key("code.object", "demo", "runtime");
        let function = key("bytecode.function", "demo", "runtime");
        let instruction = key("bytecode.pc", "demo", "pc:4");
        let facts = vec![
            node(code_object.clone()),
            node(function.clone()),
            node(instruction.clone()),
            TraceFact::CodeObject(trace_facts::CodeObjectFact::new(
                code_object.clone(),
                CodeObjectKind::EvmRuntimeBytecode,
                Some(function.clone()),
                "evm/sonatina",
                Some(
                    "blake3:000000000000000000000000000000000000000000000000000000000000beef"
                        .to_string(),
                ),
            )),
            TraceFact::Function(FunctionFact::new(function.clone(), "runtime", None, None)),
            TraceFact::Instruction(InstructionFact::new(
                instruction.clone(),
                function,
                0,
                "PUSH4",
            )),
            TraceFact::InstructionExtent(trace_facts::InstructionExtentFact::new(
                instruction,
                code_object.clone(),
                PcRange::new(99, 104),
                5,
            )),
        ];
        let bundle = DebugBundle::from_snapshot(&snapshot(facts));

        assert_eq!(bundle.instructions[0].pc_range, PcRange::new(99, 104));
        assert_eq!(bundle.instructions[0].code_object, Some(code_object));
    }

    #[test]
    fn unmapped_edge_stays_unmapped_without_source_attribution() {
        let source_file = key("source.file", "demo", "src/main.fe");
        let source_expr = key("hir.expr", "demo", "expr:add");
        let function = key("bytecode.function", "demo", "runtime");
        let instruction = key("bytecode.pc", "demo", "pc:4");
        let mut facts = source_file_and_span(source_file, source_expr.clone());
        facts.extend([
            node(function.clone()),
            node(instruction.clone()),
            TraceFact::Instruction(InstructionFact::new(
                instruction.clone(),
                function,
                0,
                "ADD",
            )),
            TraceFact::OriginEdge(OriginEdgeFact::new(
                instruction,
                source_expr,
                OriginEdgeLabel::Unmapped,
                None,
            )),
        ]);
        let bundle = DebugBundle::from_snapshot(&snapshot(facts));

        assert_eq!(
            bundle.instructions[0].classification,
            InstructionClassification::Unmapped
        );
        assert_eq!(
            bundle.instructions[0].classification_reason.as_deref(),
            Some("Unmapped")
        );
        assert_eq!(bundle.instructions[0].primary_source, None);
        assert!(bundle.instructions[0].all_origins.is_empty());
    }

    #[test]
    fn synthetic_edge_is_synthetic_with_reason_and_source_cause() {
        let source_file = key("source.file", "demo", "src/main.fe");
        let source_expr = key("hir.expr", "demo", "expr:add");
        let function = key("bytecode.function", "demo", "runtime");
        let instruction = key("bytecode.pc", "demo", "pc:4");
        let mut facts = source_file_and_span(source_file, source_expr.clone());
        facts.extend([
            node(function.clone()),
            node(instruction.clone()),
            TraceFact::Instruction(InstructionFact::new(
                instruction.clone(),
                function,
                0,
                "DUP1",
            )),
            TraceFact::OriginEdge(OriginEdgeFact::new(
                instruction,
                source_expr.clone(),
                OriginEdgeLabel::SyntheticFor,
                None,
            )),
        ]);
        let bundle = DebugBundle::from_snapshot(&snapshot(facts));

        assert_eq!(
            bundle.instructions[0].classification,
            InstructionClassification::Synthetic
        );
        assert_eq!(
            bundle.instructions[0].classification_reason.as_deref(),
            Some("SyntheticFor")
        );
        assert_eq!(bundle.instructions[0].primary_source, None);
        assert_eq!(bundle.instructions[0].all_origins, vec![source_expr]);
    }

    #[test]
    fn exact_source_mapping_wins_over_generated_explanation() {
        let source_file = key("source.file", "demo", "src/main.fe");
        let exact_source = key("hir.expr", "demo", "expr:exact");
        let generated_source = key("hir.expr", "demo", "expr:generated");
        let function = key("bytecode.function", "demo", "runtime");
        let instruction = key("bytecode.pc", "demo", "pc:4");
        let facts = vec![
            node(source_file.clone()),
            node(exact_source.clone()),
            node(generated_source.clone()),
            node(function.clone()),
            node(instruction.clone()),
            TraceFact::SourceFile(SourceFileFact::new(
                source_file.clone(),
                "file:///src/main.fe",
                "src/main.fe",
                "blake3:0000000000000000000000000000000000000000000000000000000000001234",
                Some(0),
            )),
            TraceFact::SourceSpan(SourceSpanFact::new(
                exact_source.clone(),
                source_file.clone(),
                10,
                13,
                1,
                10,
                1,
                13,
            )),
            TraceFact::SourceSpan(SourceSpanFact::new(
                generated_source.clone(),
                source_file,
                20,
                24,
                2,
                1,
                2,
                5,
            )),
            TraceFact::Instruction(InstructionFact::new(
                instruction.clone(),
                function,
                0,
                "DUP1",
            )),
            TraceFact::OriginEdge(OriginEdgeFact::new(
                instruction.clone(),
                exact_source.clone(),
                OriginEdgeLabel::LoweredFrom,
                None,
            )),
            TraceFact::OriginEdge(OriginEdgeFact::new(
                instruction,
                generated_source.clone(),
                OriginEdgeLabel::SyntheticFor,
                None,
            )),
        ];
        let bundle = DebugBundle::from_snapshot(&snapshot(facts));

        assert_eq!(
            bundle.instructions[0].classification,
            InstructionClassification::SourceMapped
        );
        assert_eq!(bundle.instructions[0].primary_source, Some(exact_source));
        assert_eq!(bundle.instructions[0].classification_reason, None);
        assert!(
            bundle.instructions[0]
                .all_origins
                .contains(&generated_source)
        );
    }

    #[test]
    fn explicit_backend_gap_prevents_exact_source_promotion() {
        let source = key("hir.expr", "demo", "expr:add");
        let function = key("bytecode.function", "demo", "runtime");
        let instruction = key("bytecode.pc", "demo", "pc:0");
        let mut facts = source_file_and_span(key("source.file", "demo", "main.fe"), source.clone());
        facts.extend([
            node(function.clone()),
            node(instruction.clone()),
            TraceFact::Instruction(InstructionFact::new(
                instruction.clone(),
                function,
                0,
                "ADD",
            )),
            TraceFact::OriginEdge(OriginEdgeFact::new(
                instruction.clone(),
                source,
                OriginEdgeLabel::LoweredFrom,
                None,
            )),
            TraceFact::AttributionGap(trace_facts::AttributionGapFact::new(
                instruction,
                trace_facts::AttributionGapReason::MissingProvenance,
            )),
        ]);
        let bundle = DebugBundle::from_snapshot(&snapshot(facts));
        assert_eq!(
            bundle.instructions[0].classification,
            InstructionClassification::Unmapped
        );
        assert_eq!(
            bundle.instructions[0].confidence,
            AttributionConfidence::Unmapped
        );
        assert_eq!(bundle.instructions[0].primary_source, None);
        assert_eq!(
            bundle.instructions[0].classification_reason.as_deref(),
            Some("missing_provenance")
        );
    }

    #[test]
    fn exact_revisit_upgrades_source_reached_first_by_generated_edge() {
        let source_file = key("source.file", "demo", "src/main.fe");
        let source_expr = key("hir.expr", "demo", "expr:add");
        let function = key("bytecode.function", "demo", "runtime");
        let instruction = key("bytecode.pc", "demo", "pc:4");
        let mut facts = source_file_and_span(source_file, source_expr.clone());
        facts.extend([
            node(function.clone()),
            node(instruction.clone()),
            TraceFact::Instruction(InstructionFact::new(
                instruction.clone(),
                function,
                0,
                "ADD",
            )),
            TraceFact::OriginEdge(OriginEdgeFact::new(
                instruction.clone(),
                source_expr.clone(),
                OriginEdgeLabel::SyntheticFor,
                None,
            )),
            TraceFact::OriginEdge(OriginEdgeFact::new(
                instruction,
                source_expr.clone(),
                OriginEdgeLabel::LoweredFrom,
                None,
            )),
        ]);
        let bundle = DebugBundle::from_snapshot(&snapshot(facts));

        assert_eq!(
            bundle.instructions[0].classification,
            InstructionClassification::SourceMapped
        );
        assert_eq!(
            bundle.instructions[0].primary_source,
            Some(source_expr.clone())
        );
        assert_eq!(bundle.instructions[0].all_origins, vec![source_expr]);
    }

    #[test]
    fn repeated_source_candidate_query_hits_cache() {
        let source_file = key("source.file", "demo", "src/main.fe");
        let source_expr = key("hir.expr", "demo", "expr:add");
        let function = key("bytecode.function", "demo", "runtime");
        let instruction = key("bytecode.pc", "demo", "pc:4");
        let mut facts = source_file_and_span(source_file, source_expr.clone());
        facts.extend([
            node(function.clone()),
            node(instruction.clone()),
            TraceFact::Instruction(InstructionFact::new(
                instruction.clone(),
                function,
                0,
                "ADD",
            )),
            TraceFact::OriginEdge(OriginEdgeFact::new(
                instruction.clone(),
                source_expr,
                OriginEdgeLabel::LoweredFrom,
                None,
            )),
        ]);
        let snapshot = snapshot(facts);
        let index = DebugFactIndex::new(&snapshot);

        assert_eq!(index.source_candidate_walks.get(), 0);
        assert_eq!(index.source_candidates(&instruction).exact_origins.len(), 1);
        assert_eq!(index.source_candidate_walks.get(), 1);
        assert_eq!(index.source_candidates(&instruction).exact_origins.len(), 1);
        assert_eq!(index.source_candidate_walks.get(), 1);
        assert_eq!(index.source_candidate_cache.borrow().len(), 1);
    }
}
