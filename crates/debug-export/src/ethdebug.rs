use std::collections::{BTreeMap, BTreeSet};

use common::origin::OriginExportKey;
use serde::{Deserialize, Deserializer, Serialize};
use serde_json::{Map, Value};
use trace_facts::CodeObjectKind;
use url::Url;

use crate::model::{
    AttributionConfidence, DebugBundle, DebugCodeObject, DebugInstruction, DebugSourceFile,
    DebugSourceSpan, InstructionClassification,
};

/// The ethdebug specification version of the emitted document.
pub const ETHDEBUG_SCHEMA_VERSION: &str = "0.1.0-draft.3";
const ETHDEBUG_INFO_SCHEMA: &str = "ethdebug/format/info";

const ORIGIN_ATTRIBUTION_HASH_DOMAIN: &[u8] = b"fe-ethdebug-origin-attribution-v2\0";
const EVM_BYTECODE_INSTRUCTION_KIND: &str = "bytecode.pc";

/// An `ethdebug/format/info` document.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugArtifact {
    pub ethdebug: EthdebugStamp,
    pub compilation: EthdebugCompilation,
    pub programs: Vec<EthdebugProgram>,
    pub types: Map<String, Value>,
    pub pointers: Map<String, Value>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugStamp {
    pub schema: String,
    pub version: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugCompilation {
    pub id: String,
    pub compiler: EthdebugCompiler,
    pub sources: Vec<EthdebugSourceMaterial>,
}

/// What `fe dev debug emit` knows about an info document beyond the document
/// itself: Fe's per-instruction attribution and the identities that the
/// ethdebug schemas have no place for.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct EthdebugAttribution {
    pub origin_attribution_hash: String,
    pub sources: Vec<EthdebugSourceIdentity>,
    pub programs: Vec<EthdebugProgramIdentity>,
    pub instruction_origin_index: Vec<EthdebugOriginAttribution>,
}

/// An info document and the attribution that accompanies it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct EthdebugExport {
    pub document: EthdebugArtifact,
    pub attribution: EthdebugAttribution,
}

/// The Fe-side identity of one entry of `compilation.sources`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugSourceIdentity {
    pub id: u32,
    pub uri: String,
    pub content_hash: String,
}

/// The Fe-side identity of one entry of `programs`. `id` is the key of the
/// code object, which `EthdebugOriginAttribution::code_object` refers to.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugProgramIdentity {
    pub id: String,
    pub contract: String,
    pub environment: EthdebugEnvironment,
    #[serde(
        default,
        deserialize_with = "deserialize_present_option",
        skip_serializing_if = "Option::is_none"
    )]
    pub bytecode_hash: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugOriginAttribution {
    pub instruction_key: String,
    pub code_object: String,
    pub pc_start: u32,
    pub pc_end: u32,
    pub primary_source: Option<String>,
    pub all_origins: Vec<String>,
    pub classification: InstructionClassification,
    pub classification_reason: Option<String>,
    pub confidence: AttributionConfidence,
}

impl EthdebugOriginAttribution {
    pub fn has_consistent_reason(&self) -> bool {
        match (self.classification, self.classification_reason.as_deref()) {
            (
                InstructionClassification::SourceMapped | InstructionClassification::Ambiguous,
                None,
            ) => true,
            (InstructionClassification::Synthetic, Some("SyntheticFor" | "BackendPrepared")) => {
                true
            }
            (
                InstructionClassification::Unmapped,
                Some("Unmapped" | "NoSourceAttributionEvidence"),
            ) => true,
            (InstructionClassification::Unmapped, Some(reason)) => {
                serde_json::from_value::<trace_facts::AttributionGapReason>(Value::String(
                    reason.to_string(),
                ))
                .is_ok()
            }
            _ => false,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugCompiler {
    pub name: String,
    pub version: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugSourceMaterial {
    pub id: u32,
    pub path: String,
    pub language: String,
    pub contents: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugProgram {
    pub compilation: EthdebugCompilationReference,
    pub contract: EthdebugContract,
    pub environment: EthdebugEnvironment,
    pub instructions: Vec<EthdebugInstruction>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugCompilationReference {
    pub id: String,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum EthdebugEnvironment {
    Call,
    Create,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugContract {
    pub name: String,
    pub definition: EthdebugSourceRange,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugInstruction {
    pub offset: u32,
    pub operation: EthdebugOperation,
    #[serde(
        default,
        deserialize_with = "deserialize_present_option",
        skip_serializing_if = "Option::is_none"
    )]
    pub context: Option<EthdebugInstructionContext>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugOperation {
    pub mnemonic: String,
    #[serde(
        default,
        deserialize_with = "deserialize_present_option",
        skip_serializing_if = "Option::is_none"
    )]
    pub arguments: Option<Vec<String>>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugInstructionContext {
    pub code: EthdebugSourceRange,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugSourceRange {
    pub source: EthdebugReference,
    pub range: EthdebugByteRange,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugReference {
    pub id: u32,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct EthdebugByteRange {
    pub offset: u32,
    pub length: u32,
}

/// Optional wire fields are omitted when absent. If they are present, require
/// the declared value type instead of accepting JSON `null`, which would be
/// outside the ethdebug schema while still deserializing to `None` by default.
fn deserialize_present_option<'de, D, T>(deserializer: D) -> Result<Option<T>, D::Error>
where
    D: Deserializer<'de>,
    T: Deserialize<'de>,
{
    T::deserialize(deserializer).map(Some)
}

/// The info document for `bundle`, without its attribution.
pub fn emit_ethdebug_artifact(bundle: &DebugBundle) -> Result<EthdebugArtifact, String> {
    emit_ethdebug_export(bundle).map(|export| export.document)
}

pub fn emit_ethdebug_export(bundle: &DebugBundle) -> Result<EthdebugExport, String> {
    let projected_instructions = projected_ethdebug_instructions(bundle)?;
    let attribution_index = origin_attribution_index(&projected_instructions);
    let mut instruction_keys = BTreeSet::new();
    for entry in &attribution_index {
        if !instruction_keys.insert(entry.instruction_key.as_str()) {
            return Err(format!(
                "duplicate ethdebug instruction key {}",
                entry.instruction_key
            ));
        }
    }
    let (source_rows, source_ids) = source_registry(bundle);
    let spans = bundle
        .source_spans
        .iter()
        .map(|span| (span.origin.clone(), span))
        .collect::<BTreeMap<_, _>>();

    let mut sources = Vec::new();
    let mut source_identities = Vec::new();
    for source in source_rows {
        let id = *source_ids.get(&source.file_key).unwrap_or(&0);
        sources.push(EthdebugSourceMaterial {
            id,
            path: source_filesystem_path(source),
            language: "Fe".to_string(),
            contents: source_contents(source)?.to_string(),
        });
        source_identities.push(EthdebugSourceIdentity {
            id,
            uri: source.uri.clone(),
            content_hash: source.content_hash.clone(),
        });
    }
    let compilation = EthdebugCompilation {
        id: bundle.trace_hash.clone(),
        compiler: EthdebugCompiler {
            name: "fe".to_string(),
            version: bundle.compiler.commit.clone(),
        },
        sources,
    };

    let code_objects = evm_code_objects(bundle);
    let mut programs = Vec::new();
    let mut program_identities = Vec::new();
    for code_object in code_objects {
        let instructions = projected_instructions
            .iter()
            .filter(|projected| projected.code_object == &code_object.key)
            .map(|projected| projected.instruction)
            .collect::<Vec<_>>();
        if instructions.is_empty() {
            continue;
        }
        let contract = owning_contract(code_object)?;
        let contract_name = contract.local_key().to_string();
        let definition = contract_definition(contract, &spans, &source_ids)?;
        let environment = environment_for(code_object);
        programs.push(program_for_instructions(
            &compilation.id,
            environment,
            &contract_name,
            definition,
            instructions,
            &spans,
            &source_ids,
        ));
        program_identities.push(EthdebugProgramIdentity {
            id: code_object.key.canonical_storage_key(),
            contract: contract_name,
            environment,
            bytecode_hash: code_object.code_hash.clone(),
        });
    }

    let document = EthdebugArtifact {
        ethdebug: EthdebugStamp {
            schema: ETHDEBUG_INFO_SCHEMA.to_string(),
            version: ETHDEBUG_SCHEMA_VERSION.to_string(),
        },
        compilation,
        programs,
        types: Map::new(),
        pointers: Map::new(),
    };
    validate_ethdebug_artifact(&document)?;
    Ok(EthdebugExport {
        document,
        attribution: EthdebugAttribution {
            origin_attribution_hash: ethdebug_origin_attribution_hash(&attribution_index),
            sources: source_identities,
            programs: program_identities,
            instruction_origin_index: attribution_index,
        },
    })
}

pub fn validate_ethdebug_artifact(artifact: &EthdebugArtifact) -> Result<(), String> {
    if artifact.ethdebug.schema != ETHDEBUG_INFO_SCHEMA {
        return Err(format!(
            "unsupported ethdebug schema {}; expected {ETHDEBUG_INFO_SCHEMA}",
            artifact.ethdebug.schema
        ));
    }
    if artifact.ethdebug.version != ETHDEBUG_SCHEMA_VERSION {
        return Err(format!(
            "unsupported ethdebug version {}; expected {ETHDEBUG_SCHEMA_VERSION}",
            artifact.ethdebug.version
        ));
    }
    if artifact.compilation.id.trim().is_empty() {
        return Err("ethdebug compilation id is empty".to_string());
    }
    if artifact.compilation.compiler.name.trim().is_empty()
        || artifact.compilation.compiler.version.trim().is_empty()
    {
        return Err("ethdebug compiler identity is incomplete".to_string());
    }
    let mut sources = BTreeMap::new();
    for source in &artifact.compilation.sources {
        if sources
            .insert(source.id, source.contents.as_str())
            .is_some()
        {
            return Err(format!("duplicate ethdebug source id {}", source.id));
        }
        if source.path.trim().is_empty() || source.language.trim().is_empty() {
            return Err(format!("ethdebug source {} is incomplete", source.id));
        }
    }
    if !artifact.types.is_empty() || !artifact.pointers.is_empty() {
        return Err(
            "ethdebug `types` and `pointers` are not checked by this command yet, so they must be empty"
                .to_string(),
        );
    }
    if artifact.programs.is_empty() {
        return Err("ethdebug artifact has no programs".to_string());
    }
    let mut programs = BTreeSet::new();
    for program in &artifact.programs {
        let label = format!(
            "{} ({})",
            program.contract.name,
            match program.environment {
                EthdebugEnvironment::Call => "call",
                EthdebugEnvironment::Create => "create",
            }
        );
        if program.contract.name.trim().is_empty() {
            return Err("ethdebug program has no contract name".to_string());
        }
        if !programs.insert((program.contract.name.as_str(), program.environment)) {
            return Err(format!("duplicate ethdebug program {label}"));
        }
        if program.compilation.id != artifact.compilation.id {
            return Err(format!(
                "ethdebug program {label} refers to compilation {}, not {}",
                program.compilation.id, artifact.compilation.id
            ));
        }
        check_source_range(
            &format!("contract definition of ethdebug program {label}"),
            &sources,
            &program.contract.definition,
        )?;
        if program.instructions.is_empty() {
            return Err(format!("ethdebug program {label} has no instructions"));
        }
        let mut previous_offset = None;
        for instruction in &program.instructions {
            if previous_offset.is_some_and(|previous| instruction.offset <= previous) {
                return Err(format!(
                    "ethdebug instruction offset {} in {label} does not increase",
                    instruction.offset
                ));
            }
            previous_offset = Some(instruction.offset);
            check_operation(instruction)?;
            if let Some(context) = &instruction.context {
                check_source_range(
                    &format!("ethdebug instruction {}", instruction.offset),
                    &sources,
                    &context.code,
                )?;
            }
        }
    }
    Ok(())
}

/// A `PUSHn` carries its `n` immediate bytes as the one argument, as a
/// `0x`-prefixed hex string; no other operation has arguments.
fn check_operation(instruction: &EthdebugInstruction) -> Result<(), String> {
    let operation = &instruction.operation;
    let offset = instruction.offset;
    if operation.mnemonic.trim().is_empty() {
        return Err(format!(
            "ethdebug instruction {offset} has an empty mnemonic"
        ));
    }
    // A `PUSH` mnemonic is `PUSH0` to `PUSH32` with a plain decimal width: no
    // sign and no leading zero. `PUSH0` has no immediate.
    let push_width = match operation.mnemonic.strip_prefix("PUSH") {
        None => None,
        Some(width) => {
            let plain = !width.is_empty()
                && width.bytes().all(|byte| byte.is_ascii_digit())
                && (width == "0" || !width.starts_with('0'));
            match width.parse::<usize>() {
                Ok(width) if plain && width <= 32 => Some(width).filter(|width| *width > 0),
                _ => {
                    return Err(format!(
                        "ethdebug instruction {offset} has mnemonic {}, which is not PUSH0 to PUSH32",
                        operation.mnemonic
                    ));
                }
            }
        }
    };
    match (push_width, operation.arguments.as_deref()) {
        (None, None) => Ok(()),
        (None, Some(_)) => Err(format!(
            "ethdebug instruction {offset} ({}) must not have arguments",
            operation.mnemonic
        )),
        (Some(_), None) => Err(format!(
            "ethdebug instruction {offset} ({}) has no immediate argument",
            operation.mnemonic
        )),
        (Some(width), Some([argument])) => {
            let is_immediate = argument.strip_prefix("0x").is_some_and(|digits| {
                digits.len() == 2 * width && digits.bytes().all(|byte| byte.is_ascii_hexdigit())
            });
            if is_immediate {
                Ok(())
            } else {
                Err(format!(
                    "ethdebug instruction {offset} ({}) has immediate {argument:?}, \
                     expected 0x followed by {} hex digits",
                    operation.mnemonic,
                    2 * width
                ))
            }
        }
        (Some(_), Some(_)) => Err(format!(
            "ethdebug instruction {offset} ({}) must have exactly one argument",
            operation.mnemonic
        )),
    }
}

/// The range must be non-empty, lie inside its source, and start and end on
/// UTF-8 boundaries (source ranges are byte ranges of the contents).
fn check_source_range(
    what: &str,
    sources: &BTreeMap<u32, &str>,
    range: &EthdebugSourceRange,
) -> Result<(), String> {
    let Some(contents) = sources.get(&range.source.id) else {
        return Err(format!(
            "{what} references missing source {}",
            range.source.id
        ));
    };
    if range.range.length == 0 {
        return Err(format!("{what} has an empty source range"));
    }
    let start = u64::from(range.range.offset);
    let end = start + u64::from(range.range.length);
    let on_boundary = |at: u64| {
        usize::try_from(at).is_ok_and(|at| at <= contents.len() && contents.is_char_boundary(at))
    };
    if !(on_boundary(start) && on_boundary(end)) {
        return Err(format!(
            "{what} has source range {start}..{end}, which is not a UTF-8 slice of source {} ({} bytes)",
            range.source.id,
            contents.len()
        ));
    }
    Ok(())
}

struct ProjectedEthdebugInstruction<'a> {
    instruction: &'a DebugInstruction,
    code_object: &'a OriginExportKey,
}

fn projected_ethdebug_instructions(
    bundle: &DebugBundle,
) -> Result<Vec<ProjectedEthdebugInstruction<'_>>, String> {
    reject_unsupported_code_objects(bundle)?;
    let instructions = bundle
        .instructions
        .iter()
        .filter(|instruction| instruction.key.kind() == EVM_BYTECODE_INSTRUCTION_KIND)
        .collect::<Vec<_>>();
    if instructions.is_empty() {
        return Err("debug bundle has no EVM bytecode instructions to export".to_string());
    }

    let emitted_code_objects = evm_code_objects(bundle)
        .into_iter()
        .map(|code_object| &code_object.key)
        .collect::<BTreeSet<_>>();
    if emitted_code_objects.is_empty() {
        return Err(
            "ethdebug export needs EVM code object facts: each program names its contract \
             and the contract's source definition"
                .to_string(),
        );
    }

    instructions
        .into_iter()
        .map(|instruction| {
            let Some(code_object) = instruction
                .code_object
                .as_ref()
                .filter(|code_object| emitted_code_objects.contains(code_object))
            else {
                return Err(format!(
                    "ethdebug instruction {} is not assigned to an emitted EVM code object",
                    instruction.key.canonical_storage_key()
                ));
            };
            Ok(ProjectedEthdebugInstruction {
                instruction,
                code_object,
            })
        })
        .collect()
}

fn origin_attribution_index(
    instructions: &[ProjectedEthdebugInstruction<'_>],
) -> Vec<EthdebugOriginAttribution> {
    instructions
        .iter()
        .map(|projected| {
            let instruction = projected.instruction;
            EthdebugOriginAttribution {
                instruction_key: instruction.key.canonical_storage_key(),
                code_object: projected.code_object.canonical_storage_key(),
                pc_start: instruction.pc_range.start,
                pc_end: instruction.pc_range.end,
                primary_source: instruction
                    .primary_source
                    .as_ref()
                    .map(OriginExportKey::canonical_storage_key),
                all_origins: instruction
                    .all_origins
                    .iter()
                    .map(OriginExportKey::canonical_storage_key)
                    .collect(),
                classification: instruction.classification,
                classification_reason: instruction.classification_reason.clone(),
                confidence: instruction.confidence,
            }
        })
        .collect()
}

pub fn ethdebug_origin_attribution_index(
    bundle: &DebugBundle,
) -> Result<Vec<EthdebugOriginAttribution>, String> {
    projected_ethdebug_instructions(bundle)
        .map(|instructions| origin_attribution_index(&instructions))
}

pub fn ethdebug_origin_attribution_hash(index: &[EthdebugOriginAttribution]) -> String {
    let encoded = serde_json::to_vec(index).expect("ethdebug attribution index should serialize");
    let mut hasher = blake3::Hasher::new();
    hasher.update(ORIGIN_ATTRIBUTION_HASH_DOMAIN);
    hasher.update(&encoded);
    format!("blake3:{}", hasher.finalize().to_hex())
}

/// The `path` of a source: the filesystem path of a `file:` URI, otherwise the
/// URI itself (such as `builtin-core:/src/abi.fe`), which keeps sources of the
/// same file name apart.
fn source_filesystem_path(source: &DebugSourceFile) -> String {
    Url::parse(&source.uri)
        .ok()
        .filter(|url| url.scheme() == "file")
        .and_then(|url| url.to_file_path().ok())
        .and_then(|path| path.to_str().map(str::to_owned))
        .unwrap_or_else(|| source.uri.clone())
}

/// The recorded source text, which must be the bytes that `content_hash`
/// covers. Source ranges index these bytes, so text that cannot be obtained
/// is an error rather than an empty string.
fn source_contents(source: &DebugSourceFile) -> Result<&str, String> {
    let Some(contents) = source.contents.as_deref() else {
        return Err(format!(
            "ethdebug source {} has no contents in the trace; emit the trace again with this compiler",
            source.uri
        ));
    };
    let hash = format!("blake3:{}", blake3::hash(contents.as_bytes()).to_hex());
    if hash != source.content_hash {
        return Err(format!(
            "contents of ethdebug source {} do not match its recorded content hash",
            source.uri
        ));
    }
    Ok(contents)
}

/// Canonical source registry: one row per distinct file, with every
/// `source.file` key aliased onto its row's id. Two keys minted for the same
/// underlying file (same content hash and same filesystem path, whether the
/// producer spelled it as a file URL or a bare path) must not produce two
/// registry rows, and neither key's references may dangle. Distinct files
/// with coincidentally identical content stay separate rows.
fn source_registry(
    bundle: &DebugBundle,
) -> (Vec<&DebugSourceFile>, BTreeMap<OriginExportKey, u32>) {
    let mut rows: Vec<&DebugSourceFile> = Vec::new();
    let mut row_by_identity: BTreeMap<(String, &str), usize> = BTreeMap::new();
    let mut row_by_key: BTreeMap<&OriginExportKey, usize> = BTreeMap::new();
    for source in &bundle.sources {
        if row_by_key.contains_key(&source.file_key) {
            continue;
        }
        let row = if source.content_hash.is_empty() {
            rows.push(source);
            rows.len() - 1
        } else {
            *row_by_identity
                .entry((source_filesystem_path(source), source.content_hash.as_str()))
                .or_insert_with(|| {
                    rows.push(source);
                    rows.len() - 1
                })
        };
        row_by_key.insert(&source.file_key, row);
    }

    let mut row_ids = Vec::with_capacity(rows.len());
    let mut used = BTreeSet::new();
    let mut next = 0u32;
    for row in &rows {
        let id = row
            .source_id
            .filter(|id| used.insert(*id))
            .unwrap_or_else(|| {
                while used.contains(&next) {
                    next = next.saturating_add(1);
                }
                let id = next;
                used.insert(id);
                next = next.saturating_add(1);
                id
            });
        row_ids.push(id);
    }

    let ids = row_by_key
        .into_iter()
        .map(|(key, row)| (key.clone(), row_ids[row]))
        .collect();
    (rows, ids)
}

/// Every EVM code object becomes a program: runtime bytecode as a call
/// environment, creation bytecode as a create environment. Creation objects
/// must not be silently dropped just because runtime objects exist.
fn evm_code_objects(bundle: &DebugBundle) -> Vec<&DebugCodeObject> {
    bundle
        .code_objects
        .iter()
        .filter(|code_object| {
            matches!(
                code_object.kind,
                CodeObjectKind::EvmRuntimeBytecode | CodeObjectKind::EvmCreationBytecode
            )
        })
        .collect()
}

fn reject_unsupported_code_objects(bundle: &DebugBundle) -> Result<(), String> {
    if let Some(code_object) = bundle.code_objects.iter().find(|code_object| {
        !matches!(
            code_object.kind,
            CodeObjectKind::EvmRuntimeBytecode | CodeObjectKind::EvmCreationBytecode
        )
    }) {
        return Err(format!(
            "ethdebug export does not support code object {} of kind {:?}",
            code_object.key.canonical_storage_key(),
            code_object.kind
        ));
    }
    Ok(())
}

fn program_for_instructions(
    compilation_id: &str,
    environment: EthdebugEnvironment,
    contract_name: &str,
    definition: EthdebugSourceRange,
    mut instructions: Vec<&DebugInstruction>,
    spans: &BTreeMap<OriginExportKey, &DebugSourceSpan>,
    source_ids: &BTreeMap<OriginExportKey, u32>,
) -> EthdebugProgram {
    instructions.sort_by_key(|instruction| instruction.pc_range.start);
    EthdebugProgram {
        compilation: EthdebugCompilationReference {
            id: compilation_id.to_string(),
        },
        contract: EthdebugContract {
            name: contract_name.to_string(),
            definition,
        },
        environment,
        instructions: instructions
            .into_iter()
            .map(|instruction| ethdebug_instruction(instruction, spans, source_ids))
            .collect(),
    }
}

fn ethdebug_instruction(
    instruction: &DebugInstruction,
    spans: &BTreeMap<OriginExportKey, &DebugSourceSpan>,
    source_ids: &BTreeMap<OriginExportKey, u32>,
) -> EthdebugInstruction {
    EthdebugInstruction {
        offset: instruction.pc_range.start,
        operation: EthdebugOperation {
            mnemonic: instruction.opcode_or_mnemonic.clone(),
            arguments: instruction
                .immediate
                .clone()
                .map(|immediate| vec![immediate]),
        },
        context: source_context(instruction, spans, source_ids),
    }
}

fn source_context(
    instruction: &DebugInstruction,
    spans: &BTreeMap<OriginExportKey, &DebugSourceSpan>,
    source_ids: &BTreeMap<OriginExportKey, u32>,
) -> Option<EthdebugInstructionContext> {
    if instruction.classification != InstructionClassification::SourceMapped
        || instruction.confidence != AttributionConfidence::High
    {
        return None;
    }
    let span = spans.get(instruction.primary_source.as_ref()?)?;
    source_range(span, source_ids).map(|code| EthdebugInstructionContext { code })
}

fn source_range(
    span: &DebugSourceSpan,
    source_ids: &BTreeMap<OriginExportKey, u32>,
) -> Option<EthdebugSourceRange> {
    Some(EthdebugSourceRange {
        source: EthdebugReference {
            id: *source_ids.get(&span.file)?,
        },
        range: EthdebugByteRange {
            offset: span.start_byte,
            length: span.end_byte.saturating_sub(span.start_byte),
        },
    })
}

/// The declaration range of the contract that owns `code_object`, as the
/// trace records it on the `bytecode.contract` origin.
fn contract_definition(
    contract: &OriginExportKey,
    spans: &BTreeMap<OriginExportKey, &DebugSourceSpan>,
    source_ids: &BTreeMap<OriginExportKey, u32>,
) -> Result<EthdebugSourceRange, String> {
    spans
        .get(contract)
        .and_then(|span| source_range(span, source_ids))
        .ok_or_else(|| {
            format!(
                "ethdebug contract `{}` has no source definition range in the trace",
                contract.local_key()
            )
        })
}

fn environment_for(code_object: &DebugCodeObject) -> EthdebugEnvironment {
    match code_object.kind {
        CodeObjectKind::EvmCreationBytecode => EthdebugEnvironment::Create,
        CodeObjectKind::EvmRuntimeBytecode => EthdebugEnvironment::Call,
        CodeObjectKind::NativeObject | CodeObjectKind::Unknown => {
            unreachable!("unsupported code objects are rejected before program projection")
        }
    }
}

fn owning_contract(code_object: &DebugCodeObject) -> Result<&OriginExportKey, String> {
    let contract = code_object
        .owner_function_or_contract
        .as_ref()
        .ok_or_else(|| {
            format!(
                "ethdebug code object `{}` has no explicit contract owner",
                code_object.key.canonical_storage_key()
            )
        })?;
    if contract.kind() != "bytecode.contract" {
        return Err(format!(
            "ethdebug code object `{}` owner `{}` is not a bytecode.contract",
            code_object.key.canonical_storage_key(),
            contract.canonical_storage_key()
        ));
    }
    if contract.local_key().trim().is_empty() {
        return Err(format!(
            "ethdebug code object `{}` has an empty contract name",
            code_object.key.canonical_storage_key()
        ));
    }
    Ok(contract)
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeSet;

    use common::origin::OriginExportKey;
    use serde_json::Value;
    use trace_facts::{CodeObjectKind, PcRange};

    use crate::model::{
        AttributionConfidence, AttributionPolicyVersion, CompilerInfo, DebugBundle,
        DebugCodeObject, DebugInstruction, DebugSourceFile, DebugSourceSpan,
        InstructionClassification,
    };

    use super::{
        ETHDEBUG_SCHEMA_VERSION, EVM_BYTECODE_INSTRUCTION_KIND, EthdebugArtifact,
        EthdebugEnvironment, emit_ethdebug_artifact, emit_ethdebug_export,
        ethdebug_origin_attribution_hash, ethdebug_origin_attribution_index,
        source_filesystem_path, validate_ethdebug_artifact,
    };

    const SOURCE_TEXT: &str = "contract Fib { x + y }\n";
    /// The `x + y` expression of `SOURCE_TEXT`.
    const EXPR_RANGE: (u32, u32) = (15, 20);
    /// The contract declaration, without the trailing newline.
    const CONTRACT_RANGE: (u32, u32) = (0, 22);

    fn key(kind: &str, owner: &str, local: &str) -> OriginExportKey {
        OriginExportKey::try_from_raw_parts(kind, owner, local).unwrap()
    }

    fn content_hash(text: &str) -> String {
        format!("blake3:{}", blake3::hash(text.as_bytes()).to_hex())
    }

    fn span(
        origin: &OriginExportKey,
        file: &OriginExportKey,
        range: (u32, u32),
    ) -> DebugSourceSpan {
        DebugSourceSpan {
            origin: origin.clone(),
            file: file.clone(),
            start_byte: range.0,
            end_byte: range.1,
            start_line: 1,
            start_column: range.0 + 1,
            end_line: 1,
            end_column: range.1 + 1,
        }
    }

    fn bundle() -> DebugBundle {
        let source_file = key("source.file", "demo", "src/main.fe");
        let source_expr = key("hir.expr", "demo", "expr:add");
        let contract = key("bytecode.contract", "demo", "Fib");
        let code_object = key("code.object", "demo", "runtime");
        let function = key("function", "demo", "runtime");
        DebugBundle {
            trace_hash: "blake3:00000000000000000000000000000000000000000000000000000000e7deb060"
                .to_string(),
            compiler: CompilerInfo {
                commit: "abc123".to_string(),
                target: "evm/sonatina".to_string(),
                command: vec!["fe".to_string()],
                flags: vec![],
                input_path: "src/main.fe".to_string(),
                data_source: "compiler_emitted".to_string(),
            },
            sources: vec![DebugSourceFile {
                file_key: source_file.clone(),
                uri: "file:///src/main.fe".to_string(),
                display_name: "src/main.fe".to_string(),
                content_hash: content_hash(SOURCE_TEXT),
                source_id: Some(7),
                contents: Some(SOURCE_TEXT.to_string()),
            }],
            source_spans: vec![
                span(&source_expr, &source_file, EXPR_RANGE),
                span(&contract, &source_file, CONTRACT_RANGE),
            ],
            code_objects: vec![DebugCodeObject {
                key: code_object.clone(),
                kind: CodeObjectKind::EvmRuntimeBytecode,
                owner_function_or_contract: Some(contract),
                target: "evm/sonatina".to_string(),
                code_hash: Some(
                    "blake3:000000000000000000000000000000000000000000000000000000000000beef"
                        .to_string(),
                ),
            }],
            functions: vec![],
            scopes: vec![],
            variables: vec![],
            types: vec![],
            instructions: vec![
                DebugInstruction {
                    key: key("bytecode.pc", "demo", "pc:0"),
                    function: function.clone(),
                    code_object: Some(code_object.clone()),
                    pc_range: PcRange::new(0, 1),
                    opcode_or_mnemonic: "ADD".to_string(),
                    immediate: None,
                    primary_source: Some(source_expr),
                    all_origins: vec![],
                    classification: InstructionClassification::SourceMapped,
                    classification_reason: None,
                    category: None,
                    confidence: AttributionConfidence::High,
                },
                DebugInstruction {
                    key: key("bytecode.pc", "demo", "pc:1"),
                    function,
                    code_object: Some(code_object),
                    pc_range: PcRange::new(1, 2),
                    opcode_or_mnemonic: "PUSH0".to_string(),
                    immediate: None,
                    primary_source: None,
                    all_origins: vec![],
                    classification: InstructionClassification::Synthetic,
                    classification_reason: Some("test".to_string()),
                    category: None,
                    confidence: AttributionConfidence::Unmapped,
                },
            ],
            locations: vec![],
            gas: vec![],
            attribution_policy: AttributionPolicyVersion::PrimarySourceV1,
        }
    }

    fn push_instruction(bundle: &mut DebugBundle, mnemonic: &str, immediate: Option<&str>) {
        let mut instruction = bundle.instructions[1].clone();
        instruction.key = key("bytecode.pc", "demo", "pc:2");
        instruction.pc_range = PcRange::new(2, 4);
        instruction.opcode_or_mnemonic = mnemonic.to_string();
        instruction.immediate = immediate.map(str::to_string);
        bundle.instructions.push(instruction);
    }

    #[test]
    fn every_evm_code_object_becomes_a_program_with_its_environment() {
        let mut bundle = bundle();
        let creation = key("code.object", "demo", "creation");
        let creation_function = key("function", "demo", "creation");
        let contract = bundle.code_objects[0].owner_function_or_contract.clone();
        bundle.code_objects.push(DebugCodeObject {
            key: creation.clone(),
            kind: CodeObjectKind::EvmCreationBytecode,
            owner_function_or_contract: contract,
            target: "evm/sonatina".to_string(),
            code_hash: None,
        });
        bundle.instructions.push(DebugInstruction {
            key: key("bytecode.pc", "demo", "init-pc:0"),
            function: creation_function,
            code_object: Some(creation),
            pc_range: PcRange::new(0, 1),
            opcode_or_mnemonic: "PUSH0".to_string(),
            immediate: None,
            primary_source: None,
            all_origins: vec![],
            classification: InstructionClassification::Synthetic,
            classification_reason: None,
            category: None,
            confidence: AttributionConfidence::Unmapped,
        });

        let artifact = emit_ethdebug_artifact(&bundle).unwrap();
        validate_ethdebug_artifact(&artifact).unwrap();

        assert_eq!(
            artifact.programs.len(),
            2,
            "creation bytecode must not be silently dropped"
        );
        let environments = artifact
            .programs
            .iter()
            .map(|program| program.environment)
            .collect::<Vec<_>>();
        assert!(environments.contains(&EthdebugEnvironment::Call));
        assert!(environments.contains(&EthdebugEnvironment::Create));
        assert!(
            artifact
                .programs
                .iter()
                .all(|program| program.contract.name == "Fib")
        );
    }

    #[test]
    fn ethdebug_rejects_native_and_unknown_code_objects() {
        for unsupported_kind in [CodeObjectKind::NativeObject, CodeObjectKind::Unknown] {
            let mut candidate = bundle();
            candidate.code_objects[0].kind = unsupported_kind;

            let err = emit_ethdebug_artifact(&candidate).unwrap_err();
            assert!(err.contains("does not support code object"));
            assert!(err.contains(&format!("{unsupported_kind:?}")));
            assert_eq!(
                ethdebug_origin_attribution_index(&candidate).unwrap_err(),
                err
            );
        }
    }

    #[test]
    fn ethdebug_rejects_mixed_evm_and_unsupported_code_objects() {
        let mut candidate = bundle();
        candidate.code_objects.push(DebugCodeObject {
            key: key("code.object", "demo", "native"),
            kind: CodeObjectKind::NativeObject,
            owner_function_or_contract: None,
            target: "native".to_string(),
            code_hash: None,
        });

        let err = emit_ethdebug_artifact(&candidate).unwrap_err();
        assert!(err.contains("NativeObject"));
        assert_eq!(
            ethdebug_origin_attribution_index(&candidate).unwrap_err(),
            err
        );
    }

    #[test]
    fn code_object_programs_require_explicit_bytecode_contract_owners() {
        let mut missing = bundle();
        missing.code_objects[0].owner_function_or_contract = None;
        assert!(
            emit_ethdebug_artifact(&missing)
                .unwrap_err()
                .contains("no explicit contract owner")
        );

        let mut wrong_kind = bundle();
        wrong_kind.code_objects[0].owner_function_or_contract =
            Some(key("bytecode.function", "demo", "runtime"));
        assert!(
            emit_ethdebug_artifact(&wrong_kind)
                .unwrap_err()
                .contains("is not a bytecode.contract")
        );
    }

    #[test]
    fn contract_definition_comes_from_the_span_of_the_contract_origin() {
        let artifact = emit_ethdebug_artifact(&bundle()).unwrap();
        let definition = &artifact.programs[0].contract.definition;
        assert_eq!(definition.source.id, 7);
        assert_eq!(definition.range.offset, CONTRACT_RANGE.0);
        assert_eq!(definition.range.length, CONTRACT_RANGE.1 - CONTRACT_RANGE.0);

        let mut without_span = bundle();
        without_span
            .source_spans
            .retain(|span| span.origin.kind() != "bytecode.contract");
        let err = emit_ethdebug_artifact(&without_span).unwrap_err();
        assert!(err.contains("contract `Fib` has no source definition range"));
    }

    #[test]
    fn multi_contract_artifact_uses_contract_local_names() {
        let mut bundle = bundle();
        let source_file = bundle.sources[0].file_key.clone();
        let alpha = key("bytecode.contract", "demo", "Alpha");
        let beta = key("bytecode.contract", "demo", "Beta");
        bundle
            .source_spans
            .push(span(&alpha, &source_file, CONTRACT_RANGE));
        bundle
            .source_spans
            .push(span(&beta, &source_file, CONTRACT_RANGE));
        bundle.code_objects[0].owner_function_or_contract = Some(alpha);

        let beta_object = key("code.object", "demo", "beta-runtime");
        bundle.code_objects.push(DebugCodeObject {
            key: beta_object.clone(),
            kind: CodeObjectKind::EvmRuntimeBytecode,
            owner_function_or_contract: Some(beta),
            target: "evm/sonatina".to_string(),
            code_hash: None,
        });
        let mut beta_instruction = bundle.instructions[0].clone();
        beta_instruction.key = key("bytecode.pc", "demo:beta", "pc:0");
        beta_instruction.function = key("bytecode.function", "demo:beta", "runtime");
        beta_instruction.code_object = Some(beta_object);
        bundle.instructions.push(beta_instruction);

        let artifact = emit_ethdebug_artifact(&bundle).unwrap();
        let names = artifact
            .programs
            .iter()
            .map(|program| program.contract.name.as_str())
            .collect::<BTreeSet<_>>();

        assert_eq!(names, BTreeSet::from(["Alpha", "Beta"]));
    }

    #[test]
    fn ethdebug_artifact_emits_sources_program_and_instruction_ranges() {
        let artifact = emit_ethdebug_artifact(&bundle()).unwrap();

        assert_eq!(artifact.ethdebug.schema, "ethdebug/format/info");
        assert_eq!(artifact.ethdebug.version, ETHDEBUG_SCHEMA_VERSION);
        assert!(artifact.types.is_empty() && artifact.pointers.is_empty());
        assert_eq!(artifact.compilation.sources[0].id, 7);
        assert_eq!(artifact.compilation.sources[0].contents, SOURCE_TEXT);
        assert_eq!(artifact.programs.len(), 1);
        assert_eq!(artifact.programs[0].compilation.id, artifact.compilation.id);
        assert_eq!(artifact.programs[0].environment, EthdebugEnvironment::Call);
        assert_eq!(artifact.programs[0].instructions.len(), 2);
        assert!(artifact.programs[0].instructions[0].context.is_some());
        assert!(artifact.programs[0].instructions[1].context.is_none());
        let code = &artifact.programs[0].instructions[0]
            .context
            .as_ref()
            .unwrap()
            .code;
        assert_eq!(code.source.id, 7);
        assert_eq!(code.range.offset, EXPR_RANGE.0);
        assert_eq!(code.range.length, EXPR_RANGE.1 - EXPR_RANGE.0);
    }

    #[test]
    fn sources_without_matching_contents_are_an_error() {
        let mut missing = bundle();
        missing.sources[0].contents = None;
        let err = emit_ethdebug_artifact(&missing).unwrap_err();
        assert!(err.contains("has no contents in the trace"));

        let mut mismatched = bundle();
        mismatched.sources[0].contents = Some(format!("{SOURCE_TEXT} "));
        let err = emit_ethdebug_artifact(&mismatched).unwrap_err();
        assert!(err.contains("do not match its recorded content hash"));
    }

    #[test]
    fn push_immediates_become_the_single_operation_argument() {
        let mut bundle = bundle();
        push_instruction(&mut bundle, "PUSH2", Some("0x1234"));
        let artifact = emit_ethdebug_artifact(&bundle).unwrap();
        let operations = artifact.programs[0]
            .instructions
            .iter()
            .map(|instruction| {
                (
                    instruction.operation.mnemonic.as_str(),
                    instruction.operation.arguments.clone(),
                )
            })
            .collect::<Vec<_>>();
        assert_eq!(
            operations,
            vec![
                ("ADD", None),
                ("PUSH0", None),
                ("PUSH2", Some(vec!["0x1234".to_string()])),
            ]
        );

        for (mnemonic, immediate) in [
            ("PUSH2", None),
            ("PUSH2", Some("0x12")),
            ("PUSH2", Some("0x")),
            ("PUSH1", Some("12")),
            ("ADD", Some("0x12")),
        ] {
            let mut invalid = self::bundle();
            push_instruction(&mut invalid, mnemonic, immediate);
            assert!(
                emit_ethdebug_artifact(&invalid).is_err(),
                "{mnemonic} with immediate {immediate:?} must be rejected"
            );
        }
    }

    #[test]
    fn attribution_details_reason_must_match_classification() {
        let mut entry = ethdebug_origin_attribution_index(&bundle())
            .unwrap()
            .remove(0);
        entry.classification = InstructionClassification::SourceMapped;
        entry.classification_reason = None;
        assert!(entry.has_consistent_reason());
        entry.classification_reason = Some("missing_provenance".to_string());
        assert!(!entry.has_consistent_reason());
        entry.classification = InstructionClassification::Unmapped;
        assert!(entry.has_consistent_reason());
        for reason in [None, Some("".to_string()), Some("invented".to_string())] {
            entry.classification_reason = reason;
            assert!(!entry.has_consistent_reason());
        }
        entry.classification = InstructionClassification::Synthetic;
        entry.classification_reason = Some("SyntheticFor".to_string());
        assert!(entry.has_consistent_reason());
    }

    #[test]
    fn source_paths_decode_file_urls_and_fall_back_for_other_uris() {
        let mut source = bundle().sources.remove(0);

        // File URL conversion follows the host's filesystem rules.
        let (uri_root, path_root) = if cfg!(windows) {
            ("file:///C:/src/", "C:\\src\\")
        } else {
            ("file:///src/", "/src/")
        };
        for (encoded, decoded) in [
            ("My%20Contract.fe", "My Contract.fe"),
            ("Gr%C3%BC%C3%9Fe.fe", "Grüße.fe"),
            ("main.fe", "main.fe"),
        ] {
            source.uri = format!("{uri_root}{encoded}");
            assert_eq!(
                source_filesystem_path(&source),
                format!("{path_root}{decoded}")
            );
        }

        // Any other URI is the path, not the file name that the URI ends in.
        source.uri = "untitled:buffer".to_string();
        source.display_name = "buffer.fe".to_string();
        assert_eq!(source_filesystem_path(&source), "untitled:buffer");
    }

    #[test]
    fn library_sources_of_the_same_file_name_keep_distinct_paths() {
        let mut bundle = bundle();
        let text = bundle.sources[0].contents.clone();
        let first = bundle.sources[0].clone();
        bundle.sources.clear();
        for (index, uri) in ["builtin-core:/src/abi.fe", "builtin-std:/src/abi.fe"]
            .into_iter()
            .enumerate()
        {
            // The same file name and the same text: only the URI tells them apart.
            bundle.sources.push(DebugSourceFile {
                file_key: key("source.file", uri, "file:0"),
                uri: uri.to_string(),
                display_name: "abi.fe".to_string(),
                source_id: Some(index as u32),
                contents: text.clone(),
                ..first.clone()
            });
        }
        let second = bundle.sources[1].file_key.clone();
        for span in &mut bundle.source_spans {
            span.file = second.clone();
        }

        let artifact = emit_ethdebug_artifact(&bundle).unwrap();

        let paths = artifact
            .compilation
            .sources
            .iter()
            .map(|source| source.path.as_str())
            .collect::<Vec<_>>();
        assert_eq!(
            paths,
            ["builtin-core:/src/abi.fe", "builtin-std:/src/abi.fe"]
        );
    }

    #[test]
    fn source_registry_dedupes_encoded_and_decoded_filesystem_paths() {
        let mut bundle = bundle();
        let (uri, path) = if cfg!(windows) {
            ("file:///C:/src/My%20Contract.fe", "C:\\src\\My Contract.fe")
        } else {
            ("file:///src/My%20Contract.fe", "/src/My Contract.fe")
        };
        bundle.sources[0].uri = uri.to_string();
        // Keep the fallback distinct so failed decoding cannot pass this test.
        bundle.sources[0].display_name = "fallback.fe".to_string();
        let mut duplicate = bundle.sources[0].clone();
        duplicate.file_key = key("source.file", "demo", "src/My Contract.fe");
        duplicate.uri = path.to_string();
        duplicate.display_name = path.to_string();
        bundle.sources.push(duplicate);

        let artifact = emit_ethdebug_artifact(&bundle).unwrap();

        assert_eq!(artifact.compilation.sources.len(), 1);
        assert_eq!(artifact.compilation.sources[0].path, path);
    }

    #[test]
    fn ethdebug_artifact_dedupes_source_files_and_allocates_unique_ids() {
        let mut bundle = bundle();
        let duplicate = bundle.sources[0].clone();
        let mut conflicting = duplicate.clone();
        conflicting.file_key = key("source.file", "demo", "src/lib.fe");
        conflicting.uri = "file:///src/lib.fe".to_string();
        conflicting.display_name = "src/lib.fe".to_string();
        conflicting.source_id = duplicate.source_id;
        bundle.sources.push(duplicate);
        bundle.sources.push(conflicting);

        let artifact = emit_ethdebug_artifact(&bundle).unwrap();
        validate_ethdebug_artifact(&artifact).unwrap();

        assert_eq!(artifact.compilation.sources.len(), 2);
        assert_eq!(artifact.compilation.sources[0].id, 7);
        assert_ne!(
            artifact.compilation.sources[0].id,
            artifact.compilation.sources[1].id
        );
    }

    #[test]
    fn ethdebug_validator_checks_source_ranges() {
        let artifact = emit_ethdebug_artifact(&bundle()).unwrap();
        let text_len = SOURCE_TEXT.len() as u32;
        let rejected = |name: &str, expected: &str, mutate: &dyn Fn(&mut EthdebugArtifact)| {
            let mut candidate = artifact.clone();
            mutate(&mut candidate);
            let err = validate_ethdebug_artifact(&candidate)
                .expect_err(&format!("{name} must be rejected"));
            assert!(err.contains(expected), "{name}: {err}");
        };
        rejected("missing source", "missing source", &|artifact| {
            artifact.programs[0].instructions[0]
                .context
                .as_mut()
                .unwrap()
                .code
                .source
                .id = 99;
        });
        rejected("empty range", "empty source range", &|artifact| {
            artifact.programs[0].instructions[0]
                .context
                .as_mut()
                .unwrap()
                .code
                .range
                .length = 0;
        });
        rejected("range past the end", "not a UTF-8 slice", &|artifact| {
            artifact.programs[0].instructions[0]
                .context
                .as_mut()
                .unwrap()
                .code
                .range
                .offset = text_len;
        });
        rejected(
            "definition past the end",
            "not a UTF-8 slice",
            &|artifact| {
                artifact.programs[0].contract.definition.range.length = text_len + 1;
            },
        );
        rejected(
            "range inside a character",
            "not a UTF-8 slice",
            &|artifact| {
                // "é" takes two bytes, so byte 1 of "éé" is inside a character.
                artifact.compilation.sources[0].contents = "éé".to_string();
                let range = &mut artifact.programs[0].contract.definition.range;
                range.offset = 1;
                range.length = 2;
            },
        );
        rejected("unknown definition source", "missing source", &|artifact| {
            artifact.programs[0].contract.definition.source.id = 99;
        });
    }

    #[test]
    fn ethdebug_validator_checks_programs_offsets_and_push_arguments() {
        let mut bundle = bundle();
        push_instruction(&mut bundle, "PUSH2", Some("0x1234"));
        let artifact = emit_ethdebug_artifact(&bundle).unwrap();

        let mut duplicate_program = artifact.clone();
        duplicate_program
            .programs
            .push(duplicate_program.programs[0].clone());
        assert!(
            validate_ethdebug_artifact(&duplicate_program)
                .unwrap_err()
                .contains("duplicate ethdebug program")
        );

        let mut repeated_offset = artifact.clone();
        repeated_offset.programs[0].instructions[1].offset = 0;
        assert!(
            validate_ethdebug_artifact(&repeated_offset)
                .unwrap_err()
                .contains("does not increase")
        );

        let mut other_compilation = artifact.clone();
        other_compilation.programs[0].compilation.id = "other".to_string();
        assert!(
            validate_ethdebug_artifact(&other_compilation)
                .unwrap_err()
                .contains("refers to compilation")
        );

        for arguments in [
            None,
            Some(vec![]),
            Some(vec!["0x12".to_string()]),
            Some(vec!["0x1234".to_string(), "0x1234".to_string()]),
            Some(vec!["1234".to_string()]),
            Some(vec!["0xzzzz".to_string()]),
        ] {
            let mut candidate = artifact.clone();
            candidate.programs[0].instructions[2].operation.arguments = arguments.clone();
            assert!(
                validate_ethdebug_artifact(&candidate).is_err(),
                "PUSH2 arguments {arguments:?} must be rejected"
            );
        }
        let mut stray = artifact;
        stray.programs[0].instructions[0].operation.arguments = Some(vec!["0x00".to_string()]);
        assert!(
            validate_ethdebug_artifact(&stray)
                .unwrap_err()
                .contains("must not have arguments")
        );
    }

    #[test]
    fn ethdebug_validator_rejects_wrong_stamp() {
        let mut artifact = emit_ethdebug_artifact(&bundle()).unwrap();
        artifact.ethdebug.version = "wrong".to_string();
        let err = validate_ethdebug_artifact(&artifact).unwrap_err();
        assert!(err.contains("unsupported ethdebug version"));

        let mut artifact = emit_ethdebug_artifact(&bundle()).unwrap();
        artifact.ethdebug.schema = "ethdebug/format/program".to_string();
        let err = validate_ethdebug_artifact(&artifact).unwrap_err();
        assert!(err.contains("unsupported ethdebug schema"));
    }

    #[test]
    fn ethdebug_validator_rejects_types_and_pointers_it_does_not_check() {
        let artifact = emit_ethdebug_artifact(&bundle()).unwrap();
        for (types, pointers) in [
            (Some(("Bogus", Value::from(123))), None),
            (None, Some(("Bogus", Value::from("not-a-template")))),
        ] {
            let mut candidate = artifact.clone();
            if let Some((name, value)) = types {
                candidate.types.insert(name.to_string(), value);
            }
            if let Some((name, value)) = pointers {
                candidate.pointers.insert(name.to_string(), value);
            }
            let err = validate_ethdebug_artifact(&candidate).unwrap_err();
            assert!(err.contains("not checked by this command yet"), "{err}");
        }
    }

    #[test]
    fn ethdebug_validator_accepts_only_plain_push_mnemonics() {
        let mut bundle = bundle();
        push_instruction(&mut bundle, "PUSH2", Some("0x1234"));
        let artifact = emit_ethdebug_artifact(&bundle).unwrap();
        for mnemonic in [
            "PUSH02", "PUSH+2", "PUSH-2", "PUSH", "PUSH33", "PUSH2x", "PUSH 2",
        ] {
            let mut candidate = artifact.clone();
            candidate.programs[0].instructions[2].operation.mnemonic = mnemonic.to_string();
            let err = validate_ethdebug_artifact(&candidate).unwrap_err();
            assert!(err.contains("is not PUSH0 to PUSH32"), "{mnemonic}: {err}");
        }
        // `PUSH0` is a push without an immediate.
        let mut push0 = artifact.clone();
        push0.programs[0].instructions[2].operation.mnemonic = "PUSH0".to_string();
        assert!(validate_ethdebug_artifact(&push0).is_err());
        push0.programs[0].instructions[2].operation.arguments = None;
        validate_ethdebug_artifact(&push0).unwrap();
    }

    #[test]
    fn ethdebug_document_has_exactly_the_info_keys() {
        let mut bundle = bundle();
        push_instruction(&mut bundle, "PUSH2", Some("0x1234"));
        let document = serde_json::to_value(emit_ethdebug_artifact(&bundle).unwrap()).unwrap();
        fn keys(value: &Value) -> BTreeSet<&str> {
            value
                .as_object()
                .unwrap()
                .keys()
                .map(String::as_str)
                .collect()
        }

        assert_eq!(
            keys(&document),
            BTreeSet::from(["ethdebug", "compilation", "programs", "types", "pointers"])
        );
        assert_eq!(
            keys(&document["ethdebug"]),
            BTreeSet::from(["schema", "version"])
        );
        assert_eq!(
            keys(&document["compilation"]),
            BTreeSet::from(["id", "compiler", "sources"])
        );
        assert_eq!(
            keys(&document["compilation"]["sources"][0]),
            BTreeSet::from(["id", "path", "language", "contents"])
        );
        let program = &document["programs"][0];
        assert_eq!(
            keys(program),
            BTreeSet::from(["compilation", "contract", "environment", "instructions"])
        );
        assert_eq!(
            keys(&program["contract"]),
            BTreeSet::from(["name", "definition"])
        );
        assert_eq!(
            keys(&program["instructions"][0]),
            BTreeSet::from(["offset", "operation", "context"])
        );
        assert_eq!(
            keys(&program["instructions"][1]),
            BTreeSet::from(["offset", "operation"]),
            "an instruction without a source range has no context"
        );
        assert_eq!(
            keys(&program["instructions"][1]["operation"]),
            BTreeSet::from(["mnemonic"])
        );
        assert_eq!(
            keys(&program["instructions"][2]["operation"]),
            BTreeSet::from(["mnemonic", "arguments"])
        );
    }

    #[test]
    fn ethdebug_wire_rejects_explicit_null_for_omittable_fields() {
        let mut bundle = bundle();
        push_instruction(&mut bundle, "PUSH2", Some("0x1234"));
        let artifact = emit_ethdebug_artifact(&bundle).unwrap();

        let mut null_arguments = serde_json::to_value(&artifact).unwrap();
        null_arguments["programs"][0]["instructions"][2]["operation"]["arguments"] = Value::Null;
        let err = serde_json::from_value::<EthdebugArtifact>(null_arguments).unwrap_err();
        assert!(err.to_string().contains("invalid type: null"));

        let mut null_context = serde_json::to_value(&artifact).unwrap();
        null_context["programs"][0]["instructions"][1]["context"] = Value::Null;
        let err = serde_json::from_value::<EthdebugArtifact>(null_context).unwrap_err();
        assert!(err.to_string().contains("invalid type: null"));

        let roundtrip =
            serde_json::from_value::<EthdebugArtifact>(serde_json::to_value(&artifact).unwrap())
                .unwrap();
        assert_eq!(
            roundtrip, artifact,
            "omitted optional fields must remain valid"
        );
    }

    #[test]
    fn ethdebug_wire_rejects_unknown_or_missing_nested_fields() {
        let artifact = emit_ethdebug_artifact(&bundle()).unwrap();

        let mut unknown = serde_json::to_value(&artifact).unwrap();
        unknown["programs"][0]["instructions"][0]["operation"]["unexpected"] =
            Value::String("x".to_string());
        let err = serde_json::from_value::<EthdebugArtifact>(unknown).unwrap_err();
        assert!(err.to_string().contains("unknown field"));

        let mut missing = serde_json::to_value(&artifact).unwrap();
        missing["programs"][0]["instructions"][0]["operation"]
            .as_object_mut()
            .unwrap()
            .remove("mnemonic");
        let err = serde_json::from_value::<EthdebugArtifact>(missing).unwrap_err();
        assert!(err.to_string().contains("missing field"));
    }

    #[test]
    fn artifact_and_index_ignore_non_bytecode_instructions() {
        let mut bundle = bundle();
        bundle.instructions.push(DebugInstruction {
            key: key("runtime.stmt", "demo", "block:0:stmt:0"),
            function: key("runtime.function", "demo", "runtime"),
            code_object: None,
            pc_range: PcRange::new(0, 1),
            opcode_or_mnemonic: "assign".to_string(),
            immediate: None,
            primary_source: None,
            all_origins: vec![],
            classification: InstructionClassification::Unmapped,
            classification_reason: None,
            category: None,
            confidence: AttributionConfidence::Unmapped,
        });

        let export = emit_ethdebug_export(&bundle).unwrap();
        let attribution_index = ethdebug_origin_attribution_index(&bundle).unwrap();

        assert_eq!(export.document.programs[0].instructions.len(), 2);
        assert_eq!(attribution_index.len(), 2);
        assert!(
            attribution_index
                .iter()
                .all(|instruction| instruction.instruction_key.starts_with("bytecode.pc"))
        );
        assert_eq!(
            export.attribution.origin_attribution_hash,
            ethdebug_origin_attribution_hash(&attribution_index)
        );
    }

    #[test]
    fn export_names_programs_and_sources_for_the_attribution_details() {
        let bundle = bundle();
        let export = emit_ethdebug_export(&bundle).unwrap();

        assert_eq!(export.attribution.sources.len(), 1);
        assert_eq!(export.attribution.sources[0].id, 7);
        assert_eq!(export.attribution.sources[0].uri, "file:///src/main.fe");
        assert_eq!(
            export.attribution.sources[0].content_hash,
            content_hash(SOURCE_TEXT)
        );
        assert_eq!(export.attribution.programs.len(), 1);
        let program = &export.attribution.programs[0];
        assert_eq!(program.contract, "Fib");
        assert_eq!(program.environment, EthdebugEnvironment::Call);
        assert_eq!(
            program.id,
            bundle.code_objects[0].key.canonical_storage_key()
        );
        assert_eq!(program.bytecode_hash, bundle.code_objects[0].code_hash);
        assert!(
            export
                .attribution
                .instruction_origin_index
                .iter()
                .all(|entry| entry.code_object == program.id)
        );
    }

    #[test]
    fn artifact_without_code_object_facts_is_rejected() {
        let mut bundle = bundle();
        bundle.code_objects.clear();
        let err = emit_ethdebug_artifact(&bundle).unwrap_err();
        assert!(err.contains("needs EVM code object facts"));
        assert_eq!(ethdebug_origin_attribution_index(&bundle).unwrap_err(), err);

        let mut other_program_instruction = bundle.instructions[0].clone();
        other_program_instruction.key = key("bytecode.pc", "other", "pc:2");
        other_program_instruction.code_object = Some(key("code.object", "other", "runtime"));
        other_program_instruction.pc_range = PcRange::new(2, 3);
        bundle.instructions.push(other_program_instruction);
        assert!(
            emit_ethdebug_artifact(&bundle)
                .unwrap_err()
                .contains("needs EVM code object facts")
        );
    }

    #[test]
    fn export_rejects_duplicate_instruction_keys() {
        let mut bundle = bundle();
        bundle.instructions[1].key = bundle.instructions[0].key.clone();

        let err = emit_ethdebug_export(&bundle).unwrap_err();

        assert!(err.contains("duplicate ethdebug instruction key"));
    }

    #[test]
    fn artifact_rejects_bundle_without_bytecode_instructions() {
        let mut bundle = bundle();
        bundle
            .instructions
            .retain(|instruction| instruction.key.kind() != EVM_BYTECODE_INSTRUCTION_KIND);

        let err = emit_ethdebug_artifact(&bundle).unwrap_err();

        assert!(err.contains("no EVM bytecode instructions"));
    }

    #[test]
    fn artifact_rejects_partial_code_object_assignment() {
        let mut bundle = bundle();
        bundle.instructions[0].code_object = None;

        let err = emit_ethdebug_artifact(&bundle).unwrap_err();

        assert!(err.contains("is not assigned to an emitted EVM code object"));
    }
}
