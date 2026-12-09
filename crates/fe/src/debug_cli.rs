use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
};

use common::origin::OriginExportKey;
use debug_export::{
    DebugBundle, ETHDEBUG_SCHEMA_VERSION, EthdebugArtifact, EthdebugAttribution,
    EthdebugOriginAttribution, EthdebugProgramIdentity, EthdebugSourceIdentity,
    emit_ethdebug_export, ethdebug_origin_attribution_hash, validate_ethdebug_artifact,
};
use serde::{Deserialize, Serialize};
use serde_json::json;

use crate::{DebugExportFormat, DevDebugCommand, DevDebugEmitArgs, DevDebugValidateArgs};

mod attribution_summary;

const ETHDEBUG_ATTRIBUTION_DETAILS_SCHEMA_VERSION: &str = "fe-ethdebug-attribution-details-v2";

pub(crate) fn run_debug_command(command: &DevDebugCommand) -> Result<String, String> {
    match command {
        DevDebugCommand::Emit(args) => run_debug_emit(args),
        DevDebugCommand::Validate(args) => run_debug_validate(args),
    }
}

fn run_debug_emit(args: &DevDebugEmitArgs) -> Result<String, String> {
    let snapshot = crate::trace::read_trace_snapshot_jsonl_from_path(&args.from)?;
    let bundle = DebugBundle::from_snapshot(&snapshot);
    match args.format {
        DebugExportFormat::Ethdebug => {
            ensure_ethdebug_schema(&args.schema_version)?;
            let phase = ensure_ethdebug_phase(args.phase.as_deref())?;
            let export = emit_ethdebug_export(&bundle)?;
            let summary = attribution_summary::render(&export.attribution);
            // Serialize once and hash the exact bytes that land on disk. This
            // detects document/attribution details mismatches and uncoordinated changes;
            // it is a consistency check, not an authenticity guarantee.
            let artifact_text = render_json_text(&args.out, &export.document)?;
            let artifact_hash = blake3_hash_label(artifact_text.as_bytes());
            let attribution_details = args.attribution_details.as_ref().map(|_| {
                ethdebug_attribution_details(
                    &bundle,
                    &export.document,
                    artifact_hash.clone(),
                    export.attribution.clone(),
                )
            });
            write_text_file(&args.out, &artifact_text)?;
            if let (Some(attribution_details_path), Some(attribution_details)) =
                (&args.attribution_details, attribution_details)
                && let Err(err) = write_json_file(attribution_details_path, &attribution_details)
            {
                return Err(format!(
                    "{err} (the ethdebug info document was already written to {})",
                    args.out
                ));
            }
            Ok(format!(
                "wrote ethdebug info document: {}\n\
                 Data source: {}\n\
                 Trace hash: {}\n\
                 ethdebug version: {}\n\
                 Phase: {}\n\
                 Programs: {}\n\
                 Note: the document describes instructions and their source ranges only. Fe's per-instruction attribution is in the optional attribution details, which have no compatibility guarantee.\n{}",
                args.out,
                crate::trace::format_data_source(snapshot.metadata()),
                bundle.trace_hash,
                ETHDEBUG_SCHEMA_VERSION,
                phase,
                export.document.programs.len(),
                summary,
            ))
        }
    }
}

fn run_debug_validate(args: &DevDebugValidateArgs) -> Result<String, String> {
    match args.format {
        DebugExportFormat::Ethdebug => {
            let outcome = validate_ethdebug_input(args);
            let verification = match &outcome {
                Ok(report) => json!({
                    "format": "ethdebug",
                    "status": "ok",
                    "schema_version": report.schema_version,
                    "program_count": report.program_count,
                    "attribution_details_consistency_checked": report.attribution_details_consistency_checked,
                }),
                Err(err) => json!({
                    "format": "ethdebug",
                    "status": "failed",
                    "error": err,
                }),
            };
            write_validation_json(args.verify_json.as_ref(), verification)?;
            let report = outcome?;
            Ok(format!(
                "ethdebug info document validation passed: {}\nPrograms: {}\nAttribution details consistency checked: {}\nNote: this checks the document against Fe's model of the ethdebug info schema, not against the published JSON schemas.\n",
                args.input, report.program_count, report.attribution_details_consistency_checked,
            ))
        }
    }
}

struct EthdebugValidationReport {
    schema_version: String,
    program_count: usize,
    attribution_details_consistency_checked: bool,
}

fn validate_ethdebug_input(
    args: &DevDebugValidateArgs,
) -> Result<EthdebugValidationReport, String> {
    ensure_ethdebug_schema(&args.schema_version)?;
    let artifact_text = fs::read_to_string(args.input.as_std_path())
        .map_err(|err| format!("failed to read {}: {err}", args.input))?;
    let artifact: EthdebugArtifact = serde_json::from_str(&artifact_text)
        .map_err(|err| format!("failed to parse {}: {err}", args.input))?;
    validate_ethdebug_artifact(&artifact)?;
    let mut attribution_details_consistency_checked = false;
    if let Some(attribution_details_path) = &args.attribution_details {
        validate_attribution_details(
            attribution_details_path,
            &artifact,
            &blake3_hash_label(artifact_text.as_bytes()),
        )?;
        attribution_details_consistency_checked = true;
    }
    Ok(EthdebugValidationReport {
        schema_version: artifact.ethdebug.version,
        program_count: artifact.programs.len(),
        attribution_details_consistency_checked,
    })
}

fn ensure_ethdebug_schema(value: &str) -> Result<(), String> {
    if value == "pinned" || value == ETHDEBUG_SCHEMA_VERSION {
        Ok(())
    } else {
        Err(format!(
            "unsupported ethdebug version {value}; expected `pinned` or {ETHDEBUG_SCHEMA_VERSION}"
        ))
    }
}

fn ensure_ethdebug_phase(value: Option<&str>) -> Result<&'static str, String> {
    match value.unwrap_or("instruction-source") {
        "instruction-source" => Ok("instruction-source"),
        other => Err(format!(
            "unsupported ethdebug phase {other}; this wrapper currently emits instruction-source only"
        )),
    }
}

fn render_json_text<T: Serialize>(path: &camino::Utf8Path, value: &T) -> Result<String, String> {
    serde_json::to_string_pretty(value)
        .map(|mut json| {
            json.push('\n');
            json
        })
        .map_err(|err| format!("failed to render JSON for {path}: {err}"))
}

fn write_text_file(path: &camino::Utf8Path, text: &str) -> Result<(), String> {
    if let Some(parent) = path.parent()
        && !parent.as_str().is_empty()
    {
        fs::create_dir_all(parent.as_std_path())
            .map_err(|err| format!("failed to create {parent}: {err}"))?;
    }
    fs::write(path.as_std_path(), text).map_err(|err| format!("failed to write {path}: {err}"))
}

fn write_json_file<T: Serialize>(path: &camino::Utf8Path, value: &T) -> Result<(), String> {
    write_text_file(path, &render_json_text(path, value)?)
}

fn blake3_hash_label(bytes: &[u8]) -> String {
    format!("blake3:{}", blake3::hash(bytes).to_hex())
}

/// The form `blake3_hash_label` writes.
fn is_blake3_label(value: &str) -> bool {
    value.strip_prefix("blake3:").is_some_and(|digits| {
        digits.len() == 64
            && digits
                .bytes()
                .all(|byte| matches!(byte, b'0'..=b'9' | b'a'..=b'f'))
    })
}

fn read_json_file<T>(path: &camino::Utf8Path) -> Result<T, String>
where
    T: for<'de> Deserialize<'de>,
{
    let text = fs::read_to_string(path.as_std_path())
        .map_err(|err| format!("failed to read {path}: {err}"))?;
    serde_json::from_str(&text).map_err(|err| format!("failed to parse {path}: {err}"))
}

fn write_validation_json(
    path: Option<&camino::Utf8PathBuf>,
    value: serde_json::Value,
) -> Result<(), String> {
    if let Some(path) = path {
        write_json_file(path, &value)?;
    }
    Ok(())
}

fn ethdebug_attribution_details(
    bundle: &DebugBundle,
    artifact: &EthdebugArtifact,
    artifact_file_hash: String,
    attribution: EthdebugAttribution,
) -> EthdebugAttributionDetails {
    EthdebugAttributionDetails {
        schema_version: ETHDEBUG_ATTRIBUTION_DETAILS_SCHEMA_VERSION.to_string(),
        trace_hash: bundle.trace_hash.clone(),
        ethdebug_schema_version: artifact.ethdebug.version.clone(),
        ethdebug_artifact_hash: artifact_file_hash,
        origin_attribution_hash: attribution.origin_attribution_hash,
        sources: attribution.sources,
        programs: attribution.programs,
        instruction_origin_index: attribution.instruction_origin_index,
    }
}

fn validate_attribution_details(
    path: &camino::Utf8Path,
    artifact: &EthdebugArtifact,
    artifact_file_hash: &str,
) -> Result<(), String> {
    let attribution_details = read_json_file::<EthdebugAttributionDetails>(path)?;
    if attribution_details.schema_version != ETHDEBUG_ATTRIBUTION_DETAILS_SCHEMA_VERSION {
        return Err(format!(
            "unsupported ethdebug attribution details schema version {}",
            attribution_details.schema_version
        ));
    }
    if attribution_details.ethdebug_schema_version != artifact.ethdebug.version {
        return Err(format!(
            "ethdebug attribution details version {} does not match document version {}",
            attribution_details.ethdebug_schema_version, artifact.ethdebug.version
        ));
    }
    if attribution_details.ethdebug_artifact_hash != artifact_file_hash {
        return Err(format!(
            "ethdebug attribution details artifact hash {} does not match the artifact file hash {}",
            attribution_details.ethdebug_artifact_hash, artifact_file_hash
        ));
    }
    if attribution_details.trace_hash != artifact.compilation.id {
        return Err(format!(
            "ethdebug attribution details trace hash {} does not match artifact compilation id {}",
            attribution_details.trace_hash, artifact.compilation.id
        ));
    }
    let attribution_hash =
        ethdebug_origin_attribution_hash(&attribution_details.instruction_origin_index);
    if attribution_hash != attribution_details.origin_attribution_hash {
        return Err(format!(
            "ethdebug attribution details origin attribution hash {attribution_hash} does not match the hash recorded in the details {}",
            attribution_details.origin_attribution_hash
        ));
    }
    validate_source_identities(&attribution_details.sources, artifact)?;
    let programs = match_program_identities(&attribution_details.programs, artifact)?;

    let mut artifact_instructions = BTreeMap::new();
    for (program_id, program) in &programs {
        for instruction in &program.instructions {
            artifact_instructions.insert((*program_id, instruction.offset), instruction);
        }
    }

    let mut attribution_details_keys = BTreeSet::new();
    for instruction in &attribution_details.instruction_origin_index {
        parse_attribution_details_origin_key("instruction_key", &instruction.instruction_key)?;
        if !attribution_details_keys.insert(instruction.instruction_key.as_str()) {
            return Err(format!(
                "duplicate ethdebug attribution details instruction key {}",
                instruction.instruction_key
            ));
        }
        if instruction.pc_start >= instruction.pc_end {
            return Err(format!(
                "ethdebug attribution details instruction {} has invalid PC range {}..{}",
                instruction.instruction_key, instruction.pc_start, instruction.pc_end
            ));
        }
        parse_attribution_details_origin_key("code_object", &instruction.code_object)?;
        if let Some(primary_source) = &instruction.primary_source {
            parse_attribution_details_origin_key("primary_source", primary_source)?;
        }
        let mut origins = BTreeSet::new();
        for origin in &instruction.all_origins {
            parse_attribution_details_origin_key("all_origins", origin)?;
            if !origins.insert(origin) {
                return Err(format!(
                    "ethdebug attribution details instruction {} has duplicate origin {}",
                    instruction.instruction_key, origin
                ));
            }
        }
        let valid_attribution = matches!(
            (instruction.classification, instruction.confidence),
            (
                debug_export::InstructionClassification::SourceMapped,
                debug_export::AttributionConfidence::High
            ) | (
                debug_export::InstructionClassification::Ambiguous,
                debug_export::AttributionConfidence::Ambiguous
            ) | (
                debug_export::InstructionClassification::Synthetic
                    | debug_export::InstructionClassification::Unmapped,
                debug_export::AttributionConfidence::Unmapped
            )
        );
        if !instruction.has_consistent_reason() {
            return Err(format!(
                "ethdebug attribution details instruction {} has inconsistent classification/reason",
                instruction.instruction_key
            ));
        }
        if !valid_attribution {
            return Err(format!(
                "ethdebug attribution details instruction {} has inconsistent classification/confidence",
                instruction.instruction_key
            ));
        }
        let source_mapped =
            instruction.classification == debug_export::InstructionClassification::SourceMapped;
        if source_mapped != instruction.primary_source.is_some() {
            return Err(format!(
                "ethdebug attribution details instruction {} has primary source inconsistent with classification",
                instruction.instruction_key
            ));
        }
        if let Some(primary_source) = &instruction.primary_source
            && !origins.contains(primary_source)
        {
            return Err(format!(
                "ethdebug attribution details instruction {} primary source {} is absent from all_origins",
                instruction.instruction_key, primary_source
            ));
        }

        let Some(artifact_instruction) =
            artifact_instructions.remove(&(instruction.code_object.as_str(), instruction.pc_start))
        else {
            return Err(format!(
                "ethdebug attribution details instruction {} has no artifact instruction",
                instruction.instruction_key
            ));
        };
        // Only source-mapped instructions have a source range in the document.
        if source_mapped != artifact_instruction.context.is_some() {
            return Err(format!(
                "ethdebug attribution details instruction {} does not match its artifact instruction",
                instruction.instruction_key
            ));
        }
    }
    if let Some(((program_id, offset), _)) = artifact_instructions.into_iter().next() {
        return Err(format!(
            "ethdebug attribution details is missing the artifact instruction at offset {offset} of program {program_id}"
        ));
    }
    Ok(())
}

/// The details name every source of the document, and the contents of each
/// hash to the recorded content hash.
fn validate_source_identities(
    sources: &[EthdebugSourceIdentity],
    artifact: &EthdebugArtifact,
) -> Result<(), String> {
    let mut remaining = artifact
        .compilation
        .sources
        .iter()
        .map(|source| (source.id, source))
        .collect::<BTreeMap<_, _>>();
    for identity in sources {
        let Some(source) = remaining.remove(&identity.id) else {
            return Err(format!(
                "ethdebug attribution details source {} has no artifact source",
                identity.id
            ));
        };
        if identity.uri.trim().is_empty()
            || identity.content_hash != blake3_hash_label(source.contents.as_bytes())
        {
            return Err(format!(
                "ethdebug attribution details source {} does not match the contents of its artifact source",
                identity.id
            ));
        }
    }
    if let Some(missing) = remaining.keys().next() {
        return Err(format!(
            "ethdebug attribution details is missing artifact source {missing}"
        ));
    }
    Ok(())
}

/// Pairs each program identity with the document program of the same contract
/// and environment, keyed by the identity's `id`. The two sides must cover the
/// same programs.
fn match_program_identities<'a>(
    identities: &'a [EthdebugProgramIdentity],
    artifact: &'a EthdebugArtifact,
) -> Result<BTreeMap<&'a str, &'a debug_export::EthdebugProgram>, String> {
    let mut remaining = artifact
        .programs
        .iter()
        .map(|program| {
            (
                (program.contract.name.as_str(), program.environment),
                program,
            )
        })
        .collect::<BTreeMap<_, _>>();
    let mut matched = BTreeMap::new();
    for identity in identities {
        parse_attribution_details_origin_key("program id", &identity.id)?;
        if let Some(hash) = &identity.bytecode_hash
            && !is_blake3_label(hash)
        {
            return Err(format!(
                "ethdebug attribution details program {} has bytecode hash {hash:?}, expected `blake3:` and 64 hex digits",
                identity.contract
            ));
        }
        let Some(program) = remaining.remove(&(identity.contract.as_str(), identity.environment))
        else {
            return Err(format!(
                "ethdebug attribution details program {} ({}) has no artifact program",
                identity.contract, identity.id
            ));
        };
        if matched.insert(identity.id.as_str(), program).is_some() {
            return Err(format!(
                "duplicate ethdebug attribution details program id {}",
                identity.id
            ));
        }
    }
    if let Some((contract, _)) = remaining.keys().next() {
        return Err(format!(
            "ethdebug attribution details is missing artifact program {contract}"
        ));
    }
    Ok(matched)
}

fn parse_attribution_details_origin_key(
    field: &str,
    value: &str,
) -> Result<OriginExportKey, String> {
    OriginExportKey::parse_canonical_storage_key(value)
        .map_err(|err| format!("invalid ethdebug attribution details {field} {value:?}: {err}"))
}

#[derive(Clone, Debug, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct EthdebugAttributionDetails {
    schema_version: String,
    trace_hash: String,
    ethdebug_schema_version: String,
    ethdebug_artifact_hash: String,
    origin_attribution_hash: String,
    sources: Vec<EthdebugSourceIdentity>,
    programs: Vec<EthdebugProgramIdentity>,
    instruction_origin_index: Vec<EthdebugOriginAttribution>,
}

#[cfg(test)]
mod tests {
    use std::fs;

    use camino::Utf8PathBuf;
    use common::origin::OriginExportKey;
    use tempfile::tempdir;
    use trace_facts::{
        CodeObjectFact, CodeObjectKind, FunctionFact, InstructionExtentFact, InstructionFact,
        JsonlTraceSink, OriginEdgeFact, OriginEdgeLabel, OriginNodeFact, OriginNodeKind, PcRange,
        SourceFileFact, SourceSpanFact, TraceBundle, TraceFact, TraceMetadata,
    };

    use super::*;

    const DEMO_SOURCE: &str = "contract Demo { a + b }\n";

    fn key(kind: &str, owner: &str, local: &str) -> OriginExportKey {
        OriginExportKey::try_from_raw_parts(kind, owner, local).unwrap()
    }

    fn node(key: OriginExportKey) -> TraceFact {
        TraceFact::OriginNode(OriginNodeFact::new(
            key.clone(),
            OriginNodeKind::new(key.kind()),
        ))
    }

    fn write_debug_trace(path: &camino::Utf8Path) {
        let source_file = key("source.file", "demo", "demo.fe");
        let source_expr = key("hir.expr", "demo", "expr:add");
        let code_object = key("code.object", "demo", "runtime");
        let contract = key("bytecode.contract", "demo", "Demo");
        let function = key("bytecode.function", "demo", "runtime");
        let instruction = key("bytecode.pc", "demo", "pc:4");
        let bundle = TraceBundle::new(
            TraceMetadata::compiler_emitted(
                "abc123",
                "evm/sonatina",
                vec!["fe".to_string(), "dev".to_string(), "trace".to_string()],
                "demo.fe",
                vec![],
            ),
            vec![
                node(source_file.clone()),
                node(source_expr.clone()),
                node(code_object.clone()),
                node(contract.clone()),
                node(function.clone()),
                node(instruction.clone()),
                TraceFact::SourceFile(
                    SourceFileFact::new(
                        source_file.clone(),
                        "file:///demo.fe",
                        "demo.fe",
                        blake3_hash_label(DEMO_SOURCE.as_bytes()),
                        Some(0),
                    )
                    .with_contents(DEMO_SOURCE),
                ),
                TraceFact::SourceSpan(SourceSpanFact::new(
                    source_expr.clone(),
                    source_file.clone(),
                    16,
                    21,
                    1,
                    17,
                    1,
                    22,
                )),
                TraceFact::SourceSpan(SourceSpanFact::new(
                    contract.clone(),
                    source_file,
                    0,
                    23,
                    1,
                    1,
                    1,
                    24,
                )),
                TraceFact::CodeObject(CodeObjectFact::new(
                    code_object.clone(),
                    CodeObjectKind::EvmRuntimeBytecode,
                    Some(contract),
                    "evm/sonatina",
                    Some(
                        "blake3:000000000000000000000000000000000000000000000000000000000000beef"
                            .to_string(),
                    ),
                )),
                TraceFact::Function(FunctionFact::new(
                    function.clone(),
                    "runtime",
                    Some(source_expr.clone()),
                    Some(code_object.clone()),
                )),
                TraceFact::Instruction(InstructionFact::new(
                    instruction.clone(),
                    function,
                    0,
                    "ADD",
                )),
                TraceFact::InstructionExtent(InstructionExtentFact::new(
                    instruction.clone(),
                    code_object,
                    PcRange::new(4, 5),
                    1,
                )),
                TraceFact::OriginEdge(OriginEdgeFact::new(
                    instruction,
                    source_expr,
                    OriginEdgeLabel::EmittedFrom,
                    None,
                )),
            ],
        );
        let mut sink = JsonlTraceSink::new(Vec::new());
        sink.write_bundle(&bundle).unwrap();
        fs::write(path.as_std_path(), sink.into_inner()).unwrap();
    }
    fn write_debug_trace_without_code_object_fact(path: &camino::Utf8Path) {
        write_debug_trace(path);
        let mut bundle = crate::trace::read_trace_snapshot_jsonl_from_path(&path.to_path_buf())
            .unwrap()
            .into_bundle();
        bundle
            .facts
            .retain(|fact| !matches!(fact, TraceFact::CodeObject(_)));
        let mut sink = JsonlTraceSink::new(Vec::new());
        sink.write_bundle(&bundle).unwrap();
        fs::write(path.as_std_path(), sink.into_inner()).unwrap();
    }

    /// Writes the hand-built demo trace in `dir` and emits its info document
    /// and attribution details; returns the paths of both.
    fn emit_demo(dir: &std::path::Path) -> (Utf8PathBuf, Utf8PathBuf) {
        let trace_path = Utf8PathBuf::from_path_buf(dir.join("trace.jsonl")).unwrap();
        let out = Utf8PathBuf::from_path_buf(dir.join("debug.json")).unwrap();
        let details =
            Utf8PathBuf::from_path_buf(dir.join("debug.attribution-details.json")).unwrap();
        write_debug_trace(&trace_path);
        run_debug_emit(&DevDebugEmitArgs {
            format: DebugExportFormat::Ethdebug,
            from: trace_path,
            out: out.clone(),
            schema_version: "pinned".to_string(),
            phase: None,
            attribution_details: Some(details.clone()),
        })
        .unwrap();
        (out, details)
    }

    fn validate_args(input: &Utf8PathBuf, details: Option<&Utf8PathBuf>) -> DevDebugValidateArgs {
        DevDebugValidateArgs {
            format: DebugExportFormat::Ethdebug,
            input: input.clone(),
            schema_version: "pinned".to_string(),
            attribution_details: details.cloned(),
            verify_json: None,
        }
    }

    /// Emits the ethdebug document and the attribution details of `fixture`,
    /// compiled as a standalone file, and returns the paths of both.
    fn emit_fixture(fixture: Utf8PathBuf, dir: &std::path::Path) -> (Utf8PathBuf, Utf8PathBuf) {
        let trace_path = Utf8PathBuf::from_path_buf(dir.join("trace.jsonl")).unwrap();
        let out = Utf8PathBuf::from_path_buf(dir.join("debug.json")).unwrap();
        let details =
            Utf8PathBuf::from_path_buf(dir.join("debug.attribution-details.json")).unwrap();
        crate::trace::run_dev_command(&crate::DevCommand::Trace {
            command: crate::DevTraceCommand::Emit(crate::DevTraceEmitArgs {
                path: fixture,
                out: trace_path.clone(),
                standalone: true,
                profile: "dev".to_string(),
                optimize: "1".to_string(),
            }),
        })
        .unwrap();
        run_debug_emit(&DevDebugEmitArgs {
            format: DebugExportFormat::Ethdebug,
            from: trace_path,
            out: out.clone(),
            schema_version: "pinned".to_string(),
            phase: None,
            attribution_details: Some(details.clone()),
        })
        .unwrap();
        (out, details)
    }

    fn manifest_path(relative: &str) -> Utf8PathBuf {
        Utf8PathBuf::from(env!("CARGO_MANIFEST_DIR")).join(relative)
    }

    /// Every key name used anywhere in a JSON document.
    fn collect_keys<'a>(value: &'a serde_json::Value, keys: &mut BTreeSet<&'a str>) {
        match value {
            serde_json::Value::Object(map) => {
                for (key, value) in map {
                    keys.insert(key);
                    collect_keys(value, keys);
                }
            }
            serde_json::Value::Array(items) => {
                for item in items {
                    collect_keys(item, keys);
                }
            }
            _ => {}
        }
    }

    /// The text a source range addresses, requiring it to lie inside the
    /// source on UTF-8 boundaries.
    fn range_text<'a>(sources: &BTreeMap<u64, &'a str>, range: &serde_json::Value) -> &'a str {
        let contents = sources[&range["source"]["id"].as_u64().unwrap()];
        let start = range["range"]["offset"].as_u64().unwrap() as usize;
        let end = start + range["range"]["length"].as_u64().unwrap() as usize;
        assert!(start < end && end <= contents.len(), "range outside source");
        assert!(
            contents.is_char_boundary(start) && contents.is_char_boundary(end),
            "range is not on UTF-8 boundaries"
        );
        &contents[start..end]
    }

    /// Checks the shape of a stock info document and returns the contract name
    /// and the definition text of each program.
    fn assert_stock_info_document(document: &serde_json::Value) -> Vec<(String, String)> {
        let top = document.as_object().unwrap();
        assert_eq!(
            top.keys().map(String::as_str).collect::<BTreeSet<_>>(),
            BTreeSet::from(["ethdebug", "compilation", "programs", "types", "pointers"])
        );
        assert_eq!(document["ethdebug"]["schema"], "ethdebug/format/info");
        assert_eq!(document["ethdebug"]["version"], "0.1.0-draft.3");
        assert!(document["types"].as_object().unwrap().is_empty());
        assert!(document["pointers"].as_object().unwrap().is_empty());

        let mut keys = BTreeSet::new();
        collect_keys(document, &mut keys);
        for fe_specific in [
            "schema_version",
            "fe_origin_attribution_hash",
            "uri",
            "content_hash",
            "bytecode_hash",
            "fe_origin_key",
            "confidence",
            "classification",
        ] {
            assert!(
                !keys.contains(fe_specific),
                "found Fe-specific key {fe_specific}"
            );
        }

        let mut sources = BTreeMap::new();
        let mut paths = BTreeSet::new();
        for source in document["compilation"]["sources"].as_array().unwrap() {
            assert!(
                paths.insert(source["path"].as_str().unwrap()),
                "two sources have the path {}",
                source["path"]
            );
            let contents = source["contents"].as_str().unwrap();
            assert!(
                !contents.is_empty(),
                "source {} has no contents",
                source["id"]
            );
            sources.insert(source["id"].as_u64().unwrap(), contents);
        }

        let mut definitions = Vec::new();
        let mut context_count = 0;
        let mut push_count = 0;
        for program in document["programs"].as_array().unwrap() {
            assert!(program.get("id").is_none() && program.get("ethdebug").is_none());
            assert_eq!(program["compilation"]["id"], document["compilation"]["id"]);
            let name = program["contract"]["name"].as_str().unwrap();
            definitions.push((
                name.to_string(),
                range_text(&sources, &program["contract"]["definition"]).to_string(),
            ));

            let mut previous = None;
            for (index, instruction) in program["instructions"]
                .as_array()
                .unwrap()
                .iter()
                .enumerate()
            {
                let offset = instruction["offset"].as_u64().unwrap();
                match previous {
                    None => assert_eq!(offset, 0, "{name}: first offset"),
                    Some(previous) => assert!(offset > previous, "{name}: offsets increase"),
                }
                previous = Some(offset);
                let mnemonic = instruction["operation"]["mnemonic"].as_str().unwrap();
                let arguments = instruction["operation"].get("arguments");
                match mnemonic
                    .strip_prefix("PUSH")
                    .and_then(|width| width.parse::<usize>().ok())
                    .filter(|width| *width > 0)
                {
                    Some(width) => {
                        push_count += 1;
                        let arguments = arguments.and_then(|a| a.as_array()).unwrap_or_else(|| {
                            panic!("{name}[{index}] {mnemonic} has no arguments")
                        });
                        assert_eq!(arguments.len(), 1);
                        let immediate = arguments[0].as_str().unwrap();
                        let digits = immediate.strip_prefix("0x").unwrap();
                        assert_eq!(digits.len(), 2 * width, "{name}[{index}] {mnemonic}");
                        assert!(
                            digits.bytes().all(|byte| byte.is_ascii_hexdigit()),
                            "{name}[{index}] {mnemonic} immediate {immediate} is not hex"
                        );
                    }
                    None => assert!(
                        arguments.is_none(),
                        "{name}[{index}] {mnemonic} has arguments"
                    ),
                }
                if let Some(context) = instruction.get("context") {
                    context_count += 1;
                    assert_eq!(
                        context.as_object().unwrap().keys().collect::<Vec<_>>(),
                        ["code"]
                    );
                    range_text(&sources, &context["code"]);
                }
            }
        }
        assert!(push_count > 0, "fixture has no PUSH instruction");
        assert!(
            context_count > 0,
            "fixture has no instruction with a source range"
        );
        definitions
    }

    /// The declaration of `name` as a `contract` item: doc comment lines, an
    /// optional `pub`, `contract <name>`, and the closing brace.
    fn assert_contract_item(definition: &str, name: &str) {
        let mut rest = definition;
        while let Some(doc) = rest.strip_prefix("///") {
            rest = doc.split_once('\n').map_or("", |(_, next)| next);
        }
        assert!(
            rest.strip_prefix("pub ")
                .unwrap_or(rest)
                .starts_with(&format!("contract {name}"))
                && rest.ends_with('}'),
            "`{definition}` is not the declaration of contract {name}"
        );
    }

    #[test]
    fn ethdebug_summary_does_not_require_attribution_details() {
        let temp = tempdir().unwrap();
        let trace_path = Utf8PathBuf::from_path_buf(temp.path().join("trace.jsonl")).unwrap();
        let out = Utf8PathBuf::from_path_buf(temp.path().join("debug.json")).unwrap();
        write_debug_trace(&trace_path);
        let output = run_debug_emit(&DevDebugEmitArgs {
            format: DebugExportFormat::Ethdebug,
            from: trace_path.clone(),
            out,
            schema_version: "pinned".to_string(),
            phase: None,
            attribution_details: None,
        })
        .unwrap();
        assert!(output.contains("Attribution:"));
        for label in ["Unique exact source", "Total instructions"] {
            assert!(
                output
                    .lines()
                    .any(|line| line.trim_start().starts_with(label)
                        && line.split_whitespace().last() == Some("1"))
            );
        }
        assert!(output.contains("counts do not measure complete source coverage"));
        assert!(!output.contains("Why source attribution is missing"));
        assert_eq!(fs::read_dir(temp.path()).unwrap().count(), 2);

        let snapshot = crate::trace::read_trace_snapshot_jsonl_from_path(&trace_path).unwrap();
        let mut bundle = DebugBundle::from_snapshot(&snapshot);
        bundle.instructions[0].classification = debug_export::InstructionClassification::Unmapped;
        bundle.instructions[0].confidence = debug_export::AttributionConfidence::Unmapped;
        bundle.instructions[0].primary_source = None;
        bundle.instructions[0].classification_reason = Some("missing_provenance".to_string());
        let summary =
            attribution_summary::render(&emit_ethdebug_export(&bundle).unwrap().attribution);
        assert!(summary.lines().any(
            |line| line.trim_start().starts_with("No source attribution")
                && line.split_whitespace().last() == Some("1")
        ));
        assert!(summary.contains("missing_provenance: 1"));
    }

    #[test]
    fn ethdebug_emit_writes_artifact_and_attribution_details_then_validates() {
        let temp = tempdir().unwrap();
        let trace_path = Utf8PathBuf::from_path_buf(temp.path().join("trace.jsonl")).unwrap();
        let out = Utf8PathBuf::from_path_buf(temp.path().join("debug.json")).unwrap();
        let attribution_details =
            Utf8PathBuf::from_path_buf(temp.path().join("debug.attribution-details.json")).unwrap();
        write_debug_trace(&trace_path);

        let output = run_debug_emit(&DevDebugEmitArgs {
            format: DebugExportFormat::Ethdebug,
            from: trace_path,
            out: out.clone(),
            schema_version: "pinned".to_string(),
            phase: None,
            attribution_details: Some(attribution_details.clone()),
        })
        .unwrap();

        assert!(output.contains("wrote ethdebug info document"));
        assert!(output.contains("ethdebug version: 0.1.0-draft.3"));
        assert!(
            output.contains(
                "Fe's per-instruction attribution is in the optional attribution details"
            )
        );
        assert!(output.contains("no compatibility guarantee"));
        assert!(output.contains("Phase: instruction-source"));
        assert!(out.exists());
        assert!(attribution_details.exists());
        let validation =
            run_debug_validate(&validate_args(&out, Some(&attribution_details))).unwrap();
        assert!(validation.contains("validation passed"));
    }

    #[test]
    fn compiler_trace_ethdebug_attribution_details_roundtrip() {
        let temp = tempdir().unwrap();
        let (out, attribution_details_path) = emit_fixture(
            manifest_path("tests/fixtures/trace/fib_demo.fe"),
            temp.path(),
        );

        let artifact: EthdebugArtifact = read_json_file(&out).unwrap();
        let attribution_details: EthdebugAttributionDetails =
            read_json_file(&attribution_details_path).unwrap();
        let artifact_instruction_count = artifact
            .programs
            .iter()
            .map(|program| program.instructions.len())
            .sum::<usize>();
        assert_eq!(
            artifact_instruction_count,
            attribution_details.instruction_origin_index.len()
        );
        assert!(
            attribution_details
                .instruction_origin_index
                .iter()
                .all(|instruction| {
                    OriginExportKey::parse_canonical_storage_key(&instruction.instruction_key)
                        .is_ok_and(|key| key.kind() == "bytecode.pc")
                })
        );
        run_debug_validate(&validate_args(&out, Some(&attribution_details_path))).unwrap();
    }

    #[test]
    fn compiler_trace_emits_a_stock_info_document() {
        for fixture in [
            "tests/fixtures/trace/source_marker.fe",
            "tests/fixtures/trace/documented_builtins.fe",
        ] {
            let temp = tempdir().unwrap();
            let (out, _) = emit_fixture(manifest_path(fixture), temp.path());
            let document: serde_json::Value =
                serde_json::from_str(&fs::read_to_string(out.as_std_path()).unwrap()).unwrap();
            let definitions = assert_stock_info_document(&document);
            assert!(!definitions.is_empty());
            for (name, definition) in &definitions {
                assert_contract_item(definition, name);
            }
            if fixture.ends_with("documented_builtins.fe") {
                assert_documented_builtins_document(&document);
            }
        }
    }

    /// A contract made only of `#[contract_init]` and `#[contract_runtime]`
    /// functions has no `contract` item. Its definition is the item of its
    /// runtime function, for the creation and the runtime program alike.
    #[test]
    fn contracts_of_manual_roots_are_defined_by_their_runtime_function() {
        let temp = tempdir().unwrap();
        let (out, details) = emit_fixture(
            manifest_path("../codegen/tests/fixtures/code_region.fe"),
            temp.path(),
        );
        let document: serde_json::Value =
            serde_json::from_str(&fs::read_to_string(out.as_std_path()).unwrap()).unwrap();
        let definitions = assert_stock_info_document(&document);
        assert_eq!(
            definitions.len(),
            4,
            "a creation and a runtime program each"
        );
        for (name, definition) in &definitions {
            let signature = match name.as_str() {
                "Foo" => "fn runtime()",
                "Child" => "fn child_runtime()",
                other => panic!("unexpected contract {other}"),
            };
            // A checkout may have converted the line endings of the fixture.
            let definition = &definition.replace("\r\n", "\n");
            // The item starts at its attribute and ends at its closing brace.
            assert!(
                definition.starts_with(&format!("#[contract_runtime({name})]\n{signature}")),
                "{name}: {definition}"
            );
            assert_eq!(definition.matches("fn ").count(), 1, "{name}: {definition}");
            assert!(definition.ends_with('}'), "{name}: {definition}");
        }
        run_debug_validate(&validate_args(&out, Some(&details))).unwrap();

        // Without a runtime function, the definition is the initialization function.
        let temp = tempdir().unwrap();
        let (out, _) = emit_fixture(
            manifest_path("tests/fixtures/trace/manual_init_only.fe"),
            temp.path(),
        );
        let document: serde_json::Value =
            serde_json::from_str(&fs::read_to_string(out.as_std_path()).unwrap()).unwrap();
        let definitions = assert_stock_info_document(&document);
        assert_eq!(definitions.len(), 2);
        for (name, definition) in &definitions {
            assert_eq!(name, "Solo");
            // A checkout may have converted the line endings of the fixture.
            let definition = &definition.replace("\r\n", "\n");
            assert!(
                definition.starts_with("#[contract_init(Solo)]\nfn init()")
                    && definition.ends_with('}'),
                "{definition}"
            );
        }
    }

    /// The fixture has a doc comment on its contract, non-ASCII text before it,
    /// and uses the `abi.fe` file of both library packages.
    fn assert_documented_builtins_document(document: &serde_json::Value) {
        let sources = document["compilation"]["sources"].as_array().unwrap();
        let paths = sources
            .iter()
            .map(|source| source["path"].as_str().unwrap())
            .collect::<BTreeSet<_>>();
        assert_eq!(paths.len(), sources.len(), "source paths are distinct");
        for library_path in ["builtin-core:/src/abi.fe", "builtin-std:/src/abi.fe"] {
            assert!(paths.contains(library_path), "{library_path} in {paths:?}");
        }

        let entry = sources
            .iter()
            .find(|source| {
                source["path"]
                    .as_str()
                    .unwrap()
                    .ends_with("documented_builtins.fe")
            })
            .unwrap();
        let contents = entry["contents"].as_str().unwrap();
        let documented_start = contents.find("/// Wraps a word").unwrap();
        assert!(
            contents[..documented_start].chars().count() < documented_start,
            "non-ASCII text comes before the contract"
        );
        let program = &document["programs"][0];
        assert_eq!(program["contract"]["name"], "WordWrap");
        let definition = &program["contract"]["definition"];
        assert_eq!(definition["source"]["id"], entry["id"]);
        // The span of the contract item starts at its doc comment and ends at its closing brace.
        assert_eq!(definition["range"]["offset"], documented_start);
        assert_eq!(
            documented_start + definition["range"]["length"].as_u64().unwrap() as usize,
            contents.trim_end().len()
        );
    }

    #[test]
    fn compiler_trace_attribution_details_agree_with_the_document() {
        let temp = tempdir().unwrap();
        let (out, details_path) = emit_fixture(
            manifest_path("tests/fixtures/trace/source_marker.fe"),
            temp.path(),
        );
        let document: EthdebugArtifact = read_json_file(&out).unwrap();
        let details: EthdebugAttributionDetails = read_json_file(&details_path).unwrap();

        let document_programs = document
            .programs
            .iter()
            .map(|program| (program.contract.name.clone(), program.environment))
            .collect::<BTreeSet<_>>();
        let details_programs = details
            .programs
            .iter()
            .map(|program| (program.contract.clone(), program.environment))
            .collect::<BTreeSet<_>>();
        assert_eq!(document_programs, details_programs);
        assert_eq!(document.programs.len(), details.programs.len());
        assert!(
            details
                .programs
                .iter()
                .all(|program| program.bytecode_hash.is_some())
        );

        for program in &document.programs {
            let identity = details
                .programs
                .iter()
                .find(|identity| {
                    identity.contract == program.contract.name
                        && identity.environment == program.environment
                })
                .unwrap();
            let details_offsets = details
                .instruction_origin_index
                .iter()
                .filter(|entry| entry.code_object == identity.id)
                .map(|entry| entry.pc_start)
                .collect::<Vec<_>>();
            let document_offsets = program
                .instructions
                .iter()
                .map(|instruction| instruction.offset)
                .collect::<Vec<_>>();
            assert_eq!(
                details_offsets, document_offsets,
                "{}",
                program.contract.name
            );
        }
        for entry in &details.instruction_origin_index {
            assert!(!entry.instruction_key.is_empty());
            assert!(entry.has_consistent_reason());
        }
        assert_eq!(details.sources.len(), document.compilation.sources.len());
        for source in &details.sources {
            assert!(!source.uri.is_empty());
            assert!(source.content_hash.starts_with("blake3:"));
        }
        run_debug_validate(&validate_args(&out, Some(&details_path))).unwrap();
    }

    #[test]
    fn attribution_details_detects_artifact_file_mismatch() {
        let temp = tempdir().unwrap();
        let (out, attribution_details) = emit_demo(temp.path());

        let mut artifact: serde_json::Value =
            serde_json::from_str(&fs::read_to_string(out.as_std_path()).unwrap()).unwrap();
        artifact["programs"][0]["contract"]["name"] =
            serde_json::Value::String("modified".to_string());
        fs::write(
            out.as_std_path(),
            serde_json::to_string_pretty(&artifact).unwrap(),
        )
        .unwrap();

        let err = run_debug_validate(&validate_args(&out, Some(&attribution_details))).unwrap_err();
        assert!(err.contains("does not match the artifact file hash"));
    }

    #[test]
    fn trace_without_code_object_facts_is_not_exported() {
        let temp = tempdir().unwrap();
        let trace_path = Utf8PathBuf::from_path_buf(temp.path().join("trace.jsonl")).unwrap();
        let out = Utf8PathBuf::from_path_buf(temp.path().join("debug.json")).unwrap();
        write_debug_trace_without_code_object_fact(&trace_path);

        let err = run_debug_emit(&DevDebugEmitArgs {
            format: DebugExportFormat::Ethdebug,
            from: trace_path,
            out: out.clone(),
            schema_version: "pinned".to_string(),
            phase: None,
            attribution_details: None,
        })
        .unwrap_err();

        assert!(err.contains("needs EVM code object facts"));
        assert!(!out.exists());
    }

    #[test]
    fn trace_without_source_contents_is_not_exported() {
        let temp = tempdir().unwrap();
        let trace_path = Utf8PathBuf::from_path_buf(temp.path().join("trace.jsonl")).unwrap();
        let out = Utf8PathBuf::from_path_buf(temp.path().join("debug.json")).unwrap();
        write_debug_trace(&trace_path);
        let mut bundle = crate::trace::read_trace_snapshot_jsonl_from_path(&trace_path)
            .unwrap()
            .into_bundle();
        for fact in &mut bundle.facts {
            if let TraceFact::SourceFile(source) = fact {
                source.contents = None;
            }
        }
        let mut sink = JsonlTraceSink::new(Vec::new());
        sink.write_bundle(&bundle).unwrap();
        fs::write(trace_path.as_std_path(), sink.into_inner()).unwrap();

        let err = run_debug_emit(&DevDebugEmitArgs {
            format: DebugExportFormat::Ethdebug,
            from: trace_path,
            out: out.clone(),
            schema_version: "pinned".to_string(),
            phase: None,
            attribution_details: None,
        })
        .unwrap_err();

        assert!(err.contains("has no contents in the trace"));
        assert!(!out.exists());
    }

    #[test]
    fn ethdebug_rejects_documents_in_the_old_shape() {
        let temp = tempdir().unwrap();
        let trace_path = Utf8PathBuf::from_path_buf(temp.path().join("trace.jsonl")).unwrap();
        let out = Utf8PathBuf::from_path_buf(temp.path().join("debug.json")).unwrap();
        let verify = Utf8PathBuf::from_path_buf(temp.path().join("verify.json")).unwrap();
        write_debug_trace(&trace_path);
        run_debug_emit(&DevDebugEmitArgs {
            format: DebugExportFormat::Ethdebug,
            from: trace_path,
            out: out.clone(),
            schema_version: "pinned".to_string(),
            phase: None,
            attribution_details: None,
        })
        .unwrap();
        let args = |input: &Utf8PathBuf| DevDebugValidateArgs {
            format: DebugExportFormat::Ethdebug,
            input: input.clone(),
            schema_version: "pinned".to_string(),
            attribution_details: None,
            verify_json: Some(verify.clone()),
        };

        // A document in the previous Fe-specific shape starts with `schema_version`.
        let old_shape = Utf8PathBuf::from_path_buf(temp.path().join("old.json")).unwrap();
        fs::write(
            old_shape.as_std_path(),
            r#"{
              "schema_version": "ethdebug/format/draft-2020-12+fe-instruction-source-v2",
              "compilation": {"id": "x", "compiler": {"name": "fe", "version": "1"},
                              "sources": [], "fe_origin_attribution_hash": "blake3:00"},
              "programs": []
            }"#,
        )
        .unwrap();
        let err = run_debug_validate(&args(&old_shape)).unwrap_err();
        assert!(err.contains("unknown field `schema_version`"), "{err}");
        let status: serde_json::Value =
            serde_json::from_str(&fs::read_to_string(verify.as_std_path()).unwrap()).unwrap();
        assert_eq!(status["status"], "failed");

        // The old per-program and per-instruction keys are rejected as well.
        let current: serde_json::Value =
            serde_json::from_str(&fs::read_to_string(out.as_std_path()).unwrap()).unwrap();
        for (pointer, unknown) in [
            ("/programs/0", "id"),
            ("/programs/0", "bytecode_hash"),
            ("/programs/0/instructions/0", "fe_origin_key"),
            ("/programs/0/instructions/0", "confidence"),
            ("/programs/0/instructions/0", "classification"),
            ("/compilation", "fe_origin_attribution_hash"),
            ("/compilation/sources/0", "uri"),
            ("/compilation/sources/0", "content_hash"),
        ] {
            let mut document = current.clone();
            document.pointer_mut(pointer).unwrap()[unknown] = serde_json::json!("x");
            let path = Utf8PathBuf::from_path_buf(temp.path().join("forged.json")).unwrap();
            fs::write(path.as_std_path(), document.to_string()).unwrap();
            let err = run_debug_validate(&args(&path)).unwrap_err();
            assert!(
                err.contains(&format!("unknown field `{unknown}`")),
                "{unknown}: {err}"
            );
        }
    }

    #[test]
    fn attribution_details_rejects_unknown_classification_and_old_version() {
        let temp = tempdir().unwrap();
        let (out, attribution_details) = emit_demo(temp.path());
        let args = validate_args(&out, Some(&attribution_details));
        let original = fs::read_to_string(attribution_details.as_std_path()).unwrap();

        let mut forged: serde_json::Value = serde_json::from_str(&original).unwrap();
        forged["instruction_origin_index"][0]["classification"] =
            serde_json::Value::String("forged".to_string());
        fs::write(attribution_details.as_std_path(), forged.to_string()).unwrap();
        assert!(
            run_debug_validate(&args)
                .unwrap_err()
                .contains("unknown variant")
        );

        let mut old: serde_json::Value = serde_json::from_str(&original).unwrap();
        old["schema_version"] =
            serde_json::Value::String("fe-ethdebug-attribution-details-v1".to_string());
        fs::write(attribution_details.as_std_path(), old.to_string()).unwrap();
        assert!(
            run_debug_validate(&args)
                .unwrap_err()
                .contains("unsupported ethdebug attribution details schema version")
        );
    }

    #[test]
    fn attribution_details_rejects_forged_trace_hash_and_instruction_index() {
        let temp = tempdir().unwrap();
        let (out, attribution_details) = emit_demo(temp.path());

        let original = fs::read_to_string(attribution_details.as_std_path()).unwrap();
        let mut forged_hash: serde_json::Value = serde_json::from_str(&original).unwrap();
        forged_hash["trace_hash"] = serde_json::Value::String("forged".to_string());
        fs::write(
            attribution_details.as_std_path(),
            serde_json::to_string_pretty(&forged_hash).unwrap(),
        )
        .unwrap();
        let args = validate_args(&out, Some(&attribution_details));
        assert!(
            run_debug_validate(&args)
                .unwrap_err()
                .contains("does not match artifact compilation id")
        );

        let mut forged_index: serde_json::Value = serde_json::from_str(&original).unwrap();
        forged_index["instruction_origin_index"][0]["pc_start"] =
            serde_json::Value::Number(999u64.into());
        forged_index["instruction_origin_index"][0]["pc_end"] =
            serde_json::Value::Number(1000u64.into());
        fs::write(
            attribution_details.as_std_path(),
            serde_json::to_string_pretty(&forged_index).unwrap(),
        )
        .unwrap();
        assert!(
            run_debug_validate(&args)
                .unwrap_err()
                .contains("does not match the hash recorded in the details")
        );
    }

    #[test]
    fn attribution_details_rejects_forged_primary_source_and_all_origins() {
        let temp = tempdir().unwrap();
        let (out, attribution_details) = emit_demo(temp.path());

        let original = fs::read_to_string(attribution_details.as_std_path()).unwrap();
        let forged_origin = key("hir.expr", "forged", "expr:other").canonical_storage_key();
        let args = validate_args(&out, Some(&attribution_details));

        for (field, value) in [
            (
                "primary_source",
                serde_json::Value::String(forged_origin.clone()),
            ),
            ("all_origins", serde_json::json!([forged_origin])),
        ] {
            let mut forged: serde_json::Value = serde_json::from_str(&original).unwrap();
            forged["instruction_origin_index"][0][field] = value;
            fs::write(
                attribution_details.as_std_path(),
                serde_json::to_string_pretty(&forged).unwrap(),
            )
            .unwrap();

            let err = run_debug_validate(&args).unwrap_err();
            assert!(
                err.contains("origin attribution hash")
                    && err.contains("does not match the hash recorded in the details"),
                "forged {field} was not rejected by the recorded attribution hash: {err}"
            );
        }
    }

    #[test]
    fn attribution_details_rejects_semantic_attribution_contradictions_when_hashes_match() {
        let temp = tempdir().unwrap();
        let (out, attribution_details_path) = emit_demo(temp.path());

        let attribution_details: EthdebugAttributionDetails =
            read_json_file(&attribution_details_path).unwrap();
        let args = validate_args(&out, Some(&attribution_details_path));
        // Rewrites the recorded hash so only the semantic contradiction is left.
        let validate_rewritten = |mut attribution_details: EthdebugAttributionDetails| {
            attribution_details.origin_attribution_hash =
                ethdebug_origin_attribution_hash(&attribution_details.instruction_origin_index);
            write_json_file(&attribution_details_path, &attribution_details).unwrap();
            run_debug_validate(&args).unwrap_err()
        };

        let mut missing_primary = attribution_details.clone();
        missing_primary.instruction_origin_index[0].primary_source = None;
        let err = validate_rewritten(missing_primary);
        assert!(err.contains("primary source inconsistent with classification"));

        let mut primary_absent_from_origins = attribution_details.clone();
        primary_absent_from_origins.instruction_origin_index[0]
            .all_origins
            .clear();
        let err = validate_rewritten(primary_absent_from_origins);
        assert!(err.contains("is absent from all_origins"));

        // The document gives this instruction a source range, so the details
        // may not call it unmapped.
        let mut unmapped_with_range = attribution_details;
        let entry = &mut unmapped_with_range.instruction_origin_index[0];
        entry.classification = debug_export::InstructionClassification::Unmapped;
        entry.confidence = debug_export::AttributionConfidence::Unmapped;
        entry.classification_reason = Some("NoSourceAttributionEvidence".to_string());
        entry.primary_source = None;
        entry.all_origins.clear();
        let err = validate_rewritten(unmapped_with_range);
        assert!(err.contains("does not match its artifact instruction"));
    }

    #[test]
    fn attribution_details_rejects_a_source_mapped_instruction_without_a_document_range() {
        let temp = tempdir().unwrap();
        let (out, details_path) = emit_demo(temp.path());
        // The document no longer gives the instruction a source range, but the
        // details still call it source mapped with high confidence.
        let mut document: EthdebugArtifact = read_json_file(&out).unwrap();
        document.programs[0].instructions[0].context = None;
        write_json_file(&out, &document).unwrap();
        let mut details: EthdebugAttributionDetails = read_json_file(&details_path).unwrap();
        let entry = &details.instruction_origin_index[0];
        assert_eq!(
            (entry.classification, entry.confidence),
            (
                debug_export::InstructionClassification::SourceMapped,
                debug_export::AttributionConfidence::High
            )
        );
        details.ethdebug_artifact_hash = blake3_hash_label(&fs::read(out.as_std_path()).unwrap());
        write_json_file(&details_path, &details).unwrap();

        let err = run_debug_validate(&validate_args(&out, Some(&details_path))).unwrap_err();
        assert!(
            err.contains("does not match its artifact instruction"),
            "{err}"
        );
    }

    #[test]
    fn attribution_details_rejects_mismatched_classification_and_confidence() {
        use debug_export::{
            AttributionConfidence as Confidence, InstructionClassification as Kind,
        };

        let temp = tempdir().unwrap();
        let (out, details_path) = emit_demo(temp.path());
        let original: EthdebugAttributionDetails = read_json_file(&details_path).unwrap();
        let args = validate_args(&out, Some(&details_path));
        let validate_pair = |kind, confidence, reason: &str| {
            let mut details = original.clone();
            let entry = &mut details.instruction_origin_index[0];
            entry.classification = kind;
            entry.confidence = confidence;
            entry.classification_reason = (!reason.is_empty()).then(|| reason.to_string());
            details.origin_attribution_hash =
                ethdebug_origin_attribution_hash(&details.instruction_origin_index);
            write_json_file(&details_path, &details).unwrap();
            run_debug_validate(&args).unwrap_err()
        };

        for (kind, confidence, reason) in [
            (Kind::SourceMapped, Confidence::Ambiguous, ""),
            (Kind::SourceMapped, Confidence::Unmapped, ""),
            (Kind::Ambiguous, Confidence::High, ""),
            (Kind::Ambiguous, Confidence::Unmapped, ""),
            (Kind::Synthetic, Confidence::High, "SyntheticFor"),
            (Kind::Synthetic, Confidence::Ambiguous, "SyntheticFor"),
            (Kind::Unmapped, Confidence::High, "Unmapped"),
            (Kind::Unmapped, Confidence::Ambiguous, "Unmapped"),
        ] {
            let err = validate_pair(kind, confidence, reason);
            assert!(
                err.contains("inconsistent classification/confidence"),
                "{kind:?} with {confidence:?}: {err}"
            );
        }
        // The consistent pairs pass that check. The entry still has its primary
        // source, so a later check refuses them.
        for (kind, confidence, reason) in [
            (Kind::Ambiguous, Confidence::Ambiguous, ""),
            (Kind::Synthetic, Confidence::Unmapped, "SyntheticFor"),
            (Kind::Unmapped, Confidence::Unmapped, "Unmapped"),
        ] {
            let err = validate_pair(kind, confidence, reason);
            assert!(
                err.contains("primary source inconsistent with classification"),
                "{kind:?} with {confidence:?}: {err}"
            );
        }
    }

    #[test]
    fn attribution_details_rejects_two_programs_with_one_id() {
        let temp = tempdir().unwrap();
        let (out, details_path) = emit_demo(temp.path());
        let mut document: EthdebugArtifact = read_json_file(&out).unwrap();
        let details: EthdebugAttributionDetails = read_json_file(&details_path).unwrap();
        // The document has a creation program next to the runtime program, and
        // the details name both with the same id.
        let mut creation = document.programs[0].clone();
        creation.environment = debug_export::EthdebugEnvironment::Create;
        document.programs.push(creation);
        let mut identities = vec![details.programs[0].clone(), details.programs[0].clone()];
        identities[1].environment = debug_export::EthdebugEnvironment::Create;

        let err = match_program_identities(&identities, &document).unwrap_err();
        assert!(
            err.contains("duplicate ethdebug attribution details program id"),
            "{err}"
        );
    }

    #[test]
    fn attribution_details_rejects_a_malformed_bytecode_hash() {
        let temp = tempdir().unwrap();
        let (out, details_path) = emit_demo(temp.path());
        let original: EthdebugAttributionDetails = read_json_file(&details_path).unwrap();
        assert!(original.programs[0].bytecode_hash.is_some());
        for hash in ["", "not-a-hash", "blake3:beef", "blake3:XYZ"] {
            let mut details = original.clone();
            details.programs[0].bytecode_hash = Some(hash.to_string());
            write_json_file(&details_path, &details).unwrap();
            let err = run_debug_validate(&validate_args(&out, Some(&details_path))).unwrap_err();
            assert!(err.contains("has bytecode hash"), "{hash:?}: {err}");
        }
    }

    #[test]
    fn attribution_details_rejects_instruction_without_artifact_counterpart() {
        let temp = tempdir().unwrap();
        let (out, attribution_details_path) = emit_demo(temp.path());

        let mut attribution_details: EthdebugAttributionDetails =
            read_json_file(&attribution_details_path).unwrap();
        let mut extra = attribution_details.instruction_origin_index[0].clone();
        extra.instruction_key = key("bytecode.pc", "demo", "pc:extra").canonical_storage_key();
        extra.pc_start = 99;
        extra.pc_end = 100;
        attribution_details.instruction_origin_index.push(extra);
        attribution_details.origin_attribution_hash =
            ethdebug_origin_attribution_hash(&attribution_details.instruction_origin_index);
        write_json_file(&attribution_details_path, &attribution_details).unwrap();

        let err =
            run_debug_validate(&validate_args(&out, Some(&attribution_details_path))).unwrap_err();
        assert!(err.contains("has no artifact instruction"));
    }

    #[test]
    fn attribution_details_must_cover_the_documents_programs_and_sources() {
        let temp = tempdir().unwrap();
        let (out, attribution_details_path) = emit_demo(temp.path());
        let original: EthdebugAttributionDetails =
            read_json_file(&attribution_details_path).unwrap();
        let args = validate_args(&out, Some(&attribution_details_path));

        let mut renamed_program = original.clone();
        renamed_program.programs[0].contract = "Other".to_string();
        let mut dropped_program = original.clone();
        dropped_program.programs.clear();
        let mut wrong_content_hash = original.clone();
        wrong_content_hash.sources[0].content_hash = blake3_hash_label(b"other");
        let mut extra_source = original.clone();
        extra_source.sources.push(EthdebugSourceIdentity {
            id: 99,
            uri: "file:///extra.fe".to_string(),
            content_hash: blake3_hash_label(b"extra"),
        });
        let mut dropped_instructions = original.clone();
        dropped_instructions.instruction_origin_index.clear();
        dropped_instructions.origin_attribution_hash =
            ethdebug_origin_attribution_hash(&dropped_instructions.instruction_origin_index);
        let mut dropped_source = original;
        dropped_source.sources.clear();
        for (details, expected) in [
            (renamed_program, "has no artifact program"),
            (dropped_program, "is missing artifact program"),
            (wrong_content_hash, "does not match the contents"),
            (dropped_source, "is missing artifact source"),
            (extra_source, "has no artifact source"),
            (
                dropped_instructions,
                "is missing the artifact instruction at offset 4",
            ),
        ] {
            write_json_file(&attribution_details_path, &details).unwrap();
            let err = run_debug_validate(&args).unwrap_err();
            assert!(err.contains(expected), "{expected}: {err}");
        }
    }

    #[test]
    fn ethdebug_schema_is_pinned() {
        let err = ensure_ethdebug_schema("future").unwrap_err();

        assert!(err.contains("unsupported ethdebug version"));
    }

    #[test]
    fn debug_emit_rejects_unimplemented_surfaces() {
        let err = ensure_ethdebug_phase(Some("types")).unwrap_err();
        assert!(err.contains("instruction-source only"));
    }
}
