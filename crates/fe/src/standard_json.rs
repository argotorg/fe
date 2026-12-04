//! `fe build --standard-json`: compile a JSON input to a JSON output, in the
//! shape of Solidity's and Vyper's standard JSON interface.
//!
//! The input is `{ "language": "Fe", "sources": {...}, "settings": {...} }`.
//! `settings` takes the fields of Fe metadata (`--emit metadata`), so a
//! metadata file is itself a valid input. The project is materialized like
//! `--from-metadata` does, and the output is written to stdout as
//! `{ "contracts": {...}, "sources": {...}, "errors": [...] }`. Problems with
//! the input or the code are reported in `errors`, never by the exit code.

use std::{
    collections::{BTreeMap, BTreeSet, HashMap},
    io::Read,
};

use camino::{Utf8Path, Utf8PathBuf};
use codegen::OptLevel;
use common::{
    InputDb,
    diagnostics::{CompleteDiagnostic, Severity},
    file::IngotFileKind,
};
use driver::DriverDataBase;
use hir::{
    hir_def::{HirIngot, TopLevelMod},
    lower::map_file_to_mod,
};
use serde_json::{Map, Value, json};
use url::Url;

use crate::{BuildBackend, dependency_diagnostics::CompilationDiagnostics};

/// The output fields Fe produces, as `outputSelection` paths.
const ABI: &str = "abi";
const BYTECODE: &str = "evm.bytecode.object";
const DEPLOYED_BYTECODE: &str = "evm.deployedBytecode.object";
/// Where the code holds the metadata hashes, in Solar's shape.
const BYTECODE_AUXDATA: &str = "evm.bytecode.cborAuxdata";
const DEPLOYED_BYTECODE_AUXDATA: &str = "evm.deployedBytecode.cborAuxdata";
const METADATA: &str = "metadata";
const OUTPUTS: [&str; 6] = [
    ABI,
    BYTECODE,
    BYTECODE_AUXDATA,
    DEPLOYED_BYTECODE,
    DEPLOYED_BYTECODE_AUXDATA,
    METADATA,
];
/// The outputs that take compiling the code.
const CODE_OUTPUTS: [&str; 4] = [
    BYTECODE,
    BYTECODE_AUXDATA,
    DEPLOYED_BYTECODE,
    DEPLOYED_BYTECODE_AUXDATA,
];

/// The root ingot of an input without `settings.ingots`.
const DEFAULT_INGOT_NAME: &str = "main";
const DEFAULT_INGOT_VERSION: &str = "0.1.0";

/// The fields of Fe metadata that are not compiler input. They are accepted
/// and ignored, so a metadata file can be compiled as it is.
const METADATA_ONLY_FIELDS: [&str; 3] = ["version", "compiler", "output"];

/// Read the input from `input` (`-` for stdin), compile it, and print the
/// output JSON to stdout.
pub fn run(input: &Utf8Path, profile: &str, use_recovery_mode: bool) {
    let output = match read_input(input) {
        Ok(raw) => compile_str(&raw, profile, use_recovery_mode),
        Err(message) => Output::from_error(JsonError::new("IOError", message)),
    };
    println!("{}", output.into_json());
}

/// Compile the input JSON in `raw`.
fn compile_str(raw: &str, profile: &str, use_recovery_mode: bool) -> Output {
    let input: Value = match serde_json::from_str(raw) {
        Ok(input) => input,
        Err(err) => {
            return Output::from_error(JsonError::new(
                "JSONError",
                format!("Failed to parse the input JSON: {err}"),
            ));
        }
    };
    let input = match Input::parse(&input) {
        Ok(input) => input,
        Err(message) => return Output::from_error(JsonError::new("JSONError", message)),
    };
    input.compile(profile, use_recovery_mode)
}

fn read_input(input: &Utf8Path) -> Result<String, String> {
    if input.as_str() == "-" {
        let mut raw = String::new();
        std::io::stdin()
            .read_to_string(&mut raw)
            .map_err(|err| format!("Failed to read the input from stdin: {err}"))?;
        Ok(raw)
    } else {
        std::fs::read_to_string(input.as_std_path())
            .map_err(|err| format!("Failed to read {input}: {err}"))
    }
}

/// A validated input.
struct Input {
    /// `sources` and `settings.ingots`, in the shape `reconstruct_project` reads.
    project: Value,
    source_keys: Vec<String>,
    opt_level: OptLevel,
    /// `(source path, contract path in the file)`.
    compilation_target: Option<(String, String)>,
    selection: OutputSelection,
    /// Warnings about the input itself.
    warnings: Vec<String>,
}

impl Input {
    fn parse(input: &Value) -> Result<Self, String> {
        let input = input
            .as_object()
            .ok_or("The input must be a JSON object.")?;
        for key in input.keys() {
            if !matches!(key.as_str(), "language" | "sources" | "settings")
                && !METADATA_ONLY_FIELDS.contains(&key.as_str())
            {
                return Err(format!("Unknown key \"{key}\" in the input."));
            }
        }
        match input.get("language") {
            Some(Value::String(language)) if language == "Fe" => {}
            Some(Value::String(language)) => {
                return Err(format!(
                    "Only \"language\": \"Fe\" is supported, found \"{language}\"."
                ));
            }
            _ => return Err("The input must have \"language\": \"Fe\".".to_string()),
        }

        let mut warnings = Vec::new();
        if let Some(version) = input
            .get("compiler")
            .and_then(|compiler| compiler.get("version"))
            .and_then(Value::as_str)
        {
            let running = env!("CARGO_PKG_VERSION");
            if version != running {
                warnings.push(format!(
                    "The input was produced by fe {version}, but this is fe {running}. The \
                     bytecode may differ from the original."
                ));
            }
        }

        if let (Some(recorded), Some(running)) = (
            input
                .get("compiler")
                .and_then(|compiler| compiler.get("commit"))
                .and_then(Value::as_str),
            crate::build::compiler_commit(),
        ) && recorded != running
        {
            warnings.push(format!(
                "The input was produced by fe commit {recorded}, but this is fe commit \
                 {running}. The bytecode may differ from the original."
            ));
        }

        // As with an omitted field, `null` selects the default.
        let settings: Map<String, Value> = match input.get("settings") {
            None | Some(Value::Null) => Map::new(),
            Some(Value::Object(settings)) => settings
                .iter()
                .filter(|(_, value)| !value.is_null())
                .map(|(key, value)| (key.clone(), value.clone()))
                .collect(),
            Some(_) => return Err("\"settings\" must be an object.".to_string()),
        };
        for key in settings.keys() {
            if !matches!(
                key.as_str(),
                "ingots"
                    | "optimizer"
                    | "compilationTarget"
                    | "outputSelection"
                    | "evmVersion"
                    | "arithmetic"
                    | "dependencyArithmetic"
            ) {
                return Err(format!("Unknown key \"{key}\" in \"settings\"."));
            }
        }

        check_arithmetic(settings.get("arithmetic"), "settings.arithmetic")?;
        check_arithmetic(
            settings.get("dependencyArithmetic"),
            "settings.dependencyArithmetic",
        )?;
        let ingots = match settings.get("ingots") {
            Some(Value::Array(ingots)) => ingots.clone(),
            Some(_) => return Err("\"settings.ingots\" must be an array.".to_string()),
            None => {
                let mut ingot = json!({
                    "name": DEFAULT_INGOT_NAME,
                    "version": DEFAULT_INGOT_VERSION,
                    "namespace": "",
                });
                if let Some(arithmetic) = settings.get("arithmetic") {
                    ingot["arithmetic"] = arithmetic.clone();
                }
                vec![ingot]
            }
        };
        let namespaces = parse_namespaces(&ingots)?;

        let sources = parse_sources(input.get("sources"), &namespaces)?;
        let source_keys = sources.keys().cloned().collect();

        let opt_level = match settings.get("optimizer") {
            None => OptLevel::O1,
            Some(Value::Object(optimizer)) => {
                if let Some(key) = optimizer.keys().find(|key| *key != "level") {
                    return Err(format!(
                        "Unknown key \"{key}\" in \"settings.optimizer\". Fe takes \
                         {{ \"level\": \"0\" | \"1\" | \"2\" | \"s\" }}."
                    ));
                }
                match optimizer.get("level") {
                    None | Some(Value::Null) => OptLevel::O1,
                    Some(Value::String(level)) => level
                        .parse()
                        .map_err(|err| format!("\"settings.optimizer.level\": {err}"))?,
                    Some(_) => {
                        return Err("\"settings.optimizer.level\" must be a string.".to_string());
                    }
                }
            }
            Some(_) => return Err("\"settings.optimizer\" must be an object.".to_string()),
        };

        match settings.get("evmVersion") {
            None => {}
            Some(Value::String(version)) if version == "osaka" => {}
            Some(other) => {
                return Err(format!(
                    "\"settings.evmVersion\" must be \"osaka\", the only EVM version Fe \
                     targets, found {other}."
                ));
            }
        }

        let compilation_target = match settings.get("compilationTarget") {
            None => None,
            Some(Value::Object(target)) if target.len() == 1 => {
                let (path, name) = target.iter().next().expect("one entry");
                let Some(name) = name.as_str() else {
                    return Err(
                        "\"settings.compilationTarget\" must map a source path to a contract \
                         name."
                            .to_string(),
                    );
                };
                if !sources.contains_key(path) {
                    return Err(format!(
                        "The source \"{path}\" in \"settings.compilationTarget\" is not in \
                         \"sources\"."
                    ));
                }
                Some((path.clone(), name.to_string()))
            }
            Some(_) => {
                return Err(
                    "\"settings.compilationTarget\" must contain exactly one source path and \
                     contract name."
                        .to_string(),
                );
            }
        };

        let selection = OutputSelection::parse(settings.get("outputSelection"))?;

        Ok(Self {
            project: json!({
                "language": "Fe",
                "sources": Value::Object(sources),
                "settings": { "ingots": ingots },
            }),
            source_keys,
            opt_level,
            compilation_target,
            selection,
            warnings,
        })
    }

    fn compile(self, profile: &str, use_recovery_mode: bool) -> Output {
        let mut output = Output::new(&self.source_keys);
        for warning in &self.warnings {
            output.push(JsonError::new("Warning", warning.clone()).severity("warning"));
        }
        if let Err(message) = crate::metadata_input::validate_metadata(&self.project) {
            output.push(JsonError::new("JSONError", message));
            return output;
        }

        let temp = match tempfile::Builder::new()
            .prefix("fe-standard-json")
            .tempdir()
        {
            Ok(temp) => temp,
            Err(err) => {
                output.push(JsonError::new(
                    "IOError",
                    format!("Failed to create a temporary project directory: {err}"),
                ));
                return output;
            }
        };
        // The compiler sees canonical paths; canonicalize so file URLs match.
        let temp_root = match Utf8PathBuf::from_path_buf(temp.path().to_path_buf())
            .map_err(|_| "The temporary directory path is not valid UTF-8.".to_string())
            .and_then(|path| {
                path.canonicalize_utf8()
                    .map_err(|err| format!("Failed to resolve the temporary directory: {err}"))
            }) {
            Ok(root) => root,
            Err(message) => {
                output.push(JsonError::new("IOError", message));
                return output;
            }
        };
        let project = match crate::metadata_input::reconstruct_project(&self.project, &temp_root) {
            Ok(project) => project,
            Err(message) => {
                let message = message.replace(&format!("{temp_root}/"), "");
                output.push(JsonError::new("JSONError", message));
                return output;
            }
        };
        let source_keys: HashMap<Url, String> = project
            .source_files
            .iter()
            .filter_map(|(key, path)| Some((Url::from_file_path(path).ok()?, key.clone())))
            .collect();

        let mut db = BuildBackend::Sonatina.database(profile, use_recovery_mode);
        // A standalone target is built as one, as `--from-metadata` does, so
        // that it records the metadata, and the metadata hash, of the original.
        if let Some(file) = &project.standalone_file {
            let (Ok(url), Ok(content)) = (Url::from_file_path(file), std::fs::read_to_string(file))
            else {
                output.push(JsonError::new(
                    "IOError",
                    format!("Failed to read the source {}", file),
                ));
                return output;
            };
            db.workspace().touch(&mut db, url.clone(), Some(content));
            let Some(file) = db.workspace().get(&db, &url) else {
                output.push(JsonError::new(
                    "IOError",
                    "Could not load the source.".to_string(),
                ));
                return output;
            };
            let ingot = db.top_mod(file).ingot(&db);
            compile_ingot(&db, ingot, &self, &source_keys, &mut output);
            drop(temp);
            return output;
        }
        let Ok(root_url) = Url::from_directory_path(project.root_dir.as_str()) else {
            output.push(JsonError::new(
                "IOError",
                format!("Invalid project directory {}", project.root_dir),
            ));
            return output;
        };
        if driver::init_ingot(&mut db, &root_url) {
            output.push(JsonError::new(
                "IngotError",
                "Failed to resolve the ingots of the input. The details are on stderr.".to_string(),
            ));
            return output;
        }
        let Some(ingot) = db.workspace().containing_ingot(&db, root_url) else {
            output.push(JsonError::new(
                "IngotError",
                "Could not resolve the root ingot.".to_string(),
            ));
            return output;
        };
        compile_ingot(&db, ingot, &self, &source_keys, &mut output);
        drop(temp);
        output
    }
}

/// The namespaces of `settings.ingots`, checked as `reconstruct_project`
/// would, so source keys can be checked before anything is written.
fn parse_namespaces(ingots: &[Value]) -> Result<Vec<String>, String> {
    let mut namespaces = Vec::new();
    for ingot in ingots {
        let Some(ingot) = ingot.as_object() else {
            return Err("Each entry of \"settings.ingots\" must be an object.".to_string());
        };
        for (key, value) in ingot {
            let valid = match key.as_str() {
                "name" | "namespace" | "arithmetic" | "dependencyArithmetic" => value.is_string(),
                "version" => value.is_string() || value.is_null(),
                "dependencies" => value
                    .as_object()
                    .is_some_and(|deps| deps.values().all(Value::is_string)),
                _ => {
                    return Err(format!(
                        "Unknown key \"{key}\" in an entry of \"settings.ingots\"."
                    ));
                }
            };
            if !valid {
                return Err(format!(
                    "\"settings.ingots[].{key}\" has the wrong type: {value}."
                ));
            }
        }
        if !ingot.contains_key("name") {
            return Err("Each entry of \"settings.ingots\" must have a \"name\".".to_string());
        }
        // Checked here because `fe.toml` rejects them with details only on
        // stderr.
        if let Some(version) = ingot.get("version").and_then(Value::as_str)
            && version.parse::<common::ingot::Version>().is_err()
        {
            return Err(format!(
                "\"settings.ingots[].version\" must be a SemVer version, found \"{version}\"."
            ));
        }
        if let Some(alias) = ingot
            .get("dependencies")
            .and_then(Value::as_object)
            .and_then(|deps| {
                deps.keys().find(|alias| {
                    alias.is_empty() || !alias.chars().all(|c| c.is_alphanumeric() || c == '_')
                })
            })
        {
            return Err(format!(
                "The dependency alias \"{alias}\" in \"settings.ingots\" is not a valid ingot \
                 name (letters, digits and \"_\")."
            ));
        }
        for key in ["arithmetic", "dependencyArithmetic"] {
            check_arithmetic(ingot.get(key), &format!("settings.ingots[].{key}"))?;
        }
        match ingot.get("namespace").and_then(Value::as_str) {
            None | Some("") => {}
            // Root sources are keyed `src/...`; a dependency namespace `src`
            // would claim them.
            Some("src") => {
                return Err(
                    "A dependency ingot can't have the namespace \"src\", which root sources use."
                        .to_string(),
                );
            }
            // Dependencies on `std` and `core` resolve to the compiler's own.
            Some(namespace @ ("std" | "core")) => {
                return Err(format!(
                    "A dependency ingot can't have the namespace \"{namespace}\", which the \
                     compiler's own ingot uses."
                ));
            }
            Some(namespace) if namespaces.iter().any(|other| other == namespace) => {
                return Err(format!(
                    "Two entries of \"settings.ingots\" have the namespace \"{namespace}\"."
                ));
            }
            Some(namespace) => namespaces.push(namespace.to_string()),
        }
    }
    Ok(namespaces)
}

/// `arithmetic` is `"checked"` or `"unchecked"`; `dependencyArithmetic` may
/// also be `"defer"`.
fn check_arithmetic(value: Option<&Value>, what: &str) -> Result<(), String> {
    match value {
        None => Ok(()),
        Some(Value::String(mode)) if matches!(mode.as_str(), "checked" | "unchecked") => Ok(()),
        Some(Value::String(mode)) if mode == "defer" && what.ends_with("dependencyArithmetic") => {
            Ok(())
        }
        Some(other) => Err(format!("\"{what}\" has an unknown value: {other}.")),
    }
}

/// Check `sources`: each entry has string `content`, a matching `keccak256`
/// if one is given, and a key that `reconstruct_project` writes under the
/// `src/` directory of an ingot. Returns the entries with `content` only.
fn parse_sources(
    sources: Option<&Value>,
    namespaces: &[String],
) -> Result<Map<String, Value>, String> {
    let sources = match sources {
        Some(Value::Object(sources)) if !sources.is_empty() => sources,
        Some(Value::Object(_)) => return Err("\"sources\" is empty.".to_string()),
        _ => return Err("The input must have a \"sources\" object.".to_string()),
    };
    let mut checked = Map::new();
    let mut targets: HashMap<String, String> = HashMap::new();
    for (key, source) in sources {
        let Some(source) = source.as_object() else {
            return Err(format!("The source \"{key}\" must be an object."));
        };
        if source.contains_key("urls") {
            return Err(format!(
                "The source \"{key}\" has \"urls\". Fe only takes the source text as \"content\"."
            ));
        }
        if let Some(field) = source
            .keys()
            .find(|field| !matches!(field.as_str(), "content" | "keccak256"))
        {
            return Err(format!("Unknown key \"{field}\" in the source \"{key}\"."));
        }
        let Some(content) = source.get("content").and_then(Value::as_str) else {
            return Err(format!(
                "The source \"{key}\" must have string \"content\"."
            ));
        };
        if let Some(hash) = source.get("keccak256").filter(|hash| !hash.is_null()) {
            let expected = crate::build::keccak256_hex(content.as_bytes());
            if hash.as_str().map(str::to_ascii_lowercase) != Some(expected.clone()) {
                return Err(format!(
                    "The \"keccak256\" of the source \"{key}\" does not match its content \
                     ({expected})."
                ));
            }
        }
        let rel = namespaces
            .iter()
            .find_map(|namespace| key.strip_prefix(&format!("{namespace}/")))
            .unwrap_or(key);
        let in_src = rel
            .strip_prefix("src/")
            .is_some_and(|rest| !rest.is_empty());
        let bare = !rel.contains('/');
        let file_name = rel.rsplit('/').next().unwrap_or(rel);
        if file_name == ".fe" || !rel.ends_with(".fe") || !(in_src || bare) {
            return Err(format!(
                "The source \"{key}\" must be a \".fe\" file under \"src/\" of the root \
                 ingot, or under \"<namespace>/src/\" of a dependency ingot."
            ));
        }
        // `reconstruct_project` writes a bare key under `src/`.
        let namespace = &key[..key.len() - rel.len()];
        let target = if bare {
            format!("{namespace}src/{rel}")
        } else {
            key.clone()
        };
        if let Some(other) = targets.insert(target, key.clone()) {
            return Err(format!(
                "The sources \"{other}\" and \"{key}\" name the same file."
            ));
        }
        checked.insert(key.clone(), json!({ "content": content }));
    }
    Ok(checked)
}

fn compile_ingot<'db>(
    db: &'db DriverDataBase,
    ingot: hir::Ingot<'db>,
    input: &Input,
    source_keys: &HashMap<Url, String>,
    output: &mut Output,
) {
    if !crate::workspace_ingot::ingot_has_source_files(db, ingot) {
        output.push(JsonError::new(
            "IngotError",
            "The root ingot has no sources. Root sources are keyed \"src/...\".".to_string(),
        ));
        return;
    }

    let diagnostics = CompilationDiagnostics::for_ingot(db, ingot);
    let mut has_errors = false;
    for diag in diagnostics.hir.complete_diagnostics(db) {
        has_errors |= diag.severity == Severity::Error;
        output.push(JsonError::from_diagnostic(db, &diag, source_keys, None));
    }
    for entry in diagnostics.dependencies.entries(db) {
        has_errors = true;
        if entry.missing_source_files {
            output.push(JsonError::new(
                "IngotError",
                format!(
                    "{}\nCould not find source files for the ingot.",
                    entry.header
                ),
            ));
        }
        for diag in &entry.diagnostics {
            output.push(JsonError::from_diagnostic(
                db,
                diag,
                source_keys,
                Some(&entry.header),
            ));
        }
    }
    for diag in &diagnostics.mir {
        has_errors |= diag.severity == Severity::Error;
        output.push(JsonError::from_diagnostic(db, diag, source_keys, None));
    }
    if has_errors {
        return;
    }
    for func in mir::exported_funcs(db, ingot.root_mod(db)) {
        has_errors = true;
        output.push(JsonError::new(
            "Error",
            format!(
                "`#[unsafe(export)]` requires `--backend native`, but `{}` is exported",
                func.scope().pretty_path(db).unwrap_or_default()
            ),
        ));
    }
    if has_errors {
        return;
    }

    // The source key of each root module.
    let mut module_keys: Vec<(TopLevelMod<'_>, &str)> = Vec::new();
    for (url, file) in ingot.files(db).iter() {
        if file.kind(db) != Some(IngotFileKind::Source) {
            continue;
        }
        if let Some(key) = source_keys.get(&url) {
            module_keys.push((map_file_to_mod(db, file), key));
        }
    }
    let key_of = |top_mod: TopLevelMod<'_>| {
        module_keys
            .iter()
            .find(|(candidate, _)| *candidate == top_mod)
            .map(|(_, key)| *key)
    };

    // The contracts to output, with the fields selected for each.
    let contracts = mir::ingot_contracts(db, ingot);
    if contracts.is_empty() && input.compilation_target.is_none() {
        output.push(
            JsonError::new(
                "Warning",
                "The root ingot defines no contracts, so there is nothing to output.".to_string(),
            )
            .severity("warning"),
        );
    }
    let mut selected = Vec::new();
    for declared in contracts {
        let Some(key) = key_of(declared.top_mod) else {
            continue;
        };
        if let Some((target_key, target_name)) = &input.compilation_target
            && (target_key != key || *target_name != declared.path_in_file)
        {
            continue;
        }
        let fields = input.selection.fields(key, &declared.path_in_file);
        if !fields.is_empty() {
            selected.push((key, declared, fields));
        }
    }
    if let Some((key, name)) = &input.compilation_target
        && !contracts
            .iter()
            .any(|declared| key_of(declared.top_mod) == Some(key) && declared.path_in_file == *name)
    {
        output.push(JsonError::new(
            "Error",
            format!(
                "\"{key}\" does not define the contract \"{name}\" in \
                 \"settings.compilationTarget\"."
            ),
        ));
        return;
    }

    // A compilation target is built from its module alone, as
    // `--from-metadata` does; otherwise the ingot is built as `fe build` does.
    let wants_code = |fields: &BTreeSet<&str>| CODE_OUTPUTS.iter().any(|f| fields.contains(f));
    let mut owners = Vec::new();
    let bytecode = if selected.iter().any(|(_, _, fields)| wants_code(fields)) {
        let crate::build::MetadataTrailers {
            trailers,
            owners: trailer_owners,
            ..
        } = crate::build::metadata_trailers(db, ingot, input.opt_level);
        owners = trailer_owners;
        let trailers = &trailers;
        let result = match (&input.compilation_target, selected.as_slice()) {
            (Some(_), [(_, declared, _)]) => codegen::emit_module_sonatina_bytecode(
                db,
                declared.top_mod,
                input.opt_level,
                Some(declared.name.as_str()),
                trailers,
            ),
            _ => codegen::emit_ingot_sonatina_bytecode(db, ingot, input.opt_level, None, trailers),
        };
        match result {
            Ok(bytecode) => bytecode,
            Err(err) => {
                output.push(JsonError::new(
                    "CodegenError",
                    format!("Failed to compile Sonatina bytecode: {err}"),
                ));
                return;
            }
        }
    } else {
        BTreeMap::new()
    };

    let metadata = if selected
        .iter()
        .any(|(_, _, fields)| fields.contains(METADATA))
    {
        let names: Vec<String> = selected
            .iter()
            .filter(|(_, _, fields)| fields.contains(METADATA))
            .map(|(_, declared, _)| declared.name.clone())
            .collect();
        let metadata = crate::build::contract_metadata(db, ingot, &names, input.opt_level);
        for warning in metadata.warnings {
            output.push(JsonError::new("Warning", warning).severity("warning"));
        }
        for error in metadata.errors {
            output.push(JsonError::new("Error", error));
        }
        metadata.values
    } else {
        BTreeMap::new()
    };

    for (key, declared, fields) in selected {
        let mut contract = Map::new();
        if fields.contains(ABI) {
            let abi = match declared.contract() {
                None => json!([]),
                Some(contract) => match crate::abi::generate_contract_abi(db, contract) {
                    Ok(abi) => {
                        for warning in abi.warnings {
                            output.push(JsonError::new("Warning", warning).severity("warning"));
                        }
                        serde_json::from_str(&abi.json).unwrap_or_else(|_| json!([]))
                    }
                    Err(err) => {
                        output.push(JsonError::new(
                            "Error",
                            format!("Failed to generate ABI for {}: {err}", declared.name),
                        ));
                        continue;
                    }
                },
            };
            contract.insert("abi".to_string(), abi);
        }
        if wants_code(&fields) {
            let Some(code) = bytecode.get(&declared.name) else {
                output.push(JsonError::new(
                    "CodegenError",
                    format!("Sonatina did not emit bytecode for {}.", declared.name),
                ));
                continue;
            };
            for warning in crate::build::contract_size_warnings(
                &declared.name,
                code.runtime.len(),
                code.deploy.len(),
            ) {
                output.push(JsonError::new("Warning", warning).severity("warning"));
            }
            let mut evm = Map::new();
            for (name, code, object, auxdata) in [
                ("bytecode", &code.deploy, BYTECODE, BYTECODE_AUXDATA),
                (
                    "deployedBytecode",
                    &code.runtime,
                    DEPLOYED_BYTECODE,
                    DEPLOYED_BYTECODE_AUXDATA,
                ),
            ] {
                let mut output = Map::new();
                if fields.contains(object) {
                    output.insert("object".to_string(), Value::String(hex::encode(code)));
                }
                if fields.contains(auxdata) {
                    output.insert("cborAuxdata".to_string(), cbor_auxdata(code, &owners));
                }
                if !output.is_empty() {
                    evm.insert(name.to_string(), Value::Object(output));
                }
            }
            contract.insert("evm".to_string(), Value::Object(evm));
        }
        if fields.contains(METADATA)
            && let Some(value) = metadata.get(&declared.name)
        {
            contract.insert(
                "metadata".to_string(),
                Value::String(crate::build::metadata_json(value)),
            );
        }
        output
            .contracts
            .entry(key.to_string())
            .or_default()
            .insert(declared.path_in_file.clone(), Value::Object(contract));
    }
    // As for compile errors, an error in any contract leaves `contracts`
    // empty rather than partial.
    if output.errors.iter().any(|error| error.severity == "error") {
        output.contracts.clear();
    }
}

/// Where `code` holds the trailers of `owners`, in Solar's shape: `{ owner:
/// [{ "offset": <byte offset>, "value": "0x<trailer>" }] }`. A contract that
/// deploys another holds the other's trailer as well as its own.
fn cbor_auxdata(code: &[u8], owners: &[(String, Vec<u8>)]) -> Value {
    let mut auxdata = Map::new();
    for (owner, trailer) in owners {
        let positions: Vec<Value> = code
            .windows(trailer.len())
            .enumerate()
            .filter(|(_, window)| window == trailer)
            .map(|(offset, _)| json!({ "offset": offset, "value": format!("0x{}", hex::encode(trailer)) }))
            .collect();
        if !positions.is_empty() {
            auxdata.insert(owner.clone(), Value::Array(positions));
        }
    }
    Value::Object(auxdata)
}

/// `settings.outputSelection`, in Solidity's shape (`{ file: { contract:
/// [fields] } }`) or Vyper's (`{ file: [fields] }`), with `*` for any file
/// or contract. Without it, every field of every contract is output.
struct OutputSelection(Option<Vec<SelectionEntry>>);

/// The outputs requested for a file, or for one contract in it.
struct SelectionEntry {
    file: String,
    /// `None` in Vyper's shape, which selects every contract of the file.
    contract: Option<String>,
    outputs: Vec<String>,
}

impl OutputSelection {
    fn parse(selection: Option<&Value>) -> Result<Self, String> {
        let Some(selection) = selection else {
            return Ok(Self(None));
        };
        let error = || {
            "\"settings.outputSelection\" must map source paths to a list of outputs, or to \
             contract names that map to a list of outputs."
                .to_string()
        };
        let fields_of = |value: &Value| -> Result<Vec<String>, String> {
            value
                .as_array()
                .ok_or_else(error)?
                .iter()
                .map(|field| field.as_str().map(str::to_string).ok_or_else(error))
                .collect()
        };
        let mut entries = Vec::new();
        for (file, by_file) in selection.as_object().ok_or_else(error)? {
            match by_file {
                Value::Array(_) => entries.push(SelectionEntry {
                    file: file.clone(),
                    contract: None,
                    outputs: fields_of(by_file)?,
                }),
                Value::Object(by_contract) => {
                    for (contract, fields) in by_contract {
                        entries.push(SelectionEntry {
                            file: file.clone(),
                            contract: Some(contract.clone()),
                            outputs: fields_of(fields)?,
                        });
                    }
                }
                _ => return Err(error()),
            }
        }
        Ok(Self(Some(entries)))
    }

    /// The outputs selected for `contract` in `file`.
    fn fields(&self, file: &str, contract: &str) -> BTreeSet<&'static str> {
        let Some(entries) = &self.0 else {
            return OUTPUTS.into_iter().collect();
        };
        let mut fields = BTreeSet::new();
        for entry in entries {
            if entry.file != "*" && entry.file != file {
                continue;
            }
            // Solidity's `""` contract selects outputs of the whole file
            // (such as the AST), which Fe doesn't produce.
            match entry.contract.as_deref() {
                Some("*") | None => {}
                Some(name) if name == contract => {}
                Some(_) => continue,
            }
            for output in OUTPUTS {
                // `evm` and `evm.*` both select every output under `evm`.
                if entry.outputs.iter().any(|request| {
                    let request = request.strip_suffix(".*").unwrap_or(request);
                    request == "*"
                        || request == output
                        || output
                            .strip_prefix(request)
                            .is_some_and(|rest| rest.starts_with('.'))
                }) {
                    fields.insert(output);
                }
            }
        }
        fields
    }
}

/// The output JSON.
struct Output {
    contracts: BTreeMap<String, Map<String, Value>>,
    sources: Vec<String>,
    errors: Vec<JsonError>,
}

impl Output {
    fn new(source_keys: &[String]) -> Self {
        let mut sources = source_keys.to_vec();
        sources.sort();
        Self {
            contracts: BTreeMap::new(),
            sources,
            errors: Vec::new(),
        }
    }

    fn from_error(error: JsonError) -> Self {
        let mut output = Self::new(&[]);
        output.push(error);
        output
    }

    /// Add `error`, unless the same entry is already there (the ABI and the
    /// metadata of a contract report the same ABI problems).
    fn push(&mut self, error: JsonError) {
        let duplicate = self.errors.iter().any(|other| {
            other.severity == error.severity
                && other.message == error.message
                && other.source_location == error.source_location
        });
        if !duplicate {
            self.errors.push(error);
        }
    }

    fn into_json(self) -> Value {
        let mut output = Map::new();
        output.insert("compiler".to_string(), Value::String(compiler_version()));
        if !self.errors.is_empty() {
            output.insert(
                "errors".to_string(),
                Value::Array(self.errors.into_iter().map(JsonError::into_json).collect()),
            );
        }
        output.insert(
            "sources".to_string(),
            Value::Object(
                self.sources
                    .into_iter()
                    .enumerate()
                    .map(|(id, key)| (key, json!({ "id": id })))
                    .collect(),
            ),
        );
        output.insert(
            "contracts".to_string(),
            Value::Object(
                self.contracts
                    .into_iter()
                    .map(|(key, contracts)| (key, Value::Object(contracts)))
                    .collect(),
            ),
        );
        Value::Object(output)
    }
}

/// `fe-<version>`, with `+commit.<hash>` when the build knows its commit.
fn compiler_version() -> String {
    let version = env!("CARGO_PKG_VERSION");
    match option_env!("FE_GIT_HASH").filter(|hash| !hash.is_empty()) {
        Some(hash) => format!("fe-{version}+commit.{hash}"),
        None => format!("fe-{version}"),
    }
}

/// An entry of `errors`, in Solidity's shape.
struct JsonError {
    kind: &'static str,
    severity: &'static str,
    message: String,
    formatted_message: Option<String>,
    source_location: Option<(String, u32, u32)>,
}

impl JsonError {
    fn new(kind: &'static str, message: String) -> Self {
        Self {
            kind,
            severity: "error",
            message,
            formatted_message: None,
            source_location: None,
        }
    }

    fn severity(mut self, severity: &'static str) -> Self {
        self.severity = severity;
        self
    }

    fn from_diagnostic(
        db: &DriverDataBase,
        diag: &CompleteDiagnostic,
        source_keys: &HashMap<Url, String>,
        context: Option<&str>,
    ) -> Self {
        let (kind, severity) = match diag.severity {
            Severity::Error => ("Error", "error"),
            Severity::Warning => ("Warning", "warning"),
            Severity::Note => ("Info", "info"),
        };
        let mut formatted = db.format_complete_diagnostics(std::slice::from_ref(diag));
        if let Some(context) = context {
            formatted = format!("{context}\n\n{formatted}");
        }
        let source_location = diag.primary_span().and_then(|span| {
            let key = source_keys.get(&span.file.url(db)?)?;
            Some((
                key.clone(),
                u32::from(span.range.start()),
                u32::from(span.range.end()),
            ))
        });
        Self {
            kind,
            severity,
            message: diag.message.clone(),
            formatted_message: Some(formatted),
            source_location,
        }
    }

    fn into_json(self) -> Value {
        let mut error = Map::new();
        error.insert("severity".to_string(), Value::String(self.severity.into()));
        error.insert("type".to_string(), Value::String(self.kind.into()));
        error.insert("component".to_string(), Value::String("general".into()));
        let formatted = self
            .formatted_message
            .unwrap_or_else(|| format!("{}: {}", self.kind, self.message));
        error.insert("message".to_string(), Value::String(self.message));
        error.insert("formattedMessage".to_string(), Value::String(formatted));
        if let Some((file, start, end)) = self.source_location {
            error.insert(
                "sourceLocation".to_string(),
                json!({ "file": file, "start": start, "end": end }),
            );
        }
        Value::Object(error)
    }
}
