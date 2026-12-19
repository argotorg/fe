//! `fe build --standard-json`: JSON input on stdin (or from a file), JSON
//! output on stdout, in the shape of `solc --standard-json`.

use std::{
    fs,
    io::Write,
    path::Path,
    process::{Command, Stdio},
};

use serde_json::{Value, json};
use tempfile::tempdir;

fn fe_binary() -> &'static str {
    env!("CARGO_BIN_EXE_fe")
}

fn run_fe(args: &[&str], stdin: Option<&str>) -> (String, String, i32) {
    let mut child = Command::new(fe_binary())
        .args(args)
        .env("NO_COLOR", "1")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap_or_else(|_| panic!("Failed to spawn fe {args:?}"));
    let mut child_stdin = child.stdin.take().expect("child stdin");
    if let Some(stdin) = stdin {
        child_stdin
            .write_all(stdin.as_bytes())
            .expect("write stdin");
    }
    drop(child_stdin);
    let output = child.wait_with_output().expect("wait for fe");
    (
        String::from_utf8_lossy(&output.stdout).into_owned(),
        String::from_utf8_lossy(&output.stderr).into_owned(),
        output.status.code().unwrap_or(-1),
    )
}

/// Compile `input` with `fe build --standard-json`. The process must exit with
/// 0 and print nothing but the output JSON on stdout.
fn standard_json(input: &Value) -> Value {
    let (stdout, stderr, exit_code) = run_fe(
        &["build", "--standard-json"],
        Some(&serde_json::to_string(input).expect("serialize input")),
    );
    assert_eq!(exit_code, 0, "fe build --standard-json failed:\n{stderr}");
    serde_json::from_str(&stdout)
        .unwrap_or_else(|err| panic!("stdout is not JSON ({err}):\n{stdout}\nstderr:\n{stderr}"))
}

fn errors(output: &Value) -> Vec<&Value> {
    output["errors"]
        .as_array()
        .map(|errors| errors.iter().collect())
        .unwrap_or_default()
}

fn error_messages(output: &Value) -> Vec<String> {
    errors(output)
        .iter()
        .filter(|error| error["severity"] == "error")
        .map(|error| error["message"].as_str().unwrap_or_default().to_string())
        .collect()
}

fn assert_no_errors(output: &Value) {
    let messages = error_messages(output);
    assert!(messages.is_empty(), "unexpected errors: {messages:#?}");
}

/// Build `project` with `fe build` and return the output directory.
fn fe_build(project: &Path, extra: &[&str]) -> std::path::PathBuf {
    let out_dir = project.join("out");
    let mut args = vec![
        "build",
        "--emit",
        "bytecode,runtime-bytecode,abi,metadata",
        "--out-dir",
        out_dir.to_str().expect("out utf8"),
    ];
    args.extend_from_slice(extra);
    args.push(project.to_str().expect("project utf8"));
    let (stdout, stderr, exit_code) = run_fe(&args, None);
    assert_eq!(exit_code, 0, "fe build failed:\n{stdout}\n{stderr}");
    out_dir
}

fn read(path: &Path) -> String {
    fs::read_to_string(path).unwrap_or_else(|err| panic!("read {}: {err}", path.display()))
}

fn write(path: &Path, contents: &str) {
    fs::create_dir_all(path.parent().expect("parent")).expect("create dir");
    fs::write(path, contents).unwrap_or_else(|err| panic!("write {}: {err}", path.display()));
}

/// The output of `fe build` for the artifact `base` matches `contract` of the
/// standard JSON output.
fn assert_matches_artifacts(contract: &Value, out_dir: &Path, base: &str) {
    assert_eq!(
        contract["evm"]["bytecode"]["object"].as_str(),
        Some(read(&out_dir.join(format!("{base}.bin"))).trim()),
        "creation bytecode of {base}"
    );
    assert_eq!(
        contract["evm"]["deployedBytecode"]["object"].as_str(),
        Some(read(&out_dir.join(format!("{base}.runtime.bin"))).trim()),
        "runtime bytecode of {base}"
    );
    let abi_path = out_dir.join(format!("{base}.abi.json"));
    let expected_abi: Value = if abi_path.exists() {
        serde_json::from_str(&read(&abi_path)).expect("abi json")
    } else {
        json!([])
    };
    assert_eq!(contract["abi"], expected_abi, "ABI of {base}");
    let metadata: Value =
        serde_json::from_str(contract["metadata"].as_str().expect("metadata string"))
            .expect("metadata json");
    let expected_metadata: Value =
        serde_json::from_str(&read(&out_dir.join(format!("{base}.metadata.json"))))
            .expect("metadata file json");
    assert_eq!(metadata, expected_metadata, "metadata of {base}");
}

/// An ingot `app` that depends on an ingot `helpers`, with a contract that
/// calls a dependency function from two places.
fn write_app_with_dependency(root: &Path) -> std::path::PathBuf {
    write(
        &root.join("helpers/fe.toml"),
        "[ingot]\nname = \"helpers\"\nversion = \"0.2.0\"\n",
    );
    write(
        &root.join("helpers/src/lib.fe"),
        "pub fn mix(x: u256) -> u256 {\n    x * 5 + 1\n}\n",
    );
    write(
        &root.join("app/fe.toml"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nhelpers = { path = \"../helpers\" }\n",
    );
    write(
        &root.join("app/src/lib.fe"),
        r#"use helpers::mix

pub msg AppMsg {
    #[selector = sol("run(uint256)")]
    Run { x: u256 } -> u256,
}

pub contract App {
    init(seed: u256) {
        let _ = mix(x: seed)
    }

    recv AppMsg {
        Run { x } -> u256 {
            mix(x: x) + mix(x: x + 1)
        }
    }
}
"#,
    );
    root.join("app")
}

#[test]
fn metadata_file_is_a_standard_json_input() {
    let temp = tempdir().expect("tempdir");
    let app = write_app_with_dependency(temp.path());
    let out_dir = fe_build(&app, &["-O", "s"]);
    let metadata: Value =
        serde_json::from_str(&read(&out_dir.join("App.metadata.json"))).expect("metadata");

    let output = standard_json(&metadata);
    assert_no_errors(&output);
    assert_matches_artifacts(&output["contracts"]["src/lib.fe"]["App"], &out_dir, "App");
    assert_eq!(
        output["sources"],
        json!({ "helpers/src/lib.fe": { "id": 0 }, "src/lib.fe": { "id": 1 } })
    );
    assert!(
        output["compiler"].as_str().is_some_and(
            |compiler| compiler.starts_with(&format!("fe-{}", env!("CARGO_PKG_VERSION")))
        ),
        "compiler: {}",
        output["compiler"]
    );
}

#[test]
fn reads_the_input_from_a_file() {
    let temp = tempdir().expect("tempdir");
    let app = write_app_with_dependency(temp.path());
    let out_dir = fe_build(&app, &[]);
    let metadata_path = out_dir.join("App.metadata.json");

    let (stdout, stderr, exit_code) = run_fe(
        &[
            "build",
            "--standard-json",
            metadata_path.to_str().expect("metadata utf8"),
        ],
        None,
    );
    assert_eq!(exit_code, 0, "{stderr}");
    let output: Value = serde_json::from_str(&stdout).expect("stdout json");
    assert_no_errors(&output);
    assert_matches_artifacts(&output["contracts"]["src/lib.fe"]["App"], &out_dir, "App");
}

#[test]
fn outputs_every_contract_of_the_root_ingot_by_file_and_path() {
    let temp = tempdir().expect("tempdir");
    let project = temp.path().join("multi");
    write(
        &project.join("fe.toml"),
        "[ingot]\nname = \"multi\"\nversion = \"0.1.0\"\n",
    );
    let lib = r#"pub msg M {
    #[selector = sol("get()")]
    Get -> u256,
}

pub contract Vault {
    recv M {
        Get -> u256 { 1 }
    }
}

pub contract Other {
}
"#;
    let vault = "pub contract Vault {\n}\n";
    let inner = "pub mod deep {\n    pub contract Foo {\n    }\n}\n";
    write(&project.join("src/lib.fe"), lib);
    write(&project.join("src/vault.fe"), vault);
    write(&project.join("src/inner.fe"), inner);
    let out_dir = fe_build(&project, &[]);

    let output = standard_json(&json!({
        "language": "Fe",
        "sources": {
            "src/lib.fe": { "content": lib },
            "src/vault.fe": { "content": vault },
            "src/inner.fe": { "content": inner },
        },
        "settings": {
            "ingots": [{ "name": "multi", "version": "0.1.0", "namespace": "" }],
        },
    }));
    assert_no_errors(&output);
    let contracts = &output["contracts"];
    // Contracts are keyed by their path in the file, so the two `Vault`s keep
    // their names; `fe build` gives their artifacts qualified names.
    assert_matches_artifacts(&contracts["src/lib.fe"]["Vault"], &out_dir, "lib__Vault");
    assert_matches_artifacts(
        &contracts["src/vault.fe"]["Vault"],
        &out_dir,
        "lib__vault__Vault",
    );
    assert_matches_artifacts(&contracts["src/lib.fe"]["Other"], &out_dir, "Other");
    assert_matches_artifacts(&contracts["src/inner.fe"]["deep::Foo"], &out_dir, "Foo");
    assert_eq!(contracts.as_object().map(|files| files.len()), Some(3));

    // Each contract's metadata builds that contract alone, to the same code.
    for (file, name, base) in [
        ("src/lib.fe", "Vault", "lib__Vault"),
        ("src/vault.fe", "Vault", "lib__vault__Vault"),
        ("src/inner.fe", "deep::Foo", "Foo"),
    ] {
        let metadata: Value = serde_json::from_str(
            contracts[file][name]["metadata"]
                .as_str()
                .expect("metadata"),
        )
        .expect("metadata json");
        let alone = standard_json(&metadata);
        assert_no_errors(&alone);
        assert_eq!(
            alone["contracts"].as_object().map(|files| files.len()),
            Some(1),
            "{file}:{name} alone"
        );
        assert_matches_artifacts(&alone["contracts"][file][name], &out_dir, base);
    }
}

#[test]
fn input_without_ingots_builds_a_root_ingot_named_main() {
    let source = "pub contract C {\n}\n";
    let temp = tempdir().expect("tempdir");
    let project = temp.path().join("main");
    write(
        &project.join("fe.toml"),
        "[ingot]\nname = \"main\"\nversion = \"0.1.0\"\n",
    );
    write(&project.join("src/lib.fe"), source);
    let out_dir = fe_build(&project, &[]);

    let output = standard_json(&json!({
        "language": "Fe",
        "sources": { "src/lib.fe": { "content": source } },
    }));
    assert_no_errors(&output);
    assert_matches_artifacts(&output["contracts"]["src/lib.fe"]["C"], &out_dir, "C");
}

#[test]
fn a_bare_source_key_keeps_its_key() {
    let output = standard_json(&json!({
        "language": "Fe",
        "sources": { "counter.fe": { "content": "pub contract C {\n}\n" } },
    }));
    assert_no_errors(&output);
    assert!(
        output["contracts"]["counter.fe"]["C"]["evm"]["deployedBytecode"]["object"]
            .as_str()
            .is_some_and(|code| !code.is_empty())
    );
}

#[test]
fn output_selection_takes_solidity_and_vyper_shapes() {
    let sources = json!({
        "src/lib.fe": { "content": "pub contract C {\n}\n\npub contract D {\n}\n" },
    });
    let fields = |output: &Value| -> Vec<(String, String, Vec<String>)> {
        let mut found = Vec::new();
        for (file, contracts) in output["contracts"].as_object().expect("contracts") {
            for (name, contract) in contracts.as_object().expect("contract map") {
                let mut keys: Vec<String> = Vec::new();
                for (key, value) in contract.as_object().expect("contract") {
                    match value.as_object() {
                        Some(inner) if key == "evm" => {
                            keys.extend(inner.keys().map(|inner| format!("evm.{inner}")));
                        }
                        _ => keys.push(key.clone()),
                    }
                }
                keys.sort();
                found.push((file.clone(), name.clone(), keys));
            }
        }
        found
    };
    let compile = |selection: Value| {
        let output = standard_json(&json!({
            "language": "Fe",
            "sources": sources,
            "settings": { "outputSelection": selection },
        }));
        assert_no_errors(&output);
        fields(&output)
    };
    let strings = |fields: &[&str]| fields.iter().map(|f| f.to_string()).collect::<Vec<_>>();

    // Vyper: a list of outputs for every contract of the file.
    assert_eq!(
        compile(json!({ "src/lib.fe": ["abi", "evm.bytecode"] })),
        vec![
            (
                "src/lib.fe".into(),
                "C".into(),
                strings(&["abi", "evm.bytecode"])
            ),
            (
                "src/lib.fe".into(),
                "D".into(),
                strings(&["abi", "evm.bytecode"])
            ),
        ]
    );
    // Solidity: by contract, with wildcards. Outputs Fe doesn't produce, such
    // as source maps, are left out.
    assert_eq!(
        compile(json!({
            "*": { "D": ["evm.deployedBytecode.object", "evm.deployedBytecode.sourceMap", "metadata"] },
        })),
        vec![(
            "src/lib.fe".into(),
            "D".into(),
            strings(&["evm.deployedBytecode", "metadata"])
        )]
    );
    // `X.*`, as solc tooling writes it, selects the outputs under `X`.
    assert_eq!(
        compile(json!({ "*": { "C": ["evm.bytecode.*", "evm.deployedBytecode.*"] } })),
        vec![(
            "src/lib.fe".into(),
            "C".into(),
            strings(&["evm.bytecode", "evm.deployedBytecode"])
        )]
    );
    assert_eq!(
        compile(json!({ "*": { "*": ["*"] } })),
        vec![
            (
                "src/lib.fe".into(),
                "C".into(),
                strings(&["abi", "evm.bytecode", "evm.deployedBytecode", "metadata"])
            ),
            (
                "src/lib.fe".into(),
                "D".into(),
                strings(&["abi", "evm.bytecode", "evm.deployedBytecode", "metadata"])
            ),
        ]
    );
    assert_eq!(compile(json!({ "*": { "*": [] } })), vec![]);
}

#[test]
fn compile_errors_are_reported_with_source_locations() {
    let source = "pub contract C {\n}\n\nfn f() -> u256 { true }\n";
    let output = standard_json(&json!({
        "language": "Fe",
        "sources": { "src/lib.fe": { "content": source } },
    }));
    let errors = errors(&output);
    assert_eq!(errors.len(), 1, "errors: {errors:#?}");
    let error = errors[0];
    assert_eq!(error["severity"], "error");
    assert_eq!(error["type"], "Error");
    // solc consumers parse `errorCode` as a number, so Fe's code is only in
    // the formatted message.
    assert!(error.get("errorCode").is_none(), "{error}");
    assert_eq!(error["message"], "type mismatch");
    let start = source.find("true").expect("true") as u64;
    assert_eq!(
        error["sourceLocation"],
        json!({ "file": "src/lib.fe", "start": start, "end": start + 4 })
    );
    assert!(
        error["formattedMessage"]
            .as_str()
            .is_some_and(
                |message| message.starts_with("error[8-0000]: type mismatch")
                    && message.contains("src/lib.fe:4:18")
            ),
        "{}",
        error["formattedMessage"]
    );
    assert_eq!(output["contracts"], json!({}));
}

#[test]
fn dependency_errors_name_the_dependency_source() {
    let temp = tempdir().expect("tempdir");
    let app = write_app_with_dependency(temp.path());
    let out_dir = fe_build(&app, &[]);
    let mut metadata: Value =
        serde_json::from_str(&read(&out_dir.join("App.metadata.json"))).expect("metadata");
    let broken = "pub fn mix(x: u256) -> u256 {\n    true\n}\n";
    metadata["sources"]["helpers/src/lib.fe"] = json!({ "content": broken });

    let output = standard_json(&metadata);
    let errors = errors(&output);
    assert_eq!(errors.len(), 1, "errors: {errors:#?}");
    let start = broken.find("true").expect("true") as u64;
    assert_eq!(
        errors[0]["sourceLocation"],
        json!({ "file": "helpers/src/lib.fe", "start": start, "end": start + 4 })
    );
    let formatted = errors[0]["formattedMessage"].as_str().expect("formatted");
    assert!(
        formatted.starts_with("Dependency: helpers (version: 0.2.0)\n"),
        "{formatted}"
    );
    assert!(!formatted.contains("fe-standard-json"), "{formatted}");
}

#[test]
fn invalid_input_is_reported_in_errors() {
    let source = json!({ "src/lib.fe": { "content": "pub contract C {\n}\n" } });
    let cases: Vec<(&str, String, &str)> = vec![
        (
            "not JSON",
            "{\"language\": \"Fe\",".to_string(),
            "Failed to parse the input JSON",
        ),
        (
            "another language",
            json!({ "language": "Solidity", "sources": source }).to_string(),
            "Only \"language\": \"Fe\" is supported",
        ),
        (
            "an unknown top-level key",
            json!({ "language": "Fe", "sources": source, "interfaces": {} }).to_string(),
            "Unknown key \"interfaces\" in the input.",
        ),
        (
            "an unknown setting",
            json!({ "language": "Fe", "sources": source, "settings": { "remappings": [] } })
                .to_string(),
            "Unknown key \"remappings\" in \"settings\".",
        ),
        (
            "Solidity optimizer settings",
            json!({
                "language": "Fe",
                "sources": source,
                "settings": { "optimizer": { "enabled": true, "runs": 200 } },
            })
            .to_string(),
            "Unknown key \"enabled\" in \"settings.optimizer\".",
        ),
        (
            "an unknown optimizer level",
            json!({
                "language": "Fe",
                "sources": source,
                "settings": { "optimizer": { "level": "3" } },
            })
            .to_string(),
            "unknown optimization level: 3",
        ),
        (
            "another EVM version",
            json!({ "language": "Fe", "sources": source, "settings": { "evmVersion": "cancun" } })
                .to_string(),
            "\"settings.evmVersion\" must be \"osaka\"",
        ),
        (
            "a wrong keccak256",
            json!({
                "language": "Fe",
                "sources": { "src/lib.fe": { "content": "pub contract C {\n}\n", "keccak256": "0x00" } },
            })
            .to_string(),
            "does not match its content",
        ),
        (
            "urls instead of content",
            json!({ "language": "Fe", "sources": { "src/lib.fe": { "urls": ["ipfs://x"] } } })
                .to_string(),
            "has \"urls\"",
        ),
        (
            "a source outside src/",
            json!({ "language": "Fe", "sources": { "lib/x.fe": { "content": "pub contract C {\n}\n" } } })
                .to_string(),
            "must be a \".fe\" file under \"src/\"",
        ),
        (
            "a source that leaves the ingot",
            json!({ "language": "Fe", "sources": { "src/../../x.fe": { "content": "pub contract C {\n}\n" } } })
                .to_string(),
            "invalid source path",
        ),
        (
            "two root ingots",
            json!({
                "language": "Fe",
                "sources": source,
                "settings": { "ingots": [
                    { "name": "a", "namespace": "" },
                    { "name": "b", "namespace": "" },
                ] },
            })
            .to_string(),
            "exactly one root entry",
        ),
        (
            "two keys for the same file",
            json!({
                "language": "Fe",
                "sources": {
                    "lib.fe": { "content": "pub contract A {\n}\n" },
                    "src/lib.fe": { "content": "pub contract B {\n}\n" },
                },
            })
            .to_string(),
            "name the same file",
        ),
        (
            "a dependency namespace that claims root sources",
            json!({
                "language": "Fe",
                "sources": source,
                "settings": { "ingots": [
                    { "name": "app", "namespace": "", "dependencies": { "dep": "src" } },
                    { "name": "dep", "namespace": "src" },
                ] },
            })
            .to_string(),
            "can't have the namespace \"src\"",
        ),
        (
            "a dependency namespace of the builtin core ingot",
            json!({
                "language": "Fe",
                "sources": source,
                "settings": { "ingots": [
                    { "name": "app", "namespace": "", "dependencies": { "mylib": "core" } },
                    { "name": "mylib", "namespace": "core" },
                ] },
            })
            .to_string(),
            "can't have the namespace \"core\"",
        ),
        (
            "two dependencies with the same namespace",
            json!({
                "language": "Fe",
                "sources": source,
                "settings": { "ingots": [
                    { "name": "app", "namespace": "", "dependencies": { "dep": "dep" } },
                    { "name": "dep", "namespace": "dep" },
                    { "name": "other", "namespace": "dep" },
                ] },
            })
            .to_string(),
            "Two entries of \"settings.ingots\" have the namespace \"dep\".",
        ),
        (
            "an ingot version that is not SemVer",
            json!({
                "language": "Fe",
                "sources": source,
                "settings": { "ingots": [
                    { "name": "app", "version": "1.0", "namespace": "" },
                ] },
            })
            .to_string(),
            "must be a SemVer version, found \"1.0\"",
        ),
        (
            "a dependency alias fe.toml rejects",
            json!({
                "language": "Fe",
                "sources": source,
                "settings": { "ingots": [
                    { "name": "app", "namespace": "", "dependencies": { "my-dep": "dep" } },
                    { "name": "dep", "namespace": "dep" },
                ] },
            })
            .to_string(),
            "The dependency alias \"my-dep\"",
        ),
        (
            "a Windows drive in a source key",
            json!({ "language": "Fe", "sources": { "C:lib.fe": { "content": "pub contract C {\n}\n" } } })
                .to_string(),
            "invalid source path",
        ),
        (
            "a source file without a name",
            json!({ "language": "Fe", "sources": { "src/.fe": { "content": "pub contract C {\n}\n" } } })
                .to_string(),
            "must be a \".fe\" file under \"src/\"",
        ),
        (
            "a misspelled ingot field",
            json!({
                "language": "Fe",
                "sources": source,
                "settings": { "ingots": [
                    { "name": "app", "namespace": "", "arithmatic": "unchecked" },
                ] },
            })
            .to_string(),
            "Unknown key \"arithmatic\" in an entry of \"settings.ingots\".",
        ),
        (
            "an unknown arithmetic mode",
            json!({ "language": "Fe", "sources": source, "settings": { "arithmetic": true } })
                .to_string(),
            "\"settings.arithmetic\" has an unknown value",
        ),
        (
            "no root sources",
            json!({
                "language": "Fe",
                "sources": { "dep/src/lib.fe": { "content": "pub fn f() {}\n" } },
                "settings": { "ingots": [
                    { "name": "app", "namespace": "", "dependencies": { "dep": "dep" } },
                    { "name": "dep", "namespace": "dep" },
                ] },
            })
            .to_string(),
            "The root ingot has no sources.",
        ),
        (
            "a compilation target in no source",
            json!({
                "language": "Fe",
                "sources": source,
                "settings": { "compilationTarget": { "src/other.fe": "C" } },
            })
            .to_string(),
            "is not in \"sources\"",
        ),
        (
            "a compilation target the source doesn't define",
            json!({
                "language": "Fe",
                "sources": source,
                "settings": { "compilationTarget": { "src/lib.fe": "D" } },
            })
            .to_string(),
            "does not define the contract \"D\"",
        ),
    ];
    for (case, input, expected) in cases {
        let (stdout, stderr, exit_code) = run_fe(&["build", "--standard-json"], Some(&input));
        assert_eq!(exit_code, 0, "{case}: {stderr}");
        let output: Value = serde_json::from_str(&stdout)
            .unwrap_or_else(|err| panic!("{case}: stdout is not JSON ({err}): {stdout}"));
        let messages = error_messages(&output);
        assert!(
            messages.iter().any(|message| message.contains(expected)),
            "{case}: expected an error containing {expected:?}, got {messages:#?}"
        );
        assert_eq!(output["contracts"], json!({}), "{case}");
    }
}

#[test]
fn conflicts_with_options_that_the_input_decides() {
    for extra in [
        &["-O", "s"][..],
        &["--emit", "abi"][..],
        &["--contract", "C"][..],
        &["--out-dir", "out"][..],
    ] {
        let mut args = vec!["build", "--standard-json"];
        args.extend_from_slice(extra);
        let (_, stderr, exit_code) = run_fe(&args, Some("{}"));
        assert_eq!(exit_code, 2, "{extra:?} must be rejected: {stderr}");
        assert!(
            stderr.contains("cannot be used with"),
            "{extra:?}: {stderr}"
        );
    }
}

#[test]
fn metadata_from_another_compiler_version_gives_a_warning() {
    let output = standard_json(&json!({
        "version": 1,
        "language": "Fe",
        "compiler": { "version": "0.0.1" },
        "sources": { "src/lib.fe": { "content": "pub contract C {\n}\n" } },
        "output": { "abi": [] },
    }));
    assert_no_errors(&output);
    let warnings: Vec<&Value> = errors(&output)
        .into_iter()
        .filter(|error| error["severity"] == "warning")
        .collect();
    assert_eq!(warnings.len(), 1, "warnings: {warnings:#?}");
    assert!(
        warnings[0]["message"]
            .as_str()
            .is_some_and(|message| message.contains("produced by fe 0.0.1")),
        "{}",
        warnings[0]
    );
    assert!(output["contracts"]["src/lib.fe"]["C"].is_object());
}

#[test]
fn a_root_ingot_without_contracts_gives_a_warning() {
    let output = standard_json(&json!({
        "language": "Fe",
        "sources": { "src/lib.fe": { "content": "pub fn f() -> u256 {\n    1\n}\n" } },
    }));
    assert_no_errors(&output);
    let warnings: Vec<String> = errors(&output)
        .iter()
        .filter(|error| error["severity"] == "warning")
        .map(|error| error["message"].as_str().unwrap_or_default().to_string())
        .collect();
    assert_eq!(
        warnings,
        ["The root ingot defines no contracts, so there is nothing to output."]
    );
    assert_eq!(output["contracts"], json!({}));
}

#[test]
fn settings_arithmetic_applies_to_the_default_ingot() {
    let source = "pub contract C {\n    init() {\n        let x: u8 = 255\n        let _ = x + 1\n    }\n}\n";
    let code = |settings: Value| {
        let output = standard_json(&json!({
            "language": "Fe",
            "sources": { "src/lib.fe": { "content": source } },
            "settings": settings,
        }));
        assert_no_errors(&output);
        output["contracts"]["src/lib.fe"]["C"]["evm"]["bytecode"]["object"].clone()
    };
    let unchecked = code(json!({ "arithmetic": "unchecked" }));
    assert_ne!(code(json!({})), unchecked);
    assert_eq!(
        code(json!({ "ingots": [
            { "name": "main", "version": "0.1.0", "namespace": "", "arithmetic": "unchecked" },
        ] })),
        unchecked
    );
}

#[test]
fn null_settings_count_as_omitted() {
    let sources =
        json!({ "src/lib.fe": { "content": "pub contract C {\n}\n", "keccak256": null } });
    let code = |settings: Value| {
        let output = standard_json(&json!({
            "language": "Fe",
            "sources": sources,
            "settings": settings,
        }));
        assert_no_errors(&output);
        output["contracts"]["src/lib.fe"]["C"].clone()
    };
    let defaults = code(json!({}));
    assert_eq!(code(Value::Null), defaults);
    assert_eq!(
        code(json!({
            "ingots": null,
            "optimizer": { "level": null },
            "compilationTarget": null,
            "outputSelection": null,
            "evmVersion": null,
            "arithmetic": null,
            "dependencyArithmetic": null,
        })),
        defaults
    );
}
