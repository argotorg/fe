//! The runtime code of every contract ends in a CBOR map, as solc's does:
//! `{ "ipfs": <IPFS hash of the contract's metadata file>, "fe": <version> }`,
//! followed by the map's length in two bytes. Verifiers such as Sourcify take
//! a matching hash as proof that every source is the one deployed.

use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

use sha2::{Digest, Sha256};
use tempfile::tempdir;

fn fe(args: &[&str], dir: &Path) -> String {
    let output = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args(args)
        .current_dir(dir)
        .env("NO_COLOR", "1")
        .output()
        .expect("run fe");
    assert!(
        output.status.success(),
        "fe {args:?} failed:\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8(output.stdout).expect("utf-8 stdout")
}

/// Build the ingot at `project` and return the output directory.
fn build(project: &Path, extra: &[&str]) -> PathBuf {
    let out = project.join("out");
    let _ = fs::remove_dir_all(&out);
    let mut args = vec![
        "build",
        "--emit",
        "bytecode,runtime-bytecode,metadata",
        "--out-dir",
        "out",
    ];
    args.extend_from_slice(extra);
    args.push(".");
    fe(&args, project);
    out
}

fn read_hex(path: &Path) -> Vec<u8> {
    let text =
        fs::read_to_string(path).unwrap_or_else(|err| panic!("read {}: {err}", path.display()));
    hex::decode(text.trim()).expect("hex artifact")
}

fn write_project(root: &Path, source: &str) {
    fs::create_dir_all(root.join("src")).unwrap();
    fs::write(
        root.join("fe.toml"),
        "[ingot]\nname = \"counter\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    fs::write(root.join("src/lib.fe"), source).unwrap();
}

const COUNTER: &str = r#"msg CounterMsg {
    #[selector = 0x11111111]
    Get -> u256,
}

pub contract Counter {
    mut count: u256,

    recv CounterMsg {
        Get -> u256 uses (count) { count }
    }
}
"#;

/// The trailer of `runtime`, split into the code before it, the metadata
/// hash and the version bytes. Panics unless it has the expected shape.
fn split_trailer(runtime: &[u8]) -> (&[u8], [u8; 34], [u8; 3]) {
    let len = u16::from_be_bytes(runtime[runtime.len() - 2..].try_into().unwrap()) as usize;
    let start = runtime.len() - 2 - len;
    let cbor = &runtime[start..runtime.len() - 2];
    let mut expected_prefix = vec![0xa2, 0x64];
    expected_prefix.extend_from_slice(b"ipfs");
    expected_prefix.extend_from_slice(&[0x58, 0x22, 0x12, 0x20]);
    assert_eq!(
        &cbor[..10],
        expected_prefix.as_slice(),
        "trailer {cbor:02x?}"
    );
    assert_eq!(
        &cbor[42..46],
        &[0x62, b'f', b'e', 0x43],
        "trailer {cbor:02x?}"
    );
    assert_eq!(cbor.len(), 49);
    (
        &runtime[..start],
        cbor[8..42].try_into().unwrap(),
        cbor[46..49].try_into().unwrap(),
    )
}

/// The CIDv0 multihash of a file shorter than one IPFS chunk (256 KiB): the
/// sha2-256 of a single UnixFS file node.
fn small_file_cid(data: &[u8]) -> [u8; 34] {
    fn varint(out: &mut Vec<u8>, mut value: usize) {
        while value >= 0x80 {
            out.push((value as u8) | 0x80);
            value >>= 7;
        }
        out.push(value as u8);
    }
    assert!(data.len() < 256 * 1024);
    let mut unixfs = vec![0x08, 0x02, 0x12];
    varint(&mut unixfs, data.len());
    unixfs.extend_from_slice(data);
    unixfs.push(0x18);
    varint(&mut unixfs, data.len());
    let mut node = vec![0x0a];
    varint(&mut node, unixfs.len());
    node.extend_from_slice(&unixfs);
    let mut hash = [0; 34];
    hash[..2].copy_from_slice(&[0x12, 0x20]);
    hash[2..].copy_from_slice(&Sha256::digest(&node));
    hash
}

#[test]
fn runtime_code_ends_in_the_hash_of_the_metadata_file() {
    let project = tempdir().unwrap();
    write_project(project.path(), COUNTER);
    let out = build(project.path(), &[]);

    let runtime = read_hex(&out.join("Counter.runtime.bin"));
    let (_, hash, version) = split_trailer(&runtime);
    let metadata = fs::read(out.join("Counter.metadata.json")).unwrap();
    assert_eq!(hash, small_file_cid(&metadata));

    let package: Vec<u8> = env!("CARGO_PKG_VERSION")
        .split(['.', '-', '+'])
        .take(3)
        .map(|part| part.parse().unwrap())
        .collect();
    assert_eq!(version.as_slice(), package.as_slice());

    // The deployment code deploys the runtime code with its trailer.
    let deploy = read_hex(&out.join("Counter.bin"));
    assert!(deploy.ends_with(&runtime));
}

#[test]
fn a_comment_changes_only_the_trailer() {
    let project = tempdir().unwrap();
    write_project(project.path(), COUNTER);
    let before = read_hex(&build(project.path(), &[]).join("Counter.runtime.bin"));
    write_project(project.path(), &format!("// A comment.\n{COUNTER}"));
    let after = read_hex(&build(project.path(), &[]).join("Counter.runtime.bin"));

    let (code_before, hash_before, _) = split_trailer(&before);
    let (code_after, hash_after, _) = split_trailer(&after);
    assert_eq!(code_before, code_after);
    assert_ne!(hash_before, hash_after);
}

#[test]
fn standard_json_output_carries_the_same_trailer() {
    let project = tempdir().unwrap();
    write_project(project.path(), COUNTER);
    let out = build(project.path(), &[]);
    let metadata = fs::read_to_string(out.join("Counter.metadata.json")).unwrap();

    let output = fe(
        &["build", "--standard-json", "out/Counter.metadata.json"],
        project.path(),
    );
    let output: serde_json::Value = serde_json::from_str(&output).unwrap();
    let contract = &output["contracts"]["src/lib.fe"]["Counter"];
    // The metadata string is the file, byte for byte, so its hash matches.
    assert_eq!(contract["metadata"].as_str(), Some(metadata.as_str()));
    assert_eq!(
        contract["evm"]["deployedBytecode"]["object"].as_str(),
        Some(hex::encode(read_hex(&out.join("Counter.runtime.bin"))).as_str())
    );
}

/// A contract's trailer doesn't depend on which contracts are built, so a
/// contract that deploys another embeds the same code in every build.
#[test]
fn an_embedded_contract_keeps_its_trailer_in_every_build() {
    let fixture =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/embedded_contract_bytecode");
    let project = tempdir().unwrap();
    fs::create_dir(project.path().join("src")).unwrap();
    fs::copy(fixture.join("fe.toml"), project.path().join("fe.toml")).unwrap();
    for entry in fs::read_dir(fixture.join("src")).unwrap() {
        let entry = entry.unwrap();
        fs::copy(
            entry.path(),
            project.path().join("src").join(entry.file_name()),
        )
        .unwrap();
    }

    let all = build(project.path(), &[]);
    let child_runtime = read_hex(&all.join("Child.runtime.bin"));
    split_trailer(&child_runtime);
    let factory = read_hex(&all.join("Factory.bin"));
    assert!(
        factory
            .windows(child_runtime.len())
            .any(|window| window == child_runtime),
        "Factory does not embed Child's runtime code with its trailer"
    );

    let alone = build(project.path(), &["--contract", "Factory"]);
    assert_eq!(read_hex(&alone.join("Factory.bin")), factory);

    // `--standard-json` lists where the code holds each trailer, as Solar
    // does, so a verifier can tell every metadata hash from the code.
    let output = fe(
        &["build", "--standard-json", "out/Factory.metadata.json"],
        project.path(),
    );
    let output: serde_json::Value = serde_json::from_str(&output).unwrap();
    let evm = &output["contracts"]["src/factory.fe"]["Factory"]["evm"];
    let child_trailer = &child_runtime[child_runtime.len() - METADATA_TRAILER_LEN..];
    for (field, owners) in [
        (
            "bytecode",
            vec!["src/child.fe:Child", "src/factory.fe:Factory"],
        ),
        (
            "deployedBytecode",
            vec!["src/child.fe:Child", "src/factory.fe:Factory"],
        ),
    ] {
        let code = hex::decode(evm[field]["object"].as_str().unwrap()).unwrap();
        let auxdata = evm[field]["cborAuxdata"].as_object().unwrap();
        assert_eq!(
            auxdata.keys().collect::<Vec<_>>(),
            owners,
            "{field}: {auxdata:?}"
        );
        for positions in auxdata.values() {
            for position in positions.as_array().unwrap() {
                let offset = position["offset"].as_u64().unwrap() as usize;
                let value = hex::decode(&position["value"].as_str().unwrap()[2..]).unwrap();
                assert_eq!(value.len(), METADATA_TRAILER_LEN);
                assert_eq!(&code[offset..offset + value.len()], value.as_slice());
            }
        }
        let child = &auxdata["src/child.fe:Child"][0]["value"];
        assert_eq!(child.as_str().unwrap()[2..], hex::encode(child_trailer));
    }
}

const METADATA_TRAILER_LEN: usize = 51;

/// Build `target` in `dir`, rebuild `contract` from its metadata, and assert
/// that the rebuild records the same metadata and so deploys the same code.
fn assert_rebuild_reproduces(dir: &Path, target: &str, contract: &str) {
    let out = dir.join("out");
    let _ = fs::remove_dir_all(&out);
    fe(
        &[
            "build",
            "--emit",
            "runtime-bytecode,metadata",
            "--out-dir",
            "out",
            target,
        ],
        dir,
    );
    let rebuilt = tempdir().unwrap();
    let metadata = out.join(format!("{contract}.metadata.json"));
    fe(
        &[
            "build",
            "--from-metadata",
            metadata.to_str().unwrap(),
            "--emit",
            "runtime-bytecode,metadata",
            "--out-dir",
            rebuilt.path().to_str().unwrap(),
        ],
        dir,
    );
    for artifact in [
        format!("{contract}.metadata.json"),
        format!("{contract}.runtime.bin"),
    ] {
        assert_eq!(
            fs::read_to_string(rebuilt.path().join(&artifact)).unwrap(),
            fs::read_to_string(out.join(&artifact)).unwrap(),
            "the rebuilt {artifact} differs"
        );
    }
}

fn write_ingot(dir: &Path, fe_toml: &str, source: &str) {
    fs::create_dir_all(dir.join("src")).unwrap();
    fs::write(dir.join("fe.toml"), fe_toml).unwrap();
    fs::write(dir.join("src/lib.fe"), source).unwrap();
}

/// Two dependencies of the same name and version get namespaces by what they
/// hold, not by where they are, so the rebuild assigns the same ones.
#[test]
fn dependencies_of_the_same_name_and_version_rebuild() {
    let root = tempdir().unwrap();
    let foo = "[ingot]\nname = \"foo\"\nversion = \"1.0.0\"\n";
    // Sorted by path, `b` comes first, unlike in the rebuilt project.
    write_ingot(&root.path().join("z"), foo, "pub fn one() -> u256 { 1 }\n");
    write_ingot(&root.path().join("b"), foo, "pub fn two() -> u256 { 2 }\n");
    write_ingot(
        &root.path().join("app"),
        "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nfa = { path = \"../z\" }\nfb = { path = \"../b\" }\n",
        &format!("use fa::one\nuse fb::two\n\n{COUNTER}"),
    );
    assert_rebuild_reproduces(&root.path().join("app"), ".", "Counter");
}

/// A workspace member without a version of its own takes the workspace's.
#[test]
fn a_workspace_member_without_a_version_rebuilds() {
    let root = tempdir().unwrap();
    fs::write(
        root.path().join("fe.toml"),
        "[workspace]\nname = \"ws\"\nversion = \"1.2.3\"\nmembers = [ { path = \"app\", name = \"app\" } ]\n",
    )
    .unwrap();
    write_ingot(
        &root.path().join("app"),
        "[ingot]\nname = \"app\"\n",
        COUNTER,
    );
    assert_rebuild_reproduces(&root.path().join("app"), ".", "Counter");
}

#[test]
fn a_file_name_with_a_space_rebuilds() {
    let root = tempdir().unwrap();
    let project = root.path().join("my project");
    fs::create_dir_all(project.join("src")).unwrap();
    fs::write(
        project.join("fe.toml"),
        "[ingot]\nname = \"counter\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    fs::write(project.join("src/lib.fe"), "").unwrap();
    fs::write(project.join("src/my counter.fe"), COUNTER).unwrap();
    assert_rebuild_reproduces(&project, ".", "Counter");

    // The same file built on its own.
    assert_rebuild_reproduces(&project, "src/my counter.fe", "Counter");
}

/// A contract written as its code sections ends in the hash of its metadata
/// too, and rebuilds from it.
#[test]
fn a_manual_contract_ends_in_the_hash_of_its_metadata() {
    let project = tempdir().unwrap();
    write_project(
        project.path(),
        r#"use core::ptr
use std::evm::{Evm, RawOps}

#[contract_init(M)]
fn init() uses (evm: mut Evm) {
    let len = evm.code_region_len(runtime)
    let offset = evm.code_region_offset(runtime)
    var dest = ptr::MemBuffer::new(len.downcast_unchecked())
    evm.codecopy(dest: mut dest, dest_offset: 0, src_offset: offset, len)
    evm.return_data(data: dest.span())
}

#[contract_runtime(M)]
fn runtime() uses (evm: mut Evm) {
    evm.return_data(data: ptr::MemSpan::empty())
}
"#,
    );
    let out = build(project.path(), &[]);
    let runtime = read_hex(&out.join("M.runtime.bin"));
    let (_, hash, _) = split_trailer(&runtime);
    let metadata = fs::read(out.join("M.metadata.json")).unwrap();
    assert_eq!(hash, small_file_cid(&metadata));
    assert!(read_hex(&out.join("M.bin")).ends_with(&runtime));

    assert_rebuild_reproduces(project.path(), ".", "M");
}

/// The rebuild of a file on its own rejects a recorded target the file
/// doesn't have, rather than building another contract.
#[test]
fn a_file_rebuild_rejects_a_target_it_does_not_have() {
    let dir = tempdir().unwrap();
    fs::write(dir.path().join("counter.fe"), COUNTER).unwrap();
    fe(
        &[
            "build",
            "--emit",
            "metadata",
            "--out-dir",
            "out",
            "counter.fe",
        ],
        dir.path(),
    );
    let metadata = fs::read_to_string(dir.path().join("out/Counter.metadata.json")).unwrap();
    for (from, to) in [
        (r#""counter.fe":"Counter""#, r#""other.fe":"Counter""#),
        (
            r#""counter.fe":"Counter""#,
            r#""counter.fe":"inner::Counter""#,
        ),
    ] {
        assert!(metadata.contains(from));
        fs::write(dir.path().join("edited.json"), metadata.replace(from, to)).unwrap();
        let output = Command::new(env!("CARGO_BIN_EXE_fe"))
            .args([
                "build",
                "--from-metadata",
                "edited.json",
                "--out-dir",
                "rebuilt",
            ])
            .current_dir(dir.path())
            .output()
            .unwrap();
        assert!(!output.status.success(), "the rebuild with {to} succeeded");
        assert!(
            String::from_utf8_lossy(&output.stderr).contains("settings.compilationTarget"),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
    }
}

/// A file built on its own doesn't record its directory: the same file in two
/// directories ends in the same metadata hash, and the metadata is compact.
#[test]
fn a_file_ends_in_the_same_hash_in_any_directory() {
    let root = tempdir().unwrap();
    let mut builds = Vec::new();
    for dir in ["one", "two"] {
        let dir = root.path().join(dir);
        fs::create_dir_all(&dir).unwrap();
        fs::write(dir.join("counter.fe"), COUNTER).unwrap();
        fe(
            &[
                "build",
                "--emit",
                "runtime-bytecode,metadata",
                "--out-dir",
                "out",
                "counter.fe",
            ],
            &dir,
        );
        builds.push((
            fs::read(dir.join("out/Counter.runtime.bin")).unwrap(),
            fs::read_to_string(dir.join("out/Counter.metadata.json")).unwrap(),
        ));
    }
    assert_eq!(builds[0], builds[1]);
    let metadata = &builds[0].1;
    assert!(!metadata.contains('\n'), "{metadata}");
    let value: serde_json::Value = serde_json::from_str(metadata).unwrap();
    assert_eq!(value["settings"]["ingots"][0]["name"], "standalone");
}
