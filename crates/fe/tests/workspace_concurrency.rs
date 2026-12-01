//! Exercise the real CLI/driver with workspace metadata and a shared Git checkout.
//! Set FE_WORKSPACE_BASELINE_BIN to additionally compare a separate compiler binary.
use std::{
    fs,
    path::{Path, PathBuf},
    process::{Command, Stdio},
    thread,
    time::{Duration, Instant},
};

use test_utils::git::{commit_all, git};

fn write(root: &Path, path: &str, contents: &str) {
    let path = root.join(path);
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(path, contents).unwrap();
}

#[derive(Debug, PartialEq, Eq)]
struct Output {
    code: i32,
    stdout: String,
    stderr: String,
}

fn run(binary: &Path, workspace: &Path, cache: &Path, workers: usize, command: &str) -> Output {
    let mut process = Command::new(binary);
    if binary == Path::new(env!("CARGO_BIN_EXE_fe")) {
        // Exercise the global option on both sides of the subcommand, overriding
        // a different environment setting. Older baseline binaries lack the flag.
        let count = workers.to_string();
        if workers % 2 == 1 {
            process.args(["--resolver-workers", &count, command, "."]);
        } else {
            process.args([command, ".", "--resolver-workers", &count]);
        }
        process.env("FE_RESOLVER_MAX_CONCURRENCY", "7");
    } else {
        process
            .args([command, "."])
            .env("FE_RESOLVER_MAX_CONCURRENCY", workers.to_string());
    }
    let mut child = process
        .current_dir(workspace)
        .env("FE_REMOTE_CACHE_DIR", cache)
        .env("NO_COLOR", "1")
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    // This small fixture has bounded output. Bound a scheduler deadlock as well.
    let deadline = Instant::now() + Duration::from_secs(30);
    while child.try_wait().unwrap().is_none() {
        if Instant::now() >= deadline {
            child.kill().unwrap();
            let output = child.wait_with_output().unwrap();
            panic!("{command}, workers={workers} timed out: {output:?}");
        }
        thread::sleep(Duration::from_millis(10));
    }
    let output = child.wait_with_output().unwrap();
    let normalize = |bytes| {
        String::from_utf8(bytes)
            .unwrap()
            .replace(cache.to_str().unwrap(), "<cache>")
    };
    Output {
        code: output.status.code().unwrap_or(-1),
        stdout: normalize(output.stdout),
        stderr: normalize(output.stderr),
    }
}

#[test]
fn workspace_graph_and_diagnostics_match_across_workers_and_cache_states() {
    let temp = tempfile::tempdir().unwrap();
    let remote = temp.path().join("remote");
    let workspace = temp.path().join("consumer");
    write(
        &remote,
        "fe.toml",
        "[workspace]\nname = \"remote\"\nversion = \"0.1.0\"\nmembers = [\"ingots/*\"]\n",
    );
    write(
        &remote,
        "ingots/common/fe.toml",
        "[ingot]\nname = \"common\"\nversion = \"0.1.0\"\n",
    );
    write(
        &remote,
        "ingots/common/src/lib.fe",
        "pub fn value() -> u256 { 1 }\n",
    );
    for id in 0..6 {
        write(
            &remote,
            &format!("ingots/r{id}/fe.toml"),
            &format!(
                "[ingot]\nname = \"r{id}\"\nversion = \"0.1.0\"\n[dependencies]\ncommon = true\n"
            ),
        );
        write(
            &remote,
            &format!("ingots/r{id}/src/lib.fe"),
            "pub fn value() -> u256 { common::value() }\n",
        );
    }
    git(&remote, &["init", "--quiet"]);
    let rev = commit_all(&remote, "workspace fixture");
    let source = url::Url::from_directory_path(&remote).unwrap();
    write(
        &workspace,
        "fe.toml",
        "[workspace]\nname = \"consumer\"\nversion = \"0.1.0\"\nmembers = [\"app\", \"client\", \"shared\"]\n",
    );
    write(
        &workspace,
        "shared/fe.toml",
        "[ingot]\nname = \"shared\"\nversion = \"0.1.0\"\n",
    );
    write(
        &workspace,
        "shared/src/lib.fe",
        "pub fn value() -> u256 { 2 }\n",
    );
    for member in ["app", "client"] {
        let mut config = format!(
            "[ingot]\nname = \"{member}\"\nversion = \"0.1.0\"\n[dependencies]\nshared = true\n"
        );
        let mut sum = String::from("shared::value()");
        for id in 0..6 {
            // Mix full workspace discovery with direct sparse member paths.
            let selection = if id % 2 == 0 {
                format!("name = \"r{id}\"")
            } else {
                format!("path = \"ingots/r{id}\"")
            };
            config.push_str(&format!(
                "r{id} = {{ source = \"{source}\", rev = \"{rev}\", {selection} }}\n"
            ));
            sum.push_str(&format!(" + r{id}::value()"));
        }
        write(&workspace, &format!("{member}/fe.toml"), &config);
        write(
            &workspace,
            &format!("{member}/src/lib.fe"),
            &format!("pub fn value() -> u256 {{ {sum} }}\n"),
        );
    }

    let mut configurations = Vec::new();
    if let Some(binary) = std::env::var_os("FE_WORKSPACE_BASELINE_BIN") {
        configurations.push(("baseline".to_owned(), PathBuf::from(binary), 1));
    }
    for workers in 1..=6 {
        configurations.push((
            workers.to_string(),
            PathBuf::from(env!("CARGO_BIN_EXE_fe")),
            workers,
        ));
    }
    for command in ["tree", "check"] {
        let mut reference = None;
        for (label, binary, workers) in &configurations {
            // Each command gets its own empty cache; its second invocation is warm.
            let cache = temp.path().join(format!("cache-{command}-{label}"));
            for phase in ["cold", "warm"] {
                let output = run(binary, &workspace, &cache, *workers, command);
                assert_eq!(output.code, 0, "{command}/{label}/{phase}: {output:?}");
                if command == "tree" {
                    for id in 0..6 {
                        assert!(output.stdout.contains(&format!("r{id}")), "{output:?}");
                    }
                    assert!(output.stdout.contains("common"), "{output:?}");
                    assert!(output.stdout.contains("shared"), "{output:?}");
                }
                if let Some(reference) = &reference {
                    assert_eq!(&output, reference, "{command}/{label}/{phase}");
                } else {
                    reference = Some(output);
                }
            }
        }
    }

    // A shared dependency error must survive workspace initialization and remain
    // identical across worker counts, including which members report the error.
    write(
        &workspace,
        "shared/src/lib.fe",
        "pub fn value() -> u256 { true }\n",
    );
    let mut reference = None;
    for (label, binary, workers) in &configurations {
        let cache = temp.path().join(format!("cache-check-{label}"));
        let output = run(binary, &workspace, &cache, *workers, "check");
        assert_eq!(output.code, 1, "{output:?}");
        assert!(output.stderr.contains("error"), "{output:?}");
        if let Some(reference) = &reference {
            assert_eq!(&output, reference, "diagnostics/{label}");
        } else {
            reference = Some(output);
        }
    }
}
