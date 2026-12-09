use codegen::trace::evm_push_immediate_len;
use common::compilation::{EVM_PROPOSALS, evm_instruction_mnemonic};
use dir_test::{Fixture, dir_test};
use serde_json::Value;
use std::{
    fmt::Write,
    fs,
    path::{Path, PathBuf},
};
use tempfile::tempdir;
use test_utils::normalize::normalize_newlines;

mod cli_support;
use cli_support::run_fe_main;

mod op {
    pub const CALLER: u8 = 0x33;
    pub const PUSH0: u8 = 0x5f;
    pub const PUSH1: u8 = 0x60;
    pub const SWAP3: u8 = 0x92;
    pub const DELEGATION: u8 = 0xa7;
    pub const APPROVE: u8 = 0xaa;
    pub const TXPARAM: u8 = 0xb0;
    pub const FRAMEDATALOAD: u8 = 0xb1;
    pub const FRAMEDATACOPY: u8 = 0xb2;
    pub const FRAMEPARAM: u8 = 0xb3;
    pub const HASCLAIM: u8 = 0xb4;
    pub const TXTRACE: u8 = 0xb6;
    pub const EVENTDATACOPY: u8 = 0xb7;
}

fn frame_tx_fixture(relative: &str) -> PathBuf {
    let fixtures = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures");
    match relative {
        "frame_account.fe" | "tx_trace_check.fe" => Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../codegen/tests/fixtures/sonatina_ir_bogota")
            .join(relative),
        _ => fixtures.join("cli_output/frame_tx").join(relative),
    }
}

fn build(fixture: &Path, out: &Path, target: &str, extra: &[&str]) -> (String, i32) {
    let mut args = vec![
        "build",
        "--evm-version",
        target,
        "--emit",
        "runtime-bytecode,metadata",
        "--out-dir",
        out.to_str().unwrap(),
    ];
    args.extend_from_slice(extra);
    args.push(fixture.to_str().unwrap());
    run_fe_main(&args)
}

fn runtime(out: &Path, contract: &str) -> Vec<u8> {
    let hex = fs::read_to_string(out.join(format!("{contract}.runtime.bin"))).unwrap();
    hex::decode(hex.trim()).expect("hex runtime bytecode")
}

fn opcodes(code: &[u8]) -> impl Iterator<Item = (usize, u8)> {
    let mut offset = 0;
    std::iter::from_fn(move || {
        let start = offset;
        let opcode = *code.get(start)?;
        offset += 1 + evm_push_immediate_len(opcode);
        Some((start, opcode))
    })
}

fn assert_counts(code: &[u8], expected: &[(u8, usize)]) {
    for &(opcode, count) in expected {
        assert_eq!(
            opcodes(code).filter(|&(_, byte)| byte == opcode).count(),
            count,
            "opcode {opcode:#04x} in {}",
            hex::encode(code),
        );
    }
}

fn assert_instruction_bytes(code: &[u8], expected: &[u8]) {
    assert!(
        opcodes(code).any(|(offset, _)| code[offset..].starts_with(expected)),
        "expected {} at an instruction boundary in {}",
        hex::encode(expected),
        hex::encode(code),
    );
}

#[test]
fn bogota_emits_frame_transaction_opcodes() {
    let out = tempdir().unwrap();
    let (output, code) = build(
        &frame_tx_fixture("frame_account.fe"),
        out.path(),
        "bogota",
        &[],
    );
    assert_eq!(code, 0, "{output}");
    let runtime = runtime(out.path(), "FrameAccount");
    assert_counts(
        &runtime,
        &[(op::TXPARAM, 1), (op::HASCLAIM, 1), (op::APPROVE, 1)],
    );
    let metadata: Value =
        serde_json::from_slice(&fs::read(out.path().join("FrameAccount.metadata.json")).unwrap())
            .unwrap();
    assert_eq!(metadata["settings"]["evmVersion"], "bogota");
}

#[test]
fn frame_instructions_need_bogota() {
    let out = tempdir().unwrap();
    for (fixture, contract) in [
        ("frame_account.fe", "FrameAccount"),
        ("pq_wallet.fe", "PqWallet"),
        ("devnet/lean_migrator.fe", "LeanMigrator"),
    ] {
        for target in ["osaka", "amsterdam"] {
            let (output, code) = build(&frame_tx_fixture(fixture), out.path(), target, &[]);
            assert_eq!(code, 1, "{output}");
            assert!(output.contains("--evm-version bogota"), "{output}");
            if contract == "LeanMigrator" {
                assert!(output.contains("`set_self_delegate`"), "{output}");
            }
            assert!(!out.path().join(format!("{contract}.runtime.bin")).exists());
        }
    }
    let (output, code) = run_fe_main(&[
        "build",
        "--evm-version",
        "frontier",
        frame_tx_fixture("frame_account.fe").to_str().unwrap(),
    ]);
    assert_eq!(code, 2, "{output}");
    assert!(
        output.contains("invalid value 'frontier'") && output.contains("bogota"),
        "{output}"
    );
}

#[dir_test(
    dir: "$CARGO_MANIFEST_DIR/tests/fixtures/cli_output/frame_tx/eip_gates",
    glob: "*.fe",
)]
fn test_cli_eip_intrinsics(fixture: Fixture<&str>) {
    let path = Path::new(fixture.path());
    let instruction = path.file_stem().unwrap().to_str().unwrap();
    let (opcode, eip, function, enabled, disabled) = match instruction {
        "txparam" => (op::TXPARAM, 8141, "tx_param", "bogota", "bogota-8141"),
        "framedataload" => (
            op::FRAMEDATALOAD,
            8141,
            "frame_data_load",
            "bogota",
            "bogota-8141",
        ),
        "framedatacopy" => (
            op::FRAMEDATACOPY,
            8141,
            "frame_data_copy",
            "bogota",
            "bogota-8141",
        ),
        "frameparam" => (op::FRAMEPARAM, 8141, "frame_param", "bogota", "bogota-8141"),
        "hasclaim" => (op::HASCLAIM, 8141, "has_claim", "bogota", "bogota-8141"),
        "approve" => (op::APPROVE, 8141, "approve", "bogota", "bogota-8141"),
        "setselfdelegate" => (
            op::DELEGATION,
            7851,
            "set_self_delegate",
            "bogota",
            "bogota-7851+8298",
        ),
        "setcodefrom" => (
            op::DELEGATION,
            8298,
            "set_code_from",
            "bogota-7851+8298",
            "bogota",
        ),
        "txtrace" => (op::TXTRACE, 7906, "tx_trace", "bogota+7906", "bogota"),
        "eventdatacopy" => (
            op::EVENTDATACOPY,
            7906,
            "event_data_copy",
            "bogota+7906",
            "bogota",
        ),
        _ => panic!("missing expected opcode for {instruction}"),
    };
    let out = tempdir().unwrap();
    let check = |target| run_fe_main(&["check", "--evm-version", target, fixture.path()]);
    let (rejected_build, code) = build(path, out.path(), disabled, &[]);
    assert_eq!(code, 1, "{rejected_build}");
    assert!(!out.path().join("Probe.runtime.bin").exists());
    let (rejected_check, code) = check(disabled);
    assert_eq!(code, 1, "{rejected_check}");
    for output in [rejected_build, rejected_check] {
        let expected = format!(
            "{} requires EIP-{eip}; use --evm-version {enabled} (used by `{function}`)",
            instruction.to_ascii_uppercase(),
        );
        assert!(output.contains("error[16-0019]"), "{output}");
        assert!(output.contains(&expected), "{output}");
        assert!(
            output
                .lines()
                .any(|line| line.contains(&format!("{instruction}.fe:")))
                && output
                    .lines()
                    .any(|line| line.contains(&format!(".{function}("))),
            "{output}",
        );
    }
    let (output, code) = build(path, out.path(), enabled, &[]);
    assert_eq!(code, 0, "{output}");
    let runtime = runtime(out.path(), "Probe");
    assert_counts(
        &runtime,
        &[
            (opcode, 1),
            (op::DELEGATION, usize::from(opcode == op::DELEGATION)),
        ],
    );
    let (output, code) = check(enabled);
    assert_eq!(code, 0, "{output}");
}

#[test]
fn test_cli_eip_test_uses_proposal_selection() {
    let path = frame_tx_fixture("eip_gates/txtrace.fe");
    let run = |target| {
        run_fe_main(&[
            "test",
            "--jobs",
            "1",
            "--evm-version",
            target,
            path.to_str().unwrap(),
        ])
    };
    let (output, code) = run("bogota");
    assert_eq!(code, 1, "{output}");
    assert!(
        output.contains("TXTRACE requires EIP-7906; use --evm-version bogota+7906"),
        "{output}"
    );
    let (output, code) = run("bogota+7906");
    assert_eq!(code, 0, "{output}");
    assert!(output.contains("1 passed; 0 failed"), "{output}");
}

#[test]
fn test_cli_eip_validation_and_help() {
    for subcommand in ["build", "check", "test"] {
        for (target, message) in [
            (
                "bogota+8298",
                "EIP-8298 and EIP-7851 both define opcode 0xa7; write bogota-7851+8298",
            ),
            (
                "bogota-7906",
                "EIP-7906 is already off; write bogota to leave it off",
            ),
            (
                "amsterdam+7906",
                "proposal suffixes require `bogota`; write `amsterdam` without a suffix",
            ),
            (
                "bogota+9999",
                "use one of 8141, 7851, 8151, 8483, 7906, 8298, 8250",
            ),
            ("bogota+", "expected a proposal number after `+`"),
        ] {
            let (output, code) = run_fe_main(&[subcommand, "--evm-version", target]);
            assert_eq!(code, 2, "{subcommand} {target}: {output}");
            assert!(output.contains(message), "{subcommand} {target}: {output}");
        }
        let (output, code) = run_fe_main(&[subcommand, "--help"]);
        assert_eq!(code, 0, "{output}");
        for expected in [
            "--evm-version <FORK>",
            "EVM fork with optional +EIP and -EIP suffixes, such as bogota+7906",
        ] {
            assert!(output.contains(expected), "missing {expected} in {output}");
        }
        assert!(
            !output.contains("--no-eip") && !output.contains("--eip "),
            "{output}"
        );
    }
}

#[test]
fn test_cli_evm_version_requires_evm_backend() {
    for subcommand in ["build", "check", "test"] {
        let (output, code) =
            run_fe_main(&[subcommand, "--backend", "native", "--evm-version", "osaka"]);
        assert_eq!(code, 1, "{output}");
        assert!(
            output.contains("`--evm-version` applies to EVM code"),
            "{output}"
        );
    }
}

#[test]
fn test_cli_eip_documentation_matches_proposals() {
    let mut table = String::from(
        "| Proposal | Enabled by Bogota | Instructions and scope |\n| --- | --- | --- |\n",
    );
    for proposal in EVM_PROPOSALS {
        let mut scope: Vec<_> = proposal
            .instructions
            .iter()
            .map(|&(name, _)| format!("`{}`", evm_instruction_mnemonic(name)))
            .collect();
        scope.extend(proposal.additional_scope.map(str::to_owned));
        let default = if proposal.bogota_default { "Yes" } else { "No" };
        writeln!(
            table,
            "| EIP-{} | {default} | {} |",
            proposal.number,
            scope.join(", ")
        )
        .unwrap();
    }
    let cli = include_str!("../../../CLI.md");
    let crlf = normalize_newlines(cli).replace('\n', "\r\n");
    for contents in [cli, &crlf] {
        assert!(
            normalize_newlines(contents).contains(&table),
            "expected the following proposal table in CLI.md:\n{table}",
        );
    }
}

#[test]
fn test_cli_eip_metadata_round_trips_the_selected_proposals() {
    for (fixture, target, contract) in [
        (
            "eip_gates/setcodefrom.fe",
            "bogota-7851-8151-8483+7906+8298+8250",
            "Probe",
        ),
        ("frame_account.fe", "bogota", "FrameAccount"),
    ] {
        let original = tempdir().unwrap();
        let rebuilt = tempdir().unwrap();
        let (output, code) = build(&frame_tx_fixture(fixture), original.path(), target, &[]);
        assert_eq!(code, 0, "{output}");
        let path = original.path().join(format!("{contract}.metadata.json"));
        let mut metadata: Value = serde_json::from_slice(&fs::read(&path).unwrap()).unwrap();
        assert_eq!(metadata["settings"]["evmVersion"], target);
        let rebuild = || {
            run_fe_main(&[
                "build",
                "--from-metadata",
                path.to_str().unwrap(),
                "--emit",
                "runtime-bytecode",
                "--out-dir",
                rebuilt.path().to_str().unwrap(),
            ])
        };
        let (output, code) = rebuild();
        assert_eq!(code, 0, "{output}");
        assert_eq!(
            runtime(original.path(), contract),
            runtime(rebuilt.path(), contract)
        );
        metadata["settings"]["evmVersion"] = Value::from("frontier");
        fs::write(&path, serde_json::to_vec(&metadata).unwrap()).unwrap();
        let (output, code) = rebuild();
        assert_eq!(code, 1, "{output}");
        assert!(output.contains("unknown EVM fork `frontier`"), "{output}");
    }
}

#[test]
fn bogota_trace_opcodes_and_operands() {
    let out = tempdir().unwrap();
    let (output, code) = build(
        &frame_tx_fixture("tx_trace_check.fe"),
        out.path(),
        "bogota+7906",
        &[],
    );
    assert_eq!(code, 0, "{output}");
    let runtime = runtime(out.path(), "TraceCheck");
    assert_counts(&runtime, &[(op::TXTRACE, 1), (op::EVENTDATACOPY, 1)]);
    // TXTRACE pops the parameter before the index.
    assert_instruction_bytes(&runtime, &[op::PUSH0, op::PUSH1, 0x11, op::TXTRACE]);
    // SWAP3 puts the event index on top, above the destination, offset and length.
    assert_instruction_bytes(&runtime, &[op::PUSH1, 32, op::SWAP3, op::EVENTDATACOPY]);
}

#[test]
fn frame_account_e2e_emits_the_frame_opcodes() {
    let out = tempdir().unwrap();
    let (output, code) = build(
        &frame_tx_fixture("frame_account_e2e.fe"),
        out.path(),
        "bogota",
        &[],
    );
    assert_eq!(code, 0, "{output}");
    assert_counts(
        &runtime(out.path(), "FrameE2eAccount"),
        &[
            (op::TXPARAM, 4),
            (op::FRAMEDATALOAD, 1),
            (op::FRAMEPARAM, 1),
            (op::HASCLAIM, 1),
            (op::APPROVE, 1),
        ],
    );
}

#[test]
fn bogota_wallet_contains_the_validation_path() {
    let out = tempdir().unwrap();
    let (output, code) = build(
        &frame_tx_fixture("pq_wallet.fe"),
        out.path(),
        "bogota",
        &["-O2"],
    );
    assert_eq!(code, 0, "{output}");
    let code = runtime(out.path(), "PqWallet");
    for opcode in [
        op::CALLER,
        op::TXPARAM,
        op::FRAMEPARAM,
        op::HASCLAIM,
        op::APPROVE,
    ] {
        assert!(
            opcodes(&code).any(|(_, found)| found == opcode),
            "missing {opcode:#04x}"
        );
    }
}

#[test]
fn wallet_ordinary_calls_run_on_osaka() {
    let fixture = frame_tx_fixture("pq_wallet.fe");
    let (output, code) = run_fe_main(&[
        "test",
        "--jobs",
        "1",
        "--evm-version",
        "bogota",
        fixture.to_str().unwrap(),
    ]);
    assert_eq!(code, 0, "{output}");
    assert!(output.contains("1 passed; 0 failed"), "{output}");
}

#[test]
fn bogota_devnet_contracts_emit_the_selected_instruction() {
    for (fixture, contract, opcode) in [
        ("devnet/lean_account.fe", "LeanAccount", op::APPROVE),
        ("devnet/lean_migrator.fe", "LeanMigrator", op::DELEGATION),
        ("devnet/paymaster.fe", "Paymaster", op::APPROVE),
    ] {
        let out = tempdir().unwrap();
        let (output, code) = build(&frame_tx_fixture(fixture), out.path(), "bogota", &["-O2"]);
        assert_eq!(code, 0, "{output}");
        assert_counts(&runtime(out.path(), contract), &[(opcode, 1)]);
    }
}
