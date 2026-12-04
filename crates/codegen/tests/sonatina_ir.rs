//! Snapshot tests for Sonatina IR output.
//!
//! These tests compile Fe fixtures to Sonatina IR and snapshot the human-readable
//! IR text. This helps catch IR lowering bugs and makes it easy to review what
//! IR is generated for each fixture.
//!
//! Snapshots are stored in `fixtures/sonatina_ir/`.

use common::InputDb;
use dir_test::{Fixture, dir_test};
use driver::DriverDataBase;
use fe_codegen::{OptLevel, emit_module_sonatina_ir, emit_module_sonatina_ir_optimized};
use std::{collections::HashSet, path::Path};
use test_utils::{
    _macro_support::_insta::{self, Settings},
    fixture_shards,
};
use tracing::info;
use url::Url;

fn with_top_mod_for_source<T>(
    fixture: &Fixture<&str>,
    f: impl for<'db> FnOnce(&'db DriverDataBase, hir::hir_def::TopLevelMod<'db>) -> T,
) -> T {
    let mut db = DriverDataBase::default();
    let file_url = Url::from_file_path(fixture.path()).expect("fixture path should be absolute");
    db.workspace().touch(
        &mut db,
        file_url.clone(),
        Some(fixture.content().to_string()),
    );
    let file = db
        .workspace()
        .get(&db, &file_url)
        .expect("file should be loaded");
    let top_mod = db.top_mod(file);
    f(&db, top_mod)
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "black_box_keeps_measured_work_between_gas_reads.fe")]
fn black_box_keeps_measured_work_between_gas_reads(fixture: Fixture<&str>) {
    for level in [OptLevel::O1, OptLevel::O2, OptLevel::Os] {
        let ir = with_top_mod_for_source(&fixture, |db, top_mod| {
            emit_module_sonatina_ir_optimized(db, top_mod, level, None)
                .expect("optimized Sonatina IR should emit")
        });

        // Each recv arm reads the gas twice in one block; collect the instruction
        // names between the two reads.
        let measured: Vec<Vec<&str>> = ir
            .split("\n\n")
            .filter_map(|block| {
                let insts: Vec<&str> = block
                    .lines()
                    .filter_map(|line| line.split(" = ").nth(1)?.split_whitespace().next())
                    .map(|inst| inst.trim_end_matches(';'))
                    .collect();
                let first = insts.iter().position(|&inst| inst == "evm_gas")?;
                let len = insts[first + 1..]
                    .iter()
                    .position(|&inst| inst == "evm_gas")?;
                Some(insts[first + 1..first + 1 + len].to_vec())
            })
            .collect();
        let [kept, discarded] = [true, false].map(|boxed| {
            measured
                .iter()
                .find(|insts| insts.contains(&"black_box") == boxed)
                .unwrap_or_else(|| panic!("missing measured arm (black_box: {boxed}):\n{ir}"))
        });

        assert!(
            kept.iter()
                .position(|&inst| inst == "xor")
                .is_some_and(|work| {
                    kept[..work].contains(&"black_box") && kept[work..].contains(&"black_box")
                }),
            "the boxed input, the work and the boxed result must stay between the gas reads: \
         {kept:?}\n{ir}"
        );
        assert!(
            !discarded.contains(&"xor"),
            "discarded pure work is expected to be removed: {discarded:?}\n{ir}"
        );
    }
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "black_box_rejects_*.fe")]
fn black_box_rejects_non_scalar_arguments(fixture: Fixture<&str>) {
    let message = with_top_mod_for_source(&fixture, |db, top_mod| {
        let diagnostics = db.run_on_top_mod(top_mod);
        // Known aggregate and pointer arguments are rejected at their source
        // call. Keep the lowering guard for types only known after instantiation.
        if !diagnostics.is_empty() {
            return diagnostics.format_diags(db);
        }
        emit_module_sonatina_ir(db, top_mod)
            .expect_err("black_box only accepts scalars")
            .to_string()
    });
    assert!(
        message.contains("`core::hint::black_box` requires a scalar argument"),
        "unexpected error message:\n{message}"
    );
}

fn sonatina_function_names(ir: &str) -> Vec<String> {
    ir.lines()
        .filter_map(|line| {
            let rest = line.trim_start().strip_prefix("func ")?;
            let (_, rest) = rest.split_once('%')?;
            let end = rest.find('(')?;
            Some(rest[..end].to_string())
        })
        .collect()
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "observability_preserves_creation_and_runtime_bytecode.fe")]
fn observability_preserves_creation_and_runtime_bytecode(fixture: Fixture<&str>) {
    with_top_mod_for_source(&fixture, |db, top_mod| {
        for level in [OptLevel::O0, OptLevel::O2] {
            let plain = fe_codegen::emit_module_sonatina_bytecode(
                db,
                top_mod,
                level,
                None,
                &Default::default(),
            )
            .expect("ordinary bytecode compilation");
            let observed = fe_codegen::emit_module_sonatina_bytecode_with_observability(
                db,
                top_mod,
                level,
                None,
                &Default::default(),
            )
            .expect("observable bytecode compilation");
            assert!(!plain.is_empty());
            assert_eq!(
                plain.keys().collect::<Vec<_>>(),
                observed.keys().collect::<Vec<_>>()
            );
            for (name, ordinary) in &plain {
                let instrumented = &observed[name];
                assert!(!ordinary.deploy.is_empty());
                assert!(!ordinary.runtime.is_empty());
                assert_eq!(
                    ordinary.deploy, instrumented.deploy,
                    "creation: {name}, {level:?}"
                );
                assert_eq!(
                    ordinary.runtime, instrumented.runtime,
                    "runtime: {name}, {level:?}"
                );
                assert!(instrumented.deploy_observability.is_some());
                assert!(instrumented.runtime_observability.is_some());
                assert!(ordinary.deploy_observability.is_none());
                assert!(ordinary.runtime_observability.is_none());
            }
        }
    });
}

fn sonatina_function_body<'a>(ir: &'a str, symbol_segment: &str) -> Option<&'a str> {
    let header = ir
        .lines()
        .find(|line| line.starts_with("func ") && line.contains(symbol_segment))?;
    let start = ir.find(header)?;
    let body = &ir[start..];
    let end = body.find("\n}\n").map_or(body.len(), |end| end + 2);
    Some(&body[..end])
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "packed_hash_words.fe")]
fn packed_hash_exports_only_numeric_words(fixture: Fixture<&str>) {
    with_top_mod_for_source(&fixture, |db, top_mod| {
        for level in [OptLevel::O1, OptLevel::O2] {
            let ir = emit_module_sonatina_ir_optimized(db, top_mod, level, None)
                .expect("packed hash IR should emit");
            let body = sonatina_function_body(&ir, "%contract_runtime_root_Hashes(")
                .expect("hash runtime should emit");
            assert!(
                !body.contains("mstore8"),
                "byte stores in {level:?}:\n{body}"
            );
            assert!(
                !body.contains("[i8;"),
                "expanded byte object in {level:?}:\n{body}"
            );
            assert!(
                !body.contains("obj."),
                "unscalarized hash input in {level:?}:\n{body}"
            );
            assert!(
                !body.contains("phi "),
                "conversion loop in {level:?}:\n{body}"
            );
            // Four ABI return stores, in addition to each preimage's numeric words.
            assert_eq!(
                body.matches("mstore ").count(),
                1 + 1 + 2 + 3 + 4,
                "stores in {level:?}:\n{body}"
            );
            let mut widths = Vec::new();
            for block in body.split("\n    block") {
                if let Some((preimage, hash)) = block.split_once("evm_keccak256 ") {
                    let width: usize = hash
                        .lines()
                        .next()
                        .unwrap()
                        .split_whitespace()
                        .last()
                        .unwrap()
                        .trim_end_matches(".i256;")
                        .parse()
                        .unwrap();
                    assert_eq!(
                        preimage.matches("mstore ").count(),
                        width.div_ceil(32),
                        "preimage in {level:?}:\n{block}"
                    );
                    assert!(
                        !block.contains("br "),
                        "conversion branch in {level:?}:\n{block}"
                    );
                    widths.push(width);
                }
            }
            widths.sort_unstable();
            assert_eq!(widths, [5, 32, 64, 69]);
        }
    });
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "zero_sized_const_aggregates_do_not_emit_const_regions.fe")]
fn zero_sized_const_aggregates_do_not_emit_const_regions(fixture: Fixture<&str>) {
    let ir = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod).expect("Sonatina IR should emit")
    });

    assert!(
        !ir.contains("global private const"),
        "zero-sized const aggregate should not emit a const global:\n{ir}"
    );
    assert!(
        !ir.contains("const.ref"),
        "zero-sized const aggregate should not emit a const ref:\n{ir}"
    );
    assert!(
        !ir.contains("data $const_region"),
        "zero-sized const aggregate should not emit section data:\n{ir}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "assert_macro_message_lowers_to_direct_revert_payload.fe")]
fn assert_macro_message_lowers_to_direct_revert_payload(fixture: Fixture<&str>) {
    let ir = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod).expect("Sonatina IR should emit")
    });

    assert!(
        ir.contains("evm_revert") && ir.contains("100.i256"),
        "`assert!` with a message should lower to direct Solidity Error(string) revert data:\n{ir}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "sonatina_function_names_disambiguate_module_conflicts.fe")]
fn sonatina_function_names_disambiguate_module_conflicts(fixture: Fixture<&str>) {
    let ir = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod).expect("Sonatina IR should emit")
    });

    let names = sonatina_function_names(&ir);
    let unique_names = names.iter().collect::<HashSet<_>>();
    assert_eq!(
        names.len(),
        unique_names.len(),
        "Sonatina function names must be unique across source modules:\n{ir}"
    );
    assert!(
        names
            .iter()
            .filter(|name| name.ends_with("__same") || name.contains("__same_"))
            .all(|name| name.contains("__left__same") || name.contains("__right__same")),
        "colliding module functions should include their module paths:\n{ir}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "sonatina_function_names_disambiguate_generic_specializations.fe")]
fn sonatina_function_names_disambiguate_generic_specializations(fixture: Fixture<&str>) {
    let ir = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod).expect("Sonatina IR should emit")
    });

    let names = sonatina_function_names(&ir);
    let unique_names = names.iter().collect::<HashSet<_>>();
    assert_eq!(
        names.len(),
        unique_names.len(),
        "Sonatina function names must be unique across generic specializations:\n{ir}"
    );
    assert!(
        names
            .iter()
            .filter(|name| name.starts_with("identity"))
            .all(|name| name.starts_with("identity__g")),
        "colliding generic specializations should include generic identity components:\n{ir}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures", glob: "pointer_first_class.fe")]
fn first_class_pointer_fixture_lowers_to_sonatina_ir(fixture: Fixture<&str>) {
    let ir = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod).expect("Sonatina IR should emit")
    });

    assert!(
        ir.contains("evm_malloc") && ir.contains("mstore") && ir.contains("mload"),
        "first-class pointer fixture should lower through memory operations:\n{ir}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "fixed_mem_buffer_exposes_constant_nonescaping_malloc_to_backend.fe")]
fn fixed_mem_buffer_exposes_constant_nonescaping_malloc_to_backend(fixture: Fixture<&str>) {
    let ir = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir_optimized(db, top_mod, OptLevel::O1, None)
            .expect("optimized Sonatina IR should emit")
    });

    assert!(
        ir.split("\n}\n")
            .any(|body| body.contains("evm_malloc 64.i256") && body.contains("evm_keccak256")),
        "fixed buffers must expose a constant malloc in the consuming function so backend \
         non-escape planning can place it in static scratch memory:\n{ir}"
    );
    assert!(
        ir.split("\n}\n").any(|body| {
            body.contains("evm_malloc 128.i256")
                && body.contains("evm_malloc 64.i256")
                && body.contains("evm_static_call")
        }),
        "fixed precompile input/output buffers must remain constant allocations in the consuming \
         function so backend non-escape planning can place them in static scratch memory:\n{ir}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "fixed_array_pair_read_leaves_no_loop.fe")]
fn fixed_array_pair_read_leaves_no_loop(fixture: Fixture<&str>) {
    let ir = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir_optimized(db, top_mod, OptLevel::O1, None)
            .expect("optimized Sonatina IR should emit")
    });
    assert!(
        ir.contains("evm_calldata_load 4.i256") && ir.contains("evm_calldata_load 36.i256"),
        "the elements should load straight from calldata:\n{ir}"
    );
    assert!(
        !ir.contains("obj.") && !ir.contains("phi") && !ir.contains("mload"),
        "the pair should leave no array object, loop or load from memory:\n{ir}"
    );
    // The only allocation left holds the return value.
    assert_eq!(ir.matches("evm_malloc").count(), 1, "{ir}");
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "dynamically_indexed_value_is_stored_once.fe")]
fn dynamically_indexed_value_is_stored_once(fixture: Fixture<&str>) {
    let ir = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod).expect("Sonatina IR should emit")
    });
    let start = ir.find("%sum(").expect("`sum` should be emitted");
    let body = &ir[start..start + ir[start..].find("\n}\n").expect("`sum` should end")];
    // Each read used to copy the whole array into an object of its own.
    assert_eq!(
        body.matches("obj.alloc [i8; 64]").count(),
        1,
        "one object should hold `block` for every read:\n{body}"
    );
    assert!(
        body.find("obj.alloc [i8; 64]") < body.find("phi"),
        "`block` should be stored where it is defined, before the loop:\n{body}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "folded_const_data_leaves_no_runtime_data.fe")]
fn folded_const_data_leaves_no_runtime_data(fixture: Fixture<&str>) {
    let lo = {
        let mut word = [0; 32];
        word[28..].copy_from_slice(&0x1234567u32.to_be_bytes());
        word
    };
    with_top_mod_for_source(&fixture, |db, top_mod| {
        for level in [OptLevel::O0, OptLevel::O1, OptLevel::Os] {
            let bytecode = fe_codegen::emit_module_sonatina_bytecode(
                db,
                top_mod,
                level,
                None,
                &Default::default(),
            )
            .expect("bytecode should emit");
            let runtime = &bytecode["Clamp"].runtime;
            // Every load of `LIMITS` folds, so its words have no reader.
            assert!(
                !runtime.windows(32).any(|window| window == lo),
                "`LIMITS` data in the runtime at {level:?}: {}",
                hex::encode(runtime)
            );
        }
    });
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "storage_map_root_effect_reports_runtime_root_error.fe")]
fn storage_map_root_effect_reports_runtime_root_error(fixture: Fixture<&str>) {
    let err = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod)
            .expect_err("a standalone root cannot take a StorageMap effect")
    });
    let message = err.to_string();
    assert!(
        message.contains("standalone root")
            && message.contains("no caller to supply ordinary effect parameters")
            && message.contains("with (...)"),
        "unexpected error message:\n{message}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "manual_root_trait_effect_reports_missing_provider.fe")]
fn manual_root_trait_effect_reports_missing_provider(fixture: Fixture<&str>) {
    let err = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod)
            .expect_err("a manual contract root cannot take a trait effect")
    });
    let message = err.to_string();
    assert!(
        message.contains("function `runtime`")
            && message.contains("nothing provides its effect `k`")
            && message.contains("with (...)"),
        "unexpected error message:\n{message}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "storage_map_free_function_compiles_with_concrete_provider.fe")]
fn storage_map_free_function_compiles_with_concrete_provider(fixture: Fixture<&str>) {
    let output = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod)
            .expect("StorageMap helpers should compile from a concrete provider")
    });
    assert!(
        output.contains("func private %get_balance") && output.contains("object @C"),
        "concrete-provider StorageMap helper should emit real Sonatina IR:\n{output}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "sonatina_ir_rejects_target_only_output.fe")]
fn sonatina_ir_rejects_target_only_output(fixture: Fixture<&str>) {
    let err = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod).expect_err("empty packages should not emit IR")
    });
    let message = err.to_string();
    assert!(
        message.contains("no root objects") && message.contains("target-only Sonatina IR"),
        "unexpected error message:\n{message}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures", glob: "raw_log_emit.fe")]
fn raw_log_emit_sonatina_ir_lowers_native_pointer_provider(fixture: Fixture<&str>) {
    let output = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod)
            .expect("native pointer providers should lower for Sonatina")
    });

    assert!(
        output.contains("func private %raw_emit") && output.contains("object @main"),
        "raw_log_emit should emit real Sonatina IR, not target-only output:\n{output}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "constant_oob_index_terminates_without_continuation_projection.fe")]
fn constant_oob_index_terminates_without_continuation_projection(fixture: Fixture<&str>) {
    let output = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod)
            .expect("constant out-of-bounds array access should lower to a panic")
    });

    assert!(
        output.contains("mstore 4.i256 50.i256 i256;")
            && output.contains("evm_revert 0.i256 36.i256"),
        "constant out-of-bounds array access should lower to a `Panic(0x32)` revert:\n{output}"
    );
    assert!(
        !output.contains("br 1.i1"),
        "constant out-of-bounds array access should not emit a conditional true branch plus continuation:\n{output}"
    );
    assert!(
        !output.contains("obj_index") && !output.contains("const_index"),
        "constant out-of-bounds array access should not continue into index projection IR:\n{output}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "nonreturning_continuation_does_not_root_live_storage.fe")]
fn nonreturning_continuation_does_not_root_live_storage(fixture: Fixture<&str>) {
    let output = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod).expect("Sonatina IR should emit")
    });
    let demand = sonatina_function_body(&output, "%demand(").expect("`demand` should be emitted");

    assert!(
        !demand.contains("obj.alloc"),
        "a borrow after a nonreturning call must not give the value returned on the live path runtime storage:\n{demand}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "semantic_never_returning_recv_returns_emit_sonatina_ir.fe")]
fn semantic_never_returning_recv_returns_emit_sonatina_ir(fixture: Fixture<&str>) {
    let output = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod)
            .expect("semantic never-returning recv arms should emit Sonatina IR")
    });

    assert!(
        output.contains("object @C") && output.contains("evm_invalid"),
        "never-returning recv arms should lower to real terminating IR:\n{output}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "runtime_abi_head_guard_matches_modern_solidity_signed_size_check.fe")]
fn runtime_abi_head_guard_matches_modern_solidity_signed_size_check(fixture: Fixture<&str>) {
    let output = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod).expect("Sonatina IR should emit")
    });

    assert!(
        output.lines().any(|line| {
            line.contains("call %")
                && line.contains("validate_runtime_head")
                && line.contains("4.i256 32.i256")
        }),
        "runtime decoder should validate its one-word head after the selector:\n{output}"
    );
    assert!(
        output.lines().any(|line| {
            line.contains("call %")
                && line.contains("validate_runtime_head")
                && line.contains("4.i256 0.i256")
        }),
        "zero-argument runtime decoder should retain its empty-head path:\n{output}"
    );

    let guard = sonatina_function_body(&output, "validate_runtime_head")
        .expect("Sol ABI should provide runtime head validation");
    let comparisons = guard
        .lines()
        .filter(|line| line.contains(" = lt ") || line.contains(" = slt "))
        .collect::<Vec<_>>();
    assert_eq!(
        comparisons.len(),
        1,
        "Sol runtime head validation should use one size comparison:\n{guard}"
    );
    assert!(
        comparisons[0].contains(" = slt "),
        "Sol runtime head validation should use Solidity's signed size comparison:\n{guard}"
    );
}

// Sonatina IR tests only run on fixtures that the backend currently supports. Unsupported
// fixtures will produce LowerError::Unsupported, which we skip gracefully.
fixture_shards!(
    sonatina_ir_snap,
    concat!(env!("CARGO_MANIFEST_DIR"), "/tests/fixtures"),
    "*.fe",
    DriverDataBase::default,
    check_sonatina_ir,
);

fn check_sonatina_ir(db: &mut DriverDataBase, fixture: &test_utils::fixtures::Fixture) {
    let _logging = test_utils::setup_test_tracing();
    let file_url = Url::from_file_path(fixture.path()).expect("fixture path should be absolute");
    let file = db
        .workspace()
        .touch(db, file_url, Some(fixture.content().to_string()));
    let top_mod = db.top_mod(file);

    let output = match emit_module_sonatina_ir(db, top_mod) {
        Ok(ir) => ir,
        Err(fe_codegen::LowerError::Unsupported(msg)) => {
            info!("SKIP {}: unsupported ({msg})", fixture.path());
            return;
        }
        Err(err) => panic!("Sonatina IR lowering failed: {err}"),
    };

    // Store snapshots in the sonatina_ir/ subdirectory.
    let fixture_path = Path::new(fixture.path());
    let fixture_name = fixture_path.file_stem().unwrap().to_str().unwrap();
    let snapshot_dir = fixture_path.parent().unwrap().join("sonatina_ir");

    let mut settings = Settings::new();
    settings.set_snapshot_path(snapshot_dir);
    settings.set_input_file(fixture.path());
    settings.set_prepend_module_to_snapshot(false);
    settings.bind(|| {
        _insta::assert_snapshot!(fixture_name, output);
    });
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "maybe_mut_bodies_share_callees.fe")]
fn maybe_mut_bodies_share_callees(fixture: Fixture<&str>) {
    let ir = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod).expect("Sonatina IR should emit")
    });

    let notes = ir
        .lines()
        .filter(|line| line.starts_with("func ") && line.contains("note"))
        .count();
    assert_eq!(
        notes, 1,
        "both bodies of `slot` should call one instance of `note`:\n{ir}"
    );
}

#[test]
fn unroll_hints_control_sonatina_loop_unrolling() {
    let source = r#"
msg LoopMsg {
    #[selector = 0x01]
    Unrolled { x: u256 } -> u256,
    #[selector = 0x02]
    KeptRolled { x: u256 } -> u256,
    #[selector = 0x03]
    AutoUnrolled { x: u256 } -> u256,
}

pub contract LoopProbe {
    recv LoopMsg {
        Unrolled { x } -> u256 {
            unrolled(x)
        }
        KeptRolled { x } -> u256 {
            kept_rolled(x)
        }
        AutoUnrolled { x } -> u256 {
            auto_unrolled(x)
        }
    }
}

#[inline(never)]
fn unrolled(_ x: u256) -> u256 {
    let mut acc: u256 = x
    #[unroll]
    for i in 0..5 {
        if (acc & 1) == 0 {
            acc = acc ^ (i as u256)
        } else {
            acc = acc + 3
        }
    }
    acc
}

#[inline(never)]
fn kept_rolled(_ x: u256) -> u256 {
    let mut acc: u256 = x
    #[unroll(never)]
    for i in 0..3 {
        acc = acc ^ (i as u256)
    }
    acc
}

#[inline(never)]
fn auto_unrolled(_ x: u256) -> u256 {
    let mut acc: u256 = x
    for i in 0..3 {
        acc = acc ^ (i as u256)
    }
    acc
}
"#;
    let mut db = DriverDataBase::default();
    let file_url = Url::parse("file:///unroll_hints_test.fe").unwrap();
    let file = db
        .workspace()
        .touch(&mut db, file_url, Some(source.to_string()));
    let top_mod = db.top_mod(file);
    let ir = emit_module_sonatina_ir_optimized(&db, top_mod, OptLevel::O2, None)
        .expect("optimized Sonatina IR should emit");

    let mut sections = ir.split("\nfunc ");
    let _ = sections.next();
    let mut unrolled_body = None;
    let mut kept_rolled_body = None;
    let mut auto_unrolled_body = None;
    for sec in sections {
        let header = sec.lines().next().unwrap_or("");
        if header.contains("%unrolled(") {
            unrolled_body = Some(sec);
        } else if header.contains("%kept_rolled(") {
            kept_rolled_body = Some(sec);
        } else if header.contains("%auto_unrolled(") {
            auto_unrolled_body = Some(sec);
        }
    }
    let unrolled_body = unrolled_body.unwrap_or_else(|| panic!("missing unrolled fn:\n{ir}"));
    let kept_rolled_body =
        kept_rolled_body.unwrap_or_else(|| panic!("missing kept_rolled fn:\n{ir}"));
    let auto_unrolled_body =
        auto_unrolled_body.unwrap_or_else(|| panic!("missing auto_unrolled fn:\n{ir}"));

    // `unrolled` has internal branches (`if`) so only the hinted generalized
    // unroller handles it; its loop induction variable (`= lt ... 5.i256`)
    // should be completely gone.
    assert!(
        !unrolled_body.contains(" = lt ") && !unrolled_body.contains(" 5.i256"),
        "expected #[unroll] loop to be fully unrolled:\n{unrolled_body}"
    );
    // The unannotated control loop (`auto_unrolled`) proves the tiny 3-trip
    // loop normally auto-unrolls, while `#[unroll(never)]` (`kept_rolled`)
    // keeps its loop backedge intact.
    assert!(
        !auto_unrolled_body.contains("phi "),
        "expected unannotated 3-trip loop to auto-unroll:\n{auto_unrolled_body}"
    );
    assert!(
        kept_rolled_body.contains("phi "),
        "expected #[unroll(never)] loop to stay rolled:\n{kept_rolled_body}"
    );
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures", glob: "match_int_switch.fe")]
fn integer_matches_are_switches(fixture: Fixture<&str>) {
    let ir = with_top_mod_for_source(&fixture, |db, top_mod| {
        emit_module_sonatina_ir(db, top_mod).expect("Sonatina IR should emit")
    });
    for name in [
        "dense",
        "sparse",
        "signed_i8",
        "signed_i256",
        "wide",
        "bytes",
        "either",
        "pair",
        "by_usize",
        "by_isize",
        "single",
        "is_seven",
        "route",
    ] {
        let body = sonatina_function_body(&ir, &format!("%{name}("))
            .unwrap_or_else(|| panic!("missing function `{name}`:\n{ir}"));
        assert_eq!(
            body.matches("br_table").count(),
            1,
            "`{name}` should switch once:\n{body}"
        );
        // `pair` still compares its `bool` component; no integer key is
        // tested with `eq`.
        let allowed_eq = usize::from(name == "pair");
        assert_eq!(
            body.matches(" = eq ").count(),
            allowed_eq,
            "`{name}` should not test its keys one by one:\n{body}"
        );
    }

    // Keys are written at the width and signedness of the scrutinee.
    let signed = sonatina_function_body(&ir, "%signed_i8(").expect("signed_i8");
    for key in ["-3.i8", "-1.i8", "0.i8", "5.i8", "127.i8"] {
        assert!(signed.contains(key), "missing key {key}:\n{signed}");
    }
    let bytes = sonatina_function_body(&ir, "%bytes(").expect("bytes");
    for key in ["0.i8", "-1.i8"] {
        assert!(bytes.contains(key), "missing key {key}:\n{bytes}");
    }
    let single = sonatina_function_body(&ir, "%single(").expect("single");
    assert!(single.contains("7.i8"), "missing key 7:\n{single}");
}

/// The keys of a `br_table` line, `br_table v7 block3 (1.i32 block6) ...`, and
/// the type of its keys.
fn br_table_keys(line: &str) -> (String, Vec<String>) {
    let mut ty = String::new();
    let keys = line
        .split('(')
        .skip(1)
        .map(|case| {
            let key = case.split_whitespace().next().expect("a key");
            let (value, key_ty) = key.rsplit_once('.').expect("a typed key");
            ty = key_ty.to_string();
            value.to_string()
        })
        .collect();
    (ty, keys)
}

/// The EVM opcodes of `code` as tokens. Push immediates are kept, except the
/// destination pushed for a jump, which depends on the layout of the code.
fn evm_tokens(code: &[u8]) -> Vec<String> {
    let mut tokens = Vec::new();
    let mut pc = 0;
    while pc < code.len() {
        let op = code[pc];
        if (0x60..=0x7f).contains(&op) {
            let len = usize::from(op - 0x5f);
            let end = (pc + 1 + len).min(code.len());
            let is_destination = matches!(code.get(end), Some(0x56 | 0x57));
            tokens.push(if is_destination {
                "PUSH destination".to_string()
            } else {
                let immediate: String = code[pc + 1..end]
                    .iter()
                    .map(|byte| format!("{byte:02x}"))
                    .collect();
                format!("PUSH{len} {immediate}")
            });
            pc = end;
        } else {
            tokens.push(format!("{op:02x}"));
            pc += 1;
        }
    }
    tokens
}

/// The comparisons that choose an arm: each push of one of `keys` followed by
/// its comparison and branch (`PUSH4 key; [DUP]; LT or EQ; PUSH destination; JUMPI`),
/// in code order. The code of the arms between the tests is not included.
fn key_tests(tokens: &[String], keys: &[String]) -> Vec<Vec<String>> {
    let is_key = |token: &String| {
        token
            .strip_prefix("PUSH4 ")
            .is_some_and(|immediate| keys.iter().any(|key| key == immediate))
    };
    let mut tests = Vec::new();
    for i in 0..tokens.len() {
        if !is_key(&tokens[i]) {
            continue;
        }
        if let Some(window) = tokens.get(i..i + 5)
            && matches!(window[2].as_str(), "10" | "14")
            && window[3] == "PUSH destination"
            && window[4] == "57"
        {
            tests.push(window.to_vec());
        } else if let Some(window) = tokens.get(i..i + 4)
            && matches!(window[1].as_str(), "10" | "14")
            && window[2] == "PUSH destination"
            && window[3] == "57"
        {
            tests.push(window.to_vec());
        }
    }
    for key in keys {
        let push = format!("PUSH4 {key}");
        assert!(
            tests.iter().any(|test| test[0] == push),
            "missing comparison for selector {key}"
        );
    }
    tests
}

#[dir_test(dir: "$CARGO_MANIFEST_DIR/tests/fixtures/sonatina_ir_semantic", glob: "dispatch_match_twin.fe")]
fn dispatch_match_twin(fixture: Fixture<&str>) {
    let (ir, bytecode) = with_top_mod_for_source(&fixture, |db, top_mod| {
        (
            emit_module_sonatina_ir_optimized(db, top_mod, OptLevel::O1, None)
                .expect("optimized Sonatina IR should emit"),
            fe_codegen::emit_module_sonatina_bytecode(
                db,
                top_mod,
                OptLevel::O1,
                None,
                &Default::default(),
            )
            .expect("bytecode should emit"),
        )
    });

    // Both runtime roots switch once over the 32 selectors, typed `i32`.
    let tables: Vec<(String, Vec<String>)> = ir
        .lines()
        .filter(|line| line.contains("br_table"))
        .map(br_table_keys)
        .filter(|(_, keys)| keys.len() == 32)
        .collect();
    assert_eq!(tables.len(), 2, "one 32-key switch per contract:\n{ir}");
    assert_eq!(tables[0].0, "i32");
    assert_eq!(tables[1].0, "i32");
    let mut keys: Vec<Vec<String>> = tables.into_iter().map(|(_, keys)| keys).collect();
    keys.iter_mut().for_each(|keys| keys.sort());
    assert_eq!(keys[0], keys[1], "the two switches have the same keys");

    // The comparison trees are the same code, apart from jump destinations.
    let selectors: Vec<String> = fixture
        .content()
        .lines()
        .filter_map(|line| line.trim().strip_prefix("#[selector = 0x"))
        .map(|rest| rest.trim_end_matches(']').to_string())
        .collect();
    assert_eq!(selectors.len(), 32);
    let rust = evm_tokens(&bytecode["Disp32"].runtime);
    let written = evm_tokens(&bytecode["Twin32"].runtime);
    assert_eq!(
        key_tests(&rust, &selectors),
        key_tests(&written, &selectors),
        "the Fe match and the Rust dispatcher should search alike"
    );
}
