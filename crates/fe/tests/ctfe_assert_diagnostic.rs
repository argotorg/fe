use std::{fs, process::Command};

fn run_fe(args: &[&str], file: &std::path::Path) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_fe"))
        .args(args)
        .arg(file)
        .output()
        .unwrap()
}

fn assert_structured_const_assert_diag(
    output: &str,
    expected_sites: &[&str],
    expected_note: Option<&str>,
) {
    let mut blocks: Vec<_> = output
        .split("error[")
        .skip(1)
        .filter(|block| {
            block
                .lines()
                .next()
                .is_some_and(|line| line.contains("assertion failed in const context"))
        })
        .collect();
    assert_eq!(blocks.len(), expected_sites.len(), "{output}");
    for site in expected_sites {
        let index = blocks
            .iter()
            .position(|block| {
                let lines: Vec<_> = block.lines().collect();
                let Some(label_idx) = lines
                    .iter()
                    .position(|line| line.contains("while evaluating this") && line.contains('^'))
                else {
                    return false;
                };
                if lines[label_idx].contains('╰') {
                    let Some(start_idx) = lines[..label_idx]
                        .iter()
                        .rposition(|line| line.contains('╭'))
                    else {
                        return false;
                    };
                    let span_start = start_idx.saturating_sub(1);
                    lines[span_start..label_idx]
                        .iter()
                        .any(|line| line.contains(site))
                } else {
                    label_idx > 0 && lines[label_idx - 1].contains(site)
                }
            })
            .unwrap_or_else(|| panic!("missing primary label for {site} in {output}"));
        let block = blocks.swap_remove(index);
        assert_eq!(block.matches("while evaluating this").count(), 1, "{block}");
        assert!(block.contains("`assert!` evaluated to `false`"), "{block}");
        if let Some(note) = expected_note {
            assert!(
                block.contains(&format!("assertion message: {note}")),
                "{block}"
            );
        }
    }
    assert!(
        !output.contains("MIR lowering failed")
            && !output.contains("ExprId(")
            && !output.contains("CalleeError"),
        "unexpected raw debug output in diagnostic:\n{output}"
    );
}

fn reproducer_source(message: Option<&str>, call_body: &str) -> String {
    let assert_stmt = match message {
        Some(message) => format!("assert!(n > 0 && n <= 32, \"{message}\")"),
        None => "assert!(n > 0 && n <= 32)".to_string(),
    };
    format!(
        r#"
const fn prefix_shift(_ n: usize) -> u256 {{
    {assert_stmt}
    ((32 - n) * 8) as u256
}}

pub struct BoundedWord<const N: usize> {{
    word: u256,
}}

impl<const N: usize> BoundedWord<N> {{
    const SHIFT: u256 = prefix_shift(N)

    pub const fn from_word(_ word: u256) -> Self {{
        let _ = Self::SHIFT
        Self {{ word }}
    }}
}}

{call_body}
"#
    )
}

#[test]
fn associated_const_assert_without_message_reports_spans_in_check_and_test() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("bounded_word.fe");
    fs::write(
        &path,
        reproducer_source(
            None,
            "#[test]\nfn bad() {\n    let _ = BoundedWord<0>::from_word(1)\n}\n",
        ),
    )
    .unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
    assert!(!check.status.success(), "fe check unexpectedly succeeded");
    let check_stderr = String::from_utf8_lossy(&check.stderr);
    assert_structured_const_assert_diag(&check_stderr, &["BoundedWord<0>::from_word(1)"], None);
    assert!(
        check_stderr.contains("bounded_word.fe:22:")
            && check_stderr.contains("3 │     assert!(n > 0 && n <= 32)"),
        "expected both call-site and assert spans in fe check:\n{check_stderr}"
    );

    let test = run_fe(&["test", "--color", "never"], &path);
    assert!(!test.status.success(), "fe test unexpectedly succeeded");
    let test_out = format!(
        "{}\n{}",
        String::from_utf8_lossy(&test.stdout),
        String::from_utf8_lossy(&test.stderr)
    );
    assert_structured_const_assert_diag(&test_out, &["BoundedWord<0>::from_word(1)"], None);
}

#[test]
fn associated_const_assert_with_message_reports_message_and_spans() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("bounded_word_msg.fe");
    let msg = "BoundedWord length must be in 1..=32";
    fs::write(
        &path,
        reproducer_source(
            Some(msg),
            "#[test]\nfn bad() {\n    let _ = BoundedWord<0>::from_word(1)\n}\n",
        ),
    )
    .unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
    assert!(!check.status.success(), "fe check unexpectedly succeeded");
    let check_stderr = String::from_utf8_lossy(&check.stderr);
    assert_structured_const_assert_diag(
        &check_stderr,
        &["BoundedWord<0>::from_word(1)"],
        Some(msg),
    );

    let test = run_fe(&["test", "--color", "never"], &path);
    assert!(!test.status.success(), "fe test unexpectedly succeeded");
    let test_out = format!(
        "{}\n{}",
        String::from_utf8_lossy(&test.stdout),
        String::from_utf8_lossy(&test.stderr)
    );
    assert_structured_const_assert_diag(&test_out, &["BoundedWord<0>::from_word(1)"], Some(msg));
}

#[test]
fn direct_associated_const_reference_reports_assert_message_and_spans() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("direct_const.fe");
    let msg = "BoundedWord length must be in 1..=32";
    fs::write(
        &path,
        reproducer_source(
            Some(msg),
            "fn bad() {\n    let _ = BoundedWord<0>::SHIFT\n}\n",
        ),
    )
    .unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
    assert!(!check.status.success(), "fe check unexpectedly succeeded");
    let check_stderr = String::from_utf8_lossy(&check.stderr);
    assert_structured_const_assert_diag(&check_stderr, &["BoundedWord<0>::SHIFT"], Some(msg));
}

#[test]
fn valid_and_uninstantiated_generic_associated_const_checks_pass() {
    let dir = tempfile::tempdir().unwrap();
    let generic_path = dir.path().join("generic_only.fe");
    fs::write(
        &generic_path,
        reproducer_source(Some("BoundedWord length must be in 1..=32"), ""),
    )
    .unwrap();
    let check = run_fe(
        &["check", "--standalone", "--color", "never"],
        &generic_path,
    );
    assert!(
        check.status.success(),
        "uninstantiated generic definition failed fe check:\n{}",
        String::from_utf8_lossy(&check.stderr)
    );

    let valid_path = dir.path().join("valid_word.fe");
    fs::write(
        &valid_path,
        reproducer_source(
            Some("BoundedWord length must be in 1..=32"),
            "#[test]\nfn ok() {\n    let w = BoundedWord<8>::from_word(1)\n    assert!(w.word == 1)\n}\n",
        ),
    )
    .unwrap();
    let check_ok = run_fe(&["check", "--standalone", "--color", "never"], &valid_path);
    assert!(
        check_ok.status.success(),
        "valid BoundedWord instantiation failed fe check:\n{}",
        String::from_utf8_lossy(&check_ok.stderr)
    );
    let test_ok = run_fe(&["test", "--color", "never"], &valid_path);
    assert!(
        test_ok.status.success(),
        "valid BoundedWord instantiation failed fe test:\n{}\n{}",
        String::from_utf8_lossy(&test_ok.stdout),
        String::from_utf8_lossy(&test_ok.stderr)
    );
}

#[test]
fn untaken_ctfe_branch_with_failing_associated_const_passes_check_and_test() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("untaken_ctfe_branch.fe");
    let source = r#"
const fn fail(_ n: usize) -> usize {
    assert!(n > 0, "boom")
    n
}

struct Foo<const N: usize> {}

impl<const N: usize> Foo<N> {
    const BAD: usize = fail(N)
    const OK_WRAP: usize = if true { 1 } else { Self::BAD }
}

const OK: usize = if true { 1 } else { Foo<0>::BAD }

const fn pick(_ b: bool) -> usize {
    if b { 1 } else { Foo<0>::BAD }
}

const OK_VIA_FN: usize = pick(true)

fn wrap<const N: bool>() -> usize {
    pick(N)
}

fn abort_now() -> ! {
    core::panic()
}

fn unreachable_const(_ run: bool) {
    if run {
        abort_now()
        let _ = Foo<0>::BAD
    }
}

#[test]
fn ok() {
    assert!(OK == 1)
    assert!(OK_VIA_FN == 1)
    assert!(Foo<0>::OK_WRAP == 1)
    assert!(pick(true) == 1)
    assert!(wrap<true>() == 1)
    unreachable_const(false)
}
"#;
    fs::write(&path, source).unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
    assert!(
        check.status.success(),
        "untaken CTFE branch with failing associated const failed fe check:\n{}",
        String::from_utf8_lossy(&check.stderr)
    );
    let test = run_fe(&["test", "--color", "never"], &path);
    assert!(
        test.status.success(),
        "untaken CTFE branch with failing associated const failed fe test:\n{}\n{}",
        String::from_utf8_lossy(&test.stdout),
        String::from_utf8_lossy(&test.stderr)
    );
}

#[test]
fn runtime_unfolded_call_to_failing_associated_const_reports_diagnostic() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("unfolded_runtime_branch.fe");
    let source = r#"
const fn fail(_ n: usize) -> usize {
    assert!(n > 0, "boom")
    n
}

struct Foo<const N: usize> {}

impl<const N: usize> Foo<N> {
    const BAD: usize = fail(N)
}

const fn pick(_ b: bool) -> usize {
    if b { 1 } else { Foo<0>::BAD }
}

fn bad_runtime(_ b: bool) -> usize {
    pick(b)
}
"#;
    fs::write(&path, source).unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
    assert!(!check.status.success(), "fe check unexpectedly succeeded");
    let check_stderr = String::from_utf8_lossy(&check.stderr);
    assert_structured_const_assert_diag(&check_stderr, &["pick(b)"], Some("boom"));
}

#[test]
fn forgotten_drop_with_failing_associated_const_passes_check_and_test() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("forgotten_drop.fe");
    let source = r#"
use core::mem
use core::ops::Drop

const fn fail(_ n: usize) -> usize {
    assert!(n > 0, "boom")
    n
}

struct Foo<const N: usize> {}

impl<const N: usize> Foo<N> {
    const BAD: usize = fail(N)
}

fn helper<const N: usize>() {
    let _ = Foo<N>::BAD
}

struct Token<const N: usize> {
    x: u256,
}

impl<const N: usize> Drop for Token<N> {
    fn drop(own self) {
        helper<N>()
    }
}

#[test]
fn no_drop() {
    let t = Token<0> { x: 1 }
    mem::forget(t)
}
"#;
    fs::write(&path, source).unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
    assert!(
        check.status.success(),
        "forgotten drop value with failing const failed fe check:\n{}",
        String::from_utf8_lossy(&check.stderr)
    );
    let test = run_fe(&["test", "--color", "never"], &path);
    assert!(
        test.status.success(),
        "forgotten drop value with failing const failed fe test:\n{}\n{}",
        String::from_utf8_lossy(&test.stdout),
        String::from_utf8_lossy(&test.stderr)
    );
}

#[test]
fn panic_with_value_encoder_failing_associated_const_reports_diagnostic() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("panic_encoder.fe");
    let source = r#"
use core::abi::{Abi, AbiFrame, AbiSize, Encode}

const fn fail(_ n: usize) -> usize {
    assert!(n > 0, "boom")
    n
}

struct Foo<const N: usize> {}

impl<const N: usize> Foo<N> {
    const BAD: usize = fail(N)
}

struct Oops<const N: usize> {}

impl<const N: usize> AbiSize for Oops<N> {
    const HEAD_SIZE: u256 = 32
    const IS_DYNAMIC: bool = false
}

impl<A: Abi, const N: usize> Encode<A> for Oops<N> {
    fn encode(self, _ out: core::abi::AbiFrame) {
        let _ = Foo<N>::BAD
    }
}

fn bad_panic() {
    core::panic_with_value(Oops<0> {})
}
"#;
    fs::write(&path, source).unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
    assert!(!check.status.success(), "fe check unexpectedly succeeded");
    let check_stderr = String::from_utf8_lossy(&check.stderr);
    assert_structured_const_assert_diag(
        &check_stderr,
        &["core::panic_with_value(Oops<0> {})"],
        Some("boom"),
    );
}

#[test]
fn custom_drop_forgetting_inner_field_passes_while_default_field_drop_fails() {
    let dir = tempfile::tempdir().unwrap();
    let forget_path = dir.path().join("custom_drop_forget.fe");
    let forget_source = r#"
use core::mem
use core::ops::Drop

const fn fail(_ n: usize) -> usize {
    assert!(n > 0, "token drop forbidden")
    n
}

struct Foo<const N: usize> {}

impl<const N: usize> Foo<N> {
    const BAD: usize = fail(N)
}

fn helper<const N: usize>() {
    let _ = Foo<N>::BAD
}

struct Token<const N: usize> {
    x: u256,
}

impl<const N: usize> Drop for Token<N> {
    fn drop(own self) {
        helper<N>()
    }
}

struct ForgettingWrapper<const N: usize> {
    inner: Token<N>,
}

impl<const N: usize> Drop for ForgettingWrapper<N> {
    fn drop(own self) {
        mem::forget(self.inner)
    }
}

#[test]
fn drop_forgetting_wrapper() {
    let _w = ForgettingWrapper<0> { inner: Token<0> { x: 1 } }
}
"#;
    fs::write(&forget_path, forget_source).unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &forget_path);
    assert!(
        check.status.success(),
        "custom Drop forgetting inner field failed fe check:\n{}",
        String::from_utf8_lossy(&check.stderr)
    );
    let test = run_fe(&["test", "--color", "never"], &forget_path);
    assert!(
        test.status.success(),
        "custom Drop forgetting inner field failed fe test:\n{}\n{}",
        String::from_utf8_lossy(&test.stdout),
        String::from_utf8_lossy(&test.stderr)
    );

    let delegate_path = dir.path().join("custom_drop_delegate.fe");
    let delegate_source = r#"
use core::ops::Drop

const fn fail(_ n: usize) -> usize {
    assert!(n > 0, "token drop forbidden")
    n
}

struct Foo<const N: usize> {}

impl<const N: usize> Foo<N> {
    const BAD: usize = fail(N)
}

fn helper<const N: usize>() {
    let _ = Foo<N>::BAD
}

struct Token<const N: usize> {
    x: u256,
}

impl<const N: usize> Drop for Token<N> {
    fn drop(own self) {
        helper<N>()
    }
}

struct DelegatingWrapper<const N: usize> {
    inner: Token<N>,
}

impl<const N: usize> Drop for DelegatingWrapper<N> {
    fn drop(own self) {}
}

#[test]
fn drop_delegating_wrapper() {
    let _w = DelegatingWrapper<0> { inner: Token<0> { x: 1 } }
}
"#;
    fs::write(&delegate_path, delegate_source).unwrap();

    let check = run_fe(
        &["check", "--standalone", "--color", "never"],
        &delegate_path,
    );
    assert!(!check.status.success(), "fe check unexpectedly succeeded");
    let check_stderr = String::from_utf8_lossy(&check.stderr);
    assert_structured_const_assert_diag(
        &check_stderr,
        &["DelegatingWrapper<0>"],
        Some("token drop forbidden"),
    );
}

const LANE_OVERWRITE: &str = r#"
use core::marker::{Pinned, Storage}
use core::ops::{Drop, LaneCodec, Location, StateIndex}
use std::evm::RawStorage

const fn check_get(_ n: usize) -> usize {
    assert!(n > 0, "lane get forbidden")
    n
}

ITEM_DEF

struct WriteOnlyLanes<const N: usize> {}

impl<const N: usize> WriteOnlyLanes<N> {
    const CHECK: usize = check_get(N)
}

impl<const N: usize> LaneCodec<Item> for WriteOnlyLanes<N> {
    const BITS: u256 = 32

    fn get(_ word: u256, offset: u256) -> Item {
        let _ = WriteOnlyLanes<N>::CHECK
        GET_ITEM
    }

    fn set(_ word: u256, offset: u256, value: own Item) -> u256 {
        SET_WORD
    }
}

struct Map { slot: u256 }

impl Pinned for Map {
    type Space = Storage
}

unsafe impl StateIndex for Map {
    type Key = u256
    type Entry = Item
    type Lanes = WriteOnlyLanes<0>

    fn locate(self, _ root: u256, _ key: u256) -> Location {
        Location { slot: root + key / 8, offset: (key % 8) * 32 }
    }
}

msg M {
    #[selector = 1]
    Set { key: u256, val: u32 },
}

pub contract C uses (storage: mut RawStorage) {
    mut map: Map,

    recv M {
        Set { key, val } uses (mut map) {
            map[key] = NEW_ITEM
        }
    }
}
"#;

fn lane_overwrite_source(zero_sized: bool) -> String {
    let source = LANE_OVERWRITE
        .replace(
            "ITEM_DEF",
            r#"struct Item { FIELDS }

impl Drop for Item {
    fn drop(own self) { DROP_BODY }
}"#,
        )
        .replace("GET_ITEM", "Item { GET_FIELDS }")
        .replace("NEW_ITEM", "Item { NEW_FIELDS }");
    if zero_sized {
        source
            .replace("GET_FIELDS", "")
            .replace("NEW_FIELDS", "")
            .replace("FIELDS", "")
            .replace("SET_WORD", "word")
    } else {
        source
            .replace(
                "GET_FIELDS",
                "value: ((word >> offset) & 0xffffffff).downcast_truncate()",
            )
            .replace("NEW_FIELDS", "value: val")
            .replace("FIELDS", "value: u32")
            .replace(
                "SET_WORD",
                "(word & !(0xffffffff << offset)) | ((value.value as u256) << offset)",
            )
    }
}

#[test]
fn lane_overwrite_skips_get_and_drop_for_uninhabited_variant() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("dead_lane.fe");
    let source = LANE_OVERWRITE
        .replace(
            "ITEM_DEF",
            r#"
const fn check_drop(_ n: usize) -> usize {
    assert!(n > 0, "dead token drop forbidden")
    n
}

struct Token<const N: usize> { x: u256 }
impl<const N: usize> Token<N> {
    const CHECK: usize = check_drop(N)
}
impl<const N: usize> Drop for Token<N> {
    fn drop(own self) {
        let _ = Token<N>::CHECK
        assert!(self.x > 0)
    }
}

enum E { Live, Dead(Token<0>, !) }
"#,
        )
        .replace("Item", "E")
        .replace("GET_ITEM", "E::Live")
        .replace("NEW_ITEM", "E::Live")
        .replace("SET_WORD", "word");
    fs::write(&path, source).unwrap();
    let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
    assert!(
        check.status.success(),
        "{}",
        String::from_utf8_lossy(&check.stderr)
    );
}

#[test]
fn lane_overwrite_runs_zero_sized_drop_without_get() {
    let dir = tempfile::tempdir().unwrap();
    let source = lane_overwrite_source(true)
        + r#"
const fn check_drop(_ n: usize) -> usize {
    assert!(n > 0, "drop reached")
    n
}

struct DropCheck<const N: usize> {}
impl<const N: usize> DropCheck<N> {
    const CHECK: usize = check_drop(N)
}

fn helper<const N: usize>() {
    let _ = DropCheck<N>::CHECK
    assert!(false)
}
"#;
    for n in [1, 0] {
        let path = dir.path().join(format!("drop{n}.fe"));
        fs::write(
            &path,
            source.replace("DROP_BODY", &format!("helper<{n}>()")),
        )
        .unwrap();
        let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
        let stderr = String::from_utf8_lossy(&check.stderr);
        assert_eq!(check.status.success(), n == 1, "{stderr}");
        assert!(!stderr.contains("lane get forbidden"), "{stderr}");
        if n == 0 {
            assert_structured_const_assert_diag(
                &stderr,
                &["helper<0>()", "map[key] = Item"],
                Some("drop reached"),
            );
        }
    }
}

#[test]
fn lane_overwrite_reads_old_item_only_for_effectful_drop() {
    let dir = tempfile::tempdir().unwrap();
    let source = lane_overwrite_source(false);
    for (name, body) in [("empty", ""), ("effectful", "assert!(self.value > 0)")] {
        let path = dir.path().join(format!("{name}.fe"));
        fs::write(&path, source.replace("DROP_BODY", body)).unwrap();
        let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
        let stderr = String::from_utf8_lossy(&check.stderr);
        assert_eq!(check.status.success(), body.is_empty(), "{stderr}");
        if !body.is_empty() {
            assert_structured_const_assert_diag(
                &stderr,
                &["map[key] = Item"],
                Some("lane get forbidden"),
            );
        }
    }
}

#[test]
fn read_only_lane_codec_skips_failing_set_while_write_reports_it() {
    let dir = tempfile::tempdir().unwrap();
    let common_prefix = r#"
use core::marker::{Pinned, Storage}
use core::ops::{LaneCodec, Location, StateIndex}
use std::evm::{Evm, RawStorage, keccak_words}

const fn fail(_ n: usize) -> usize {
    assert!(n > 0, "lane set forbidden")
    n
}

struct Bad<const N: usize> {}

impl<const N: usize> Bad<N> {
    const VAL: usize = fail(N)
}

struct ReadOnlyLanes<const N: usize> {}

impl<const N: usize> LaneCodec<u32> for ReadOnlyLanes<N> {
    const BITS: u256 = 32

    fn get(_ word: u256, offset: u256) -> u32 {
        ((word >> offset) & 0xffffffff).downcast_truncate()
    }

    fn set(_ word: u256, offset: u256, value: own u32) -> u256 {
        let _ = Bad<N>::VAL
        (word & !(0xffffffff << offset)) | ((value as u256) << offset)
    }
}

struct Counters<const N: usize> {
    slot: u256,
}

impl<const N: usize> Pinned for Counters<N> {
    type Space = Storage
}

unsafe impl<const N: usize> StateIndex for Counters<N> {
    type Key = u256
    type Entry = u32
    type Lanes = ReadOnlyLanes<N>

    fn locate(self, _ root: u256, _ key: u256) -> Location {
        let bits = <Self::Lanes as LaneCodec<Self::Entry>>::BITS
        let per_word = 256 / bits
        Location { slot: keccak_words([key / per_word, root]), offset: (key % per_word) * bits }
    }
}
"#;

    let read_path = dir.path().join("lane_read_only.fe");
    let read_source = format!(
        r#"{common_prefix}
msg M {{
    #[selector = 1]
    Get {{ key: u256 }} -> u32,
}}

pub contract C uses (storage: mut RawStorage) {{
    mut counters: Counters<0>,

    recv M {{
        Get {{ key }} -> u32 uses (counters) {{
            counters[key]
        }}
    }}
}}

#[test]
fn read_lane_only() uses (evm: mut Evm) {{
    let c = evm.create2<C>(value: Wei::zero(), args: (), salt: 0)
    let got: u32 = evm.call(addr: c, gas: 300000, value: Wei::zero(), message: M::Get {{ key: 0 }})
    assert!(got == 0)
}}
"#
    );
    fs::write(&read_path, &read_source).unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &read_path);
    assert!(
        check.status.success(),
        "read-only lane access failed fe check:\n{}",
        String::from_utf8_lossy(&check.stderr)
    );
    let test = run_fe(&["test", "--color", "never"], &read_path);
    assert!(
        test.status.success(),
        "read-only lane access failed fe test:\n{}\n{}",
        String::from_utf8_lossy(&test.stdout),
        String::from_utf8_lossy(&test.stderr)
    );

    let write_path = dir.path().join("lane_write.fe");
    let write_source = format!(
        r#"{common_prefix}
msg M {{
    #[selector = 1]
    Set {{ key: u256, val: u32 }},
}}

pub contract C uses (storage: mut RawStorage) {{
    mut counters: Counters<0>,

    recv M {{
        Set {{ key, val }} uses (mut counters) {{
            counters[key] = val
        }}
    }}
}}
"#
    );
    fs::write(&write_path, &write_source).unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &write_path);
    assert!(!check.status.success(), "fe check unexpectedly succeeded");
    let check_stderr = String::from_utf8_lossy(&check.stderr);
    assert_structured_const_assert_diag(
        &check_stderr,
        &["counters[key] = val"],
        Some("lane set forbidden"),
    );

    const FINISH_ON_DROP: &str = r#"use core::ops::Drop

struct Finish { value: u256 }

impl Drop for Finish {
    fn drop(own self) {
        std::evm::encode_bytes_return_from_calldata(data_ptr: 0, len: 0)
    }
}

fn finish_then_panic() -> ! {
    core::mem::drop(Finish { value: 1 })
    core::panic()
}"#;

    const HALTING_SLIDE: &str = r#"fn projected() -> mut u32 uses (x: mut u32) {
    yield mut x
    std::evm::encode_bytes_return_from_calldata(data_ptr: 0, len: 0)
}"#;

    const NESTED: &str = r#"fn inner() -> mut u32 uses (x: mut u32) {
    yield mut x
}

fn outer() -> mut u32 uses (counters: mut Counters<0>) {
    with (mut counters[0]) { yield mut inner() }
}"#;

    for (name, function, call, writes_back) in [
        (
            "panic_before_outer_yield",
            r#"fn inner() -> mut u32 uses (x: mut u32) {
    yield mut x
    core::panic()
}

fn update(_ x: mut u32) { x = 1 }

fn outer() -> mut u32 uses (x: mut u32) {
    update(mut inner())
    yield mut x
}"#,
            "with (mut counters[key]) { update(mut outer()) }",
            false,
        ),
        (
            "panic_in_helper_before_outer_yield",
            r#"fn inner() -> mut u32 uses (x: mut u32) {
    yield mut x
    core::panic()
}

fn update(_ x: mut u32) { x = 1 }

fn helper() uses (x: mut u32) { update(mut inner()) }

fn outer() -> mut u32 uses (x: mut u32) {
    helper()
    yield mut x
}"#,
            "with (mut counters[key]) { update(mut outer()) }",
            false,
        ),
        (
            "panic_in_nested_slide",
            r#"fn inner() -> mut u32 uses (x: mut u32) {
    yield mut x
    core::panic()
}

fn outer() -> mut u32 uses (x: mut u32) {
    yield mut inner()
}

fn update(_ x: mut u32) { x = 1 }"#,
            "with (mut counters[key]) { update(mut outer()) }",
            false,
        ),
        (
            "halt_in_nested_slide",
            r#"fn inner() -> mut u32 uses (x: mut u32) {
    yield mut x
    std::evm::encode_bytes_return_from_calldata(data_ptr: 0, len: 0)
}

fn outer() -> mut u32 uses (x: mut u32) {
    yield mut inner()
}

fn update(_ x: mut u32) { x = 1 }"#,
            "with (mut counters[key]) { update(mut outer()) }",
            true,
        ),
        (
            "finish_during_resume",
            r#"fn finish(_ x: mut u32) -> ! {
    std::evm::encode_bytes_return_from_calldata(data_ptr: 0, len: 0)
}

fn projected() -> mut u32 uses (counters: mut Counters<0>) {
    let x = mut counters[0]
    yield mut x
    finish(mut x)
}

fn update(_ x: mut u32) { x = 1 }"#,
            "update(mut projected())",
            true,
        ),
        (
            "abort_during_resume",
            r#"fn abort(_ x: mut u32) -> ! { core::panic() }

fn projected() -> mut u32 uses (counters: mut Counters<0>) {
    let x = mut counters[0]
    yield mut x
    abort(mut x)
}

fn update(_ x: mut u32) { x = 1 }"#,
            "update(mut projected())",
            false,
        ),
        (
            "abort_nested_projection",
            format!("{NESTED}\nfn abort(_ x: mut u32) -> ! {{ core::panic() }}").as_str(),
            "abort(mut outer())",
            false,
        ),
        (
            "finish_nested_projection",
            &format!(
                "{NESTED}\nfn finish(_ x: mut u32) -> ! {{ std::evm::encode_bytes_return_from_calldata(data_ptr: 0, len: 0) }}"
            ),
            "finish(mut outer())",
            true,
        ),
        (
            "finish_inner_lane",
            r#"fn inner() -> mut u32 uses (counters: mut Counters<0>) {
    yield mut counters[0]
}
fn outer() -> mut u32 uses (counters: mut Counters<0>) {
    yield mut inner()
}
fn finish(_ x: mut u32) -> ! {
    std::evm::encode_bytes_return_from_calldata(data_ptr: 0, len: 0)
}"#,
            "finish(mut outer())",
            true,
        ),
        (
            "resume_nested_projection",
            &format!("{NESTED}\nfn consume(_ x: mut u32) {{ x = 1 }}"),
            "consume(mut outer())",
            true,
        ),
        (
            "panic_in_slide",
            r#"fn projected() -> mut u32 uses (x: mut u32) {
    yield mut x
    core::panic()
}
fn update(_ x: mut u32) { x = 1 }"#,
            "with (mut counters[key]) { update(mut projected()) }",
            false,
        ),
        (
            "return_from_slide",
            r#"fn projected() -> mut u32 uses (x: mut u32) {
    yield mut x
}
fn update(_ x: mut u32) { x = 1 }"#,
            "with (mut counters[key]) { update(mut projected()) }",
            true,
        ),
        (
            "halt_in_slide",
            &format!("{HALTING_SLIDE}\nfn update(_ x: mut u32) {{ x = 1 }}"),
            "with (mut counters[key]) { update(mut projected()) }",
            true,
        ),
        (
            "abort_projection",
            format!("{HALTING_SLIDE}\nfn abort(_ x: mut u32) -> ! {{ core::panic() }}").as_str(),
            "with (mut counters[key]) { abort(mut projected()) }",
            false,
        ),
        (
            "resume_projection",
            &format!(
                "{HALTING_SLIDE}\nfn update(_ x: mut u32) {{ x = 1 }}
fn consume() -> ! uses (x: mut u32) {{
    update(mut projected())
    core::panic()
}}"
            ),
            "with (mut counters[key]) { consume() }",
            true,
        ),
        (
            "abort_arg",
            "fn abort(_ x: mut u32) -> ! { core::panic() }",
            "abort(mut counters[key])",
            false,
        ),
        (
            "drop_finish_arg",
            &format!("{FINISH_ON_DROP}\nfn abort(_ x: mut u32) -> ! {{ finish_then_panic() }}"),
            "abort(mut counters[key])",
            true,
        ),
        (
            "drop_finish_effect",
            &format!(
                "{FINISH_ON_DROP}\nfn abort() -> ! uses (x: mut u32) {{ finish_then_panic() }}"
            ),
            "with (mut counters[key]) { abort() }",
            true,
        ),
        (
            "finish_arg",
            "fn finish(_ x: mut u32) -> ! { std::evm::encode_bytes_return_from_calldata(data_ptr: 0, len: 0) }",
            "finish(mut counters[key])",
            true,
        ),
        (
            "take_mut",
            "fn take_mut(_ x: mut u32) { x = 1 }",
            "take_mut(mut counters[key])",
            true,
        ),
        (
            "abort",
            "fn abort() -> ! uses (x: mut u32) { core::panic() }",
            "with (mut counters[key]) { abort() }",
            false,
        ),
        (
            "update",
            "fn update() uses (x: mut u32) { x = 1 }",
            "with (mut counters[key]) { update() }",
            true,
        ),
        (
            "finish",
            "fn finish() -> ! uses (x: mut u32) { std::evm::encode_bytes_return_from_calldata(data_ptr: 0, len: 0) }",
            "with (mut counters[key]) { finish() }",
            true,
        ),
    ] {
        let path = dir.path().join(format!("lane_{name}.fe"));
        let source = format!(
            r#"{common_prefix}
{function}

msg M {{
    #[selector = 1]
    Apply {{ key: u256 }},
}}

pub contract C uses (storage: mut RawStorage) {{
    mut counters: Counters<0>,

    recv M {{
        Apply {{ key }} uses (mut counters) {{
            {call}
        }}
    }}
}}
"#
        );
        fs::write(&path, source).unwrap();
        let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
        let stderr = String::from_utf8_lossy(&check.stderr);
        assert_eq!(check.status.success(), !writes_back, "{name}: {stderr}");
        if writes_back {
            assert_structured_const_assert_diag(&stderr, &[call], Some("lane set forbidden"));
        } else {
            assert!(!stderr.contains("lane set forbidden"), "{name}: {stderr}");
        }
    }

    let unused_borrow_path = dir.path().join("lane_unused_borrow.fe");
    let unused_borrow_source = format!(
        r#"{common_prefix}
msg M {{
    #[selector = 1]
    Ignore {{ key: u256 }} -> u32,
}}

pub contract C uses (storage: mut RawStorage) {{
    mut counters: Counters<0>,

    recv M {{
        Ignore {{ key }} -> u32 uses (mut counters) {{
            let _ = mut counters[key]
            0
        }}
    }}
}}

#[test]
fn unused_mut_lane_borrow_passes() uses (evm: mut Evm) {{
    let c = evm.create2<C>(value: Wei::zero(), args: (), salt: 0)
    let got: u32 = evm.call(addr: c, gas: 300000, value: Wei::zero(), message: M::Ignore {{ key: 0 }})
    assert!(got == 0)
}}
"#
    );
    fs::write(&unused_borrow_path, &unused_borrow_source).unwrap();

    let check = run_fe(
        &["check", "--standalone", "--color", "never"],
        &unused_borrow_path,
    );
    assert!(
        check.status.success(),
        "unused mut lane borrow failed fe check:\n{}",
        String::from_utf8_lossy(&check.stderr)
    );
    let test = run_fe(&["test", "--color", "never"], &unused_borrow_path);
    assert!(
        test.status.success(),
        "unused mut lane borrow failed fe test:\n{}\n{}",
        String::from_utf8_lossy(&test.stdout),
        String::from_utf8_lossy(&test.stderr)
    );
}

#[test]
fn multiple_call_sites_to_same_failing_instantiation_report_each_site() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("multiple_callers.fe");
    let source = r#"
const fn fail(_ n: usize) -> usize {
    assert!(n > 0, "boom")
    n
}

struct Foo<const N: usize> {}

impl<const N: usize> Foo<N> {
    const BAD: usize = fail(N)
}

fn helper<const N: usize>(_ tag: usize) -> usize {
    Foo<N>::BAD + tag
}

fn first_caller() -> usize {
    helper<0>(1)
}

fn second_caller() -> usize {
    let a = helper<0>(2)
    let b = helper<0>(3)
    a + b
}
"#;
    fs::write(&path, source).unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
    assert!(!check.status.success(), "fe check unexpectedly succeeded");
    let check_stderr = String::from_utf8_lossy(&check.stderr);
    assert_structured_const_assert_diag(
        &check_stderr,
        &["helper<0>(1)", "helper<0>(2)", "helper<0>(3)"],
        Some("boom"),
    );
}

#[test]
fn repeated_assignment_drops_report_each_drop_site() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("repeated_drops.fe");
    let source = r#"
use core::mem
use core::ops::Drop

const fn fail(_ n: usize) -> usize {
    assert!(n > 0, "drop boom")
    n
}

struct Foo<const N: usize> {}

impl<const N: usize> Foo<N> {
    const BAD: usize = fail(N)
}

fn helper<const N: usize>() {
    let _ = Foo<N>::BAD
}

struct Token<const N: usize> {
    x: u256,
}

impl<const N: usize> Drop for Token<N> {
    fn drop(own self) {
        helper<N>()
    }
}

fn reassign_and_forget() {
    var t = Token<0> { x: 1 }
    t = Token<0> { x: 2 }
    t = Token<0> { x: 3 }
    mem::forget(t)
}
"#;
    fs::write(&path, source).unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
    assert!(!check.status.success(), "fe check unexpectedly succeeded");
    let check_stderr = String::from_utf8_lossy(&check.stderr);
    assert_structured_const_assert_diag(
        &check_stderr,
        &["t = Token<0> { x: 2 }", "t = Token<0> { x: 3 }"],
        Some("drop boom"),
    );
}

#[test]
fn mutual_recursion_and_shared_chain_report_each_caller_site() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("mutual_recursion.fe");
    let source = r#"
const fn fail(_ n: usize) -> usize {
    assert!(n > 0, "cycle boom")
    n
}

struct Foo<const N: usize> {}

impl<const N: usize> Foo<N> {
    const BAD: usize = fail(N)
}

fn ping<const N: usize>(_ b: bool) -> usize {
    if b { pong<N>(false) } else { 0 }
}

fn pong<const N: usize>(_ b: bool) -> usize {
    if b {
        ping<N>(false)
    } else {
        Foo<N>::BAD
    }
}

fn caller() -> usize {
    let a = ping<0>(true)
    let b = pong<0>(false)
    a + b
}
"#;
    fs::write(&path, source).unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
    assert!(!check.status.success(), "fe check unexpectedly succeeded");
    let check_stderr = String::from_utf8_lossy(&check.stderr);
    assert_structured_const_assert_diag(
        &check_stderr,
        &["ping<0>(true)", "pong<0>(false)"],
        Some("cycle boom"),
    );
}

#[test]
fn uninhabited_enum_variant_drop_with_failing_associated_const_passes_check_and_test() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("uninhabited_variant_drop.fe");
    let source = r#"
use core::ops::Drop

const fn fail(_ n: usize) -> usize {
    assert!(n > 0, "dead variant drop boom")
    n
}

struct Foo<const N: usize> {}

impl<const N: usize> Foo<N> {
    const BAD: usize = fail(N)
}

fn helper<const N: usize>() {
    let _ = Foo<N>::BAD
}

struct Token<const N: usize> {
    x: u256,
}

impl<const N: usize> Drop for Token<N> {
    fn drop(own self) {
        helper<N>()
    }
}

enum E {
    Live,
    Dead(Token<0>, !),
}

fn touch(_ e: own E) {}

#[test]
fn ok() {
    touch(E::Live)
}
"#;
    fs::write(&path, source).unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
    assert!(
        check.status.success(),
        "uninhabited enum variant drop failed fe check:\n{}",
        String::from_utf8_lossy(&check.stderr)
    );
    let test = run_fe(&["test", "--color", "never"], &path);
    assert!(
        test.status.success(),
        "uninhabited enum variant drop failed fe test:\n{}\n{}",
        String::from_utf8_lossy(&test.stdout),
        String::from_utf8_lossy(&test.stderr)
    );
}

#[test]
fn erased_zero_sized_state_index_load_with_failing_const_passes_check_and_test() {
    check_erased_state_index("()", "()", "let _: () = map[key]");
}

#[test]
fn erased_zero_sized_state_index_effect_with_failing_const_passes_check_and_test() {
    check_erased_state_index("()", "()", "with (map[key]) { use_effect() }");
}

#[test]
fn erased_zero_sized_state_index_view_passes_check_and_test() {
    check_erased_state_index("Empty", "Empty {}", "h(map[key])");
}

#[test]
fn non_empty_state_index_view_reports_const_assert() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("state_index_view.fe");
    fs::write(&path, state_index_source("u32", "0", "h(map[key])")).unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
    assert!(!check.status.success(), "fe check unexpectedly succeeded");
    assert_structured_const_assert_diag(
        &String::from_utf8_lossy(&check.stderr),
        &["map[key]"],
        Some("erased index boom"),
    );
}

fn state_index_source(entry: &str, value: &str, statement: &str) -> String {
    r#"
use core::marker::{Pinned, Storage}
use core::ops::{LaneCodec, Location, StateIndex}
use std::evm::{Evm, RawStorage}

const fn fail(_ n: usize) -> usize {
    assert!(n > 0, "erased index boom")
    n
}

struct Foo<const N: usize> {}

impl<const N: usize> Foo<N> {
    const BAD: usize = fail(N)
}

fn helper<const N: usize>() {
    let _ = Foo<N>::BAD
}

struct Empty {}

struct BadCodec<const N: usize> {}

impl<const N: usize> LaneCodec<$entry> for BadCodec<N> {
    const BITS: u256 = 8

    fn get(_ word: u256, offset: u256) -> $entry {
        helper<N>()
        $value
    }

    fn set(_ word: u256, offset: u256, value: own $entry) -> u256 {
        helper<N>()
        word
    }
}

struct UnitMap<const N: usize> {
    root: u256,
}

impl<const N: usize> Pinned for UnitMap<N> {
    type Space = Storage
}

unsafe impl<const N: usize> StateIndex for UnitMap<N> {
    type Key = u256
    type Entry = $entry
    type Lanes = BadCodec<N>

    fn locate(self, _ root: u256, _ key: u256) -> Location {
        helper<N>()
        Location { slot: 0, offset: 0 }
    }
}

fn use_effect() uses (e: ()) {}
fn h(_ x: $entry) {}

msg M {
    #[selector = 1]
    Get { key: u256 } -> u32,
}

pub contract C uses (storage: mut RawStorage) {
    mut map: UnitMap<0>,

    recv M {
        Get { key } -> u32 uses (map) {
            $statement
            42
        }
    }
}

#[test]
fn ok() uses (evm: mut Evm) {
    let c = evm.create2<C>(value: Wei::zero(), args: (), salt: 0)
    let got: u32 = evm.call(addr: c, gas: 300000, value: Wei::zero(), message: M::Get { key: 1 })
    assert!(got == 42)
}
"#
    .replace("$entry", entry)
    .replace("$value", value)
    .replace("$statement", statement)
}

fn check_erased_state_index(entry: &str, value: &str, statement: &str) {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("erased_state_index.fe");
    fs::write(&path, state_index_source(entry, value, statement)).unwrap();

    let check = run_fe(&["check", "--standalone", "--color", "never"], &path);
    assert!(
        check.status.success(),
        "erased state-index {statement} failed fe check:\n{}",
        String::from_utf8_lossy(&check.stderr)
    );
    let test = run_fe(&["test", "--color", "never"], &path);
    assert!(
        test.status.success(),
        "erased state-index {statement} failed fe test:\n{}\n{}",
        String::from_utf8_lossy(&test.stdout),
        String::from_utf8_lossy(&test.stderr)
    );
}

#[test]
fn recv_decoder_slide_requires_remaining_decoders_and_handler_to_return() {
    let dir = tempfile::tempdir().unwrap();
    for (name, handler, width, returns) in [
        ("second_reverts", "()", 0, false),
        ("normal", "()", 0, true),
        ("valid", "()", 1, true),
        ("revert", "core::panic()", 0, false),
        (
            "stop",
            "std::evm::encode_bytes_return_from_calldata(data_ptr: 0, len: 0)",
            0,
            false,
        ),
    ] {
        let path = dir.path().join(format!("{name}.fe"));
        let source = reproducer_source(
            Some("decoder cleanup"),
            r#"
use core::abi::{ByteInput, DecodeView}
use std::abi::Sol
use std::evm::Evm

#[abi]
pub struct Marker { pub flag: bool }

#[view]
pub struct Checked {}

impl<I: ByteInput + Copy> DecodeView<Sol, I> for Marker {
    type View = Checked

    fn decode_view_from_prechecked_head(_ input: I, _ pos: u256, _ len: u256) -> ref Checked {
        let checked = Checked {}
        yield ref checked
        let _ = BoundedWord<WIDTH>::SHIFT
    }
}

msg M {
    #[selector = 1]
    Read { marker: Marker },
}

pub contract C {
    recv M {
        Read { ref marker } { HANDLER }
    }
}

#[test]
fn deploy() uses (evm: mut Evm) {
    let _ = evm.create2<C>(value: Wei::zero(), args: (), salt: 0)
}
"#,
        );
        let source = if name == "second_reverts" {
            source
                .replace(
                    "msg M",
                    r#"
#[abi]
pub struct Second { pub flag: bool }

impl<I: ByteInput + Copy> DecodeView<Sol, I> for Second {
    type View = Checked

    fn decode_view_from_prechecked_head(_ input: I, _ pos: u256, _ len: u256) -> ref Checked {
        core::panic()
        let checked = Checked {}
        yield ref checked
    }
}

msg M"#,
                )
                .replace("marker: Marker", "marker: Marker, second: Second")
                .replace("ref marker }", "ref marker, ref second }")
        } else {
            source
        };
        fs::write(
            &path,
            source
                .replace("HANDLER", handler)
                .replace("WIDTH", &width.to_string()),
        )
        .unwrap();
        // Codegen still lowers unreachable decoder slides when decoding or the handler diverges.
        let commands = if returns {
            &["check", "test"][..]
        } else {
            &["check"][..]
        };
        let fails = returns && width == 0;
        for &command in commands {
            let output = run_fe(&[command, "--color", "never"], &path);
            let diagnostics = String::from_utf8_lossy(&output.stdout).to_string()
                + &String::from_utf8_lossy(&output.stderr);
            assert_eq!(
                output.status.success(),
                !fails,
                "{name} {command}: {diagnostics}"
            );
            if fails {
                assert_structured_const_assert_diag(
                    &diagnostics,
                    &["Read { ref marker }"],
                    Some("decoder cleanup"),
                );
            }
        }
    }
}
