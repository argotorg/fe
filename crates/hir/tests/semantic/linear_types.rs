use fe_hir::analysis::initialize_analysis_pass;
use fe_hir::analysis::semantic::SemanticAccessAnalysisPass;
use fe_hir::test_db::{HirAnalysisTestDb, format_diagnostics};

fn check_source(source: &str) -> String {
    let mut db = HirAnalysisTestDb::default();
    let file = db.new_stand_alone("linear_types.fe".into(), source);
    let (top_mod, _) = db.top_mod(file);
    let mut pass_manager = initialize_analysis_pass();
    pass_manager.add_module_pass("SemanticAccess", Box::new(SemanticAccessAnalysisPass));
    let diags = pass_manager.run_on_module(&db, top_mod);
    format_diagnostics(&db, &diags)
}

fn assert_ok(source: &str) {
    let diags = check_source(source);
    assert!(diags.is_empty(), "expected no diagnostics, got:\n{diags}");
}

fn assert_err_contains(source: &str, needle: &str) {
    let diags = check_source(source);
    assert!(
        diags.contains(needle),
        "expected diagnostic containing `{needle}`, got:\n{diags}"
    );
}

#[test]
fn reply_to_own_self_consumption_across_all_paths() {
    // An owned reply can be returned without disposing of its payload.
    assert_err_contains(
        r#"
pub carry struct ReplyTo<M> { id: u256 }
impl<M> ReplyTo<M> {
    pub fn send(own self, _ payload: own M) -> u256 {
        let ReplyTo { id } = self
        let _ = payload
        id
    }
}
"#,
        "must be consumed",
    );

    assert_ok(
        r#"
pub carry struct ReplyTo<M> {
    id: u256,
}

impl<M> ReplyTo<M> {
    pub fn make(_ id: u256) -> Self {
        Self { id }
    }

    pub fn send(own self, _ payload: own M) -> (u256, M) {
        let ReplyTo { id } = self
        (id, payload)
    }
}

pub fn handle(_ flag: bool) -> (u256, u256) {
    let r = ReplyTo<u256>::make(7)
    if flag {
        r.send(1)
    } else {
        r.send(2)
    }
}
"#,
    );
}

#[test]
fn unused_binding_wildcard_bare_expr_and_overwrite_rejected() {
    let prelude = r#"
pub carry struct Tok { id: u256 }
impl Tok {
    pub fn make(_ id: u256) -> Self { Self { id } }
    pub fn consume(own self) -> u256 {
        let Tok { id } = self
        id
    }
}
"#;

    // Unused binding dropped at scope exit.
    assert_err_contains(
        &format!("{prelude}\npub fn f() {{ let t = Tok::make(1) }}"),
        "must be consumed",
    );

    // Wildcard `let _ = t` does not consume `t`.
    assert_err_contains(
        &format!("{prelude}\npub fn f() {{ let t = Tok::make(1)\n let _ = t }}"),
        "must be consumed",
    );

    // Bare expression discards temporary.
    assert_err_contains(
        &format!("{prelude}\npub fn f() {{ Tok::make(1) }}"),
        "must be consumed",
    );

    // Overwriting a live `var` linear binding discards the previous value.
    assert_err_contains(
        &format!(
            "{prelude}\npub fn f() -> u256 {{ var t = Tok::make(1)\n t = Tok::make(2)\n t.consume() }}"
        ),
        "must be consumed",
    );
}

#[test]
fn error_scope_borrows_and_pop_vs_early_return_leak() {
    let prelude = r#"
pub carry struct ErrorScope { depth: u32 }
impl ErrorScope {
    pub fn push(_ depth: u32) -> Self { Self { depth } }
    pub fn has_error(self) -> bool { self.depth > 0 }
    pub fn pop(own self) -> u32 {
        let ErrorScope { depth } = self
        depth
    }
}
"#;

    assert_ok(&format!(
        "{prelude}\npub fn ok() -> u32 {{ let s = ErrorScope::push(1)\n if s.has_error() {{ s.pop() }} else {{ s.pop() + 1 }} }}"
    ));

    assert_err_contains(
        &format!(
            "{prelude}\npub fn leak(_ bail: bool) -> u32 {{ let s = ErrorScope::push(1)\n if bail {{ return 0 }}\n s.pop() }}"
        ),
        "must be consumed",
    );
}

#[test]
fn byte_sink_chained_writes_and_finish_vs_omitted_finish() {
    let imports = "use core::codec::{ByteSink, ReplyBuffer}\nuse core::ptr::MemSpan";

    assert_ok(&format!(
        r#"{imports}
pub fn complete(_ part: MemSpan) -> usize {{
    var out = ReplyBuffer::new(12)
    if !out.try_append(part) || !out.try_append(part) {{
        out.abort()
        return 0
    }}
    match out.finish() {{
        Result::Ok(bytes) => bytes.len(),
        Result::Err(_) => 0,
    }}
}}
"#
    ));

    assert_err_contains(
        &format!(
            r#"{imports}
pub fn leak(_ part: MemSpan) -> bool {{
    var out = ReplyBuffer::new(4)
    out.try_append(part)
}}
"#
        ),
        "must be consumed",
    );

    assert_err_contains(
        &format!(
            r#"{imports}
pub fn ignore_write() {{
    let pending = ReplyBuffer::new(1).write_byte(7)
}}
"#
        ),
        "must be consumed",
    );

    assert_err_contains(
        &format!(
            r#"{imports}
pub fn reuse() {{
    let out = ReplyBuffer::new(0)
    out.abort()
    out.abort()
}}
"#
        ),
        "move",
    );
}

#[test]
fn branch_join_mismatch_rejected() {
    assert_err_contains(
        r#"
pub carry struct Tok { id: u256 }
impl Tok {
    pub fn make() -> Self { Self { id: 1 } }
    pub fn consume(own self) -> u256 {
        let Tok { id } = self
        id
    }
}

pub fn mismatch(_ cond: bool) -> u256 {
    let t = Tok::make()
    var out: u256 = 0
    if cond {
        out = t.consume()
    }
    out
}
"#,
        "may be unconsumed",
    );
}

#[test]
fn loop_back_edge_and_continue_leaks_vs_single_exit_loop() {
    let prelude = r#"
pub carry struct Tok { id: u256 }
impl Tok {
    pub fn make(_ id: u256) -> Self { Self { id } }
    pub fn consume(own self) -> u256 {
        let Tok { id } = self
        id
    }
}
"#;

    // Single-exit `loop` that consumes `t` right before `break` is valid.
    assert_ok(&format!(
        r#"{prelude}
pub fn single_exit(_ limit: u256) -> u256 {{
    let t = Tok::make(1)
    var i: u256 = 0
    loop {{
        if i >= limit {{
            let out = t.consume()
            return out
        }}
        i += 1
    }}
}}
"#
    ));

    // Inner linear binding leaked across `continue` is rejected.
    assert_err_contains(
        &format!(
            r#"{prelude}
pub fn continue_leak(_ n: u256) -> u256 {{
    var i: u256 = 0
    while i < n {{
        let inner = Tok::make(i)
        i += 1
        if i == 1 {{
            continue
        }}
        let _ = inner.consume()
    }}
    i
}}
"#
        ),
        "must be consumed",
    );

    // Outer linear binding moved only inside a `while` loop that may not enter is rejected.
    assert_err_contains(
        &format!(
            r#"{prelude}
pub fn while_may_skip(_ cond: bool) -> u256 {{
    let t = Tok::make(1)
    var out: u256 = 0
    while cond {{
        out = t.consume()
        break
    }}
    out
}}
"#
        ),
        "may be unconsumed",
    );
}

#[test]
fn fn_once_move_capture_closures_and_fn_fnmut_rejection() {
    let prelude = r#"
use core::functional::{Fn, FnMut, FnOnce}

pub carry struct Tok { id: u256 }
impl Tok {
    pub fn make(_ id: u256) -> Self { Self { id } }
    pub fn consume(own self) -> u256 {
        let Tok { id } = self
        id
    }
}

pub fn run_once<F: ?Droppable + FnOnce() -> u256>(_ f: own F) -> u256 uses F::E {
    f()
}

pub fn run_fn<F: Fn() -> u256>(_ f: F) -> u256 uses F::E {
    f()
}

pub fn run_fn_mut<F: FnMut() -> u256>(_ f: mut F) -> u256 uses F::E {
    f()
}
"#;

    // Single call of a move-capturing closure through `FnOnce` succeeds.
    assert_ok(&format!(
        "{prelude}\npub fn ok() -> u256 {{ let t = Tok::make(9)\n run_once(|| t.consume()) }}"
    ));

    // Direct single call of a local move-capturing closure succeeds.
    assert_ok(&format!(
        "{prelude}\npub fn ok_local() -> u256 {{ let t = Tok::make(9)\n let f = || t.consume()\n f() }}"
    ));

    // Dropping an uncalled linear-capturing closure is rejected.
    assert_err_contains(
        &format!(
            "{prelude}\npub fn uncalled() {{ let t = Tok::make(9)\n let f = || t.consume() }}"
        ),
        "must be consumed",
    );

    // Calling a linear-capturing closure twice is rejected (moved on first call).
    assert_err_contains(
        &format!(
            "{prelude}\npub fn double_call() -> u256 {{ let t = Tok::make(9)\n let f = || t.consume()\n f() + f() }}"
        ),
        "move",
    );

    // Passing a linear-capturing closure to `Fn` or `FnMut` fails trait bounds.
    assert_err_contains(
        &format!(
            "{prelude}\npub fn as_fn() -> u256 {{ let t = Tok::make(9)\n run_fn(|| t.consume()) }}"
        ),
        "Fn",
    );
    assert_err_contains(
        &format!(
            "{prelude}\npub fn as_fn_mut() -> u256 {{ let t = Tok::make(9)\n var f = || t.consume()\n run_fn_mut(mut f) }}"
        ),
        "FnMut",
    );
}

#[test]
fn diverging_panic_arms_allowed_vs_pre_panic_bare_discard_rejected() {
    let prelude = r#"
pub carry struct Tok { id: u256 }
impl Tok {
    pub fn make(_ id: u256) -> Self { Self { id } }
    pub fn consume(own self) -> u256 {
        let Tok { id } = self
        id
    }
}
"#;

    // Diverging `panic()` arm does not need to consume `t`.
    assert_ok(&format!(
        r#"{prelude}
pub fn panic_arm(_ ok: bool) -> u256 {{
    let t = Tok::make(1)
    if ok {{
        t.consume()
    }} else {{
        core::panic()
    }}
}}
"#
    ));

    // Bare expression BEFORE `panic()` is reachable and rejected.
    assert_err_contains(
        &format!("{prelude}\npub fn pre_panic() -> ! {{ Tok::make(1)\n core::panic() }}"),
        "must be consumed",
    );
}

#[test]
fn option_result_mem_replace_vs_unwrap_or_drop_forget() {
    let prelude = r#"
use core::mem::{drop, forget, replace}

pub carry struct Tok { id: u256 }
impl Tok {
    pub fn make(_ id: u256) -> Self { Self { id } }
    pub fn consume(own self) -> u256 {
        let Tok { id } = self
        id
    }
}
"#;

    assert_ok(&format!(
        r#"{prelude}
pub fn use_option_param(_ opt: own Option<Tok>) -> u256 {{
    match opt {{
        Option::Some(t) => t.consume()
        Option::None => 0
    }}
}}
"#
    ));
    assert_ok(&format!(
        r#"{prelude}
pub fn use_result() -> u256 {{
    let res: Result<u256, Tok> = Result::Ok(Tok::make(2))
    res.unwrap().consume()
}}
"#
    ));
    assert_ok(&format!(
        r#"{prelude}
pub fn use_replace() -> u256 {{
    var slot = Tok::make(3)
    let old = replace(mut slot, Tok::make(4))
    old.consume() + slot.consume()
}}
"#
    ));
    assert_ok(&format!(
        r#"{prelude}
pub fn use_option(_ flag: bool) -> u256 {{
    let opt = if flag {{ Option::Some(Tok::make(1)) }} else {{ Option::None }}
    match opt {{
        Option::Some(t) => t.consume()
        Option::None => 0
    }}
}}
"#
    ));

    // `Option::unwrap_or` requires `T: Droppable` and rejects `Tok`.
    assert_err_contains(
        &format!(
            "{prelude}\npub fn bad_unwrap_or() -> u256 {{ Option::Some(Tok::make(1)).unwrap_or(Tok::make(2)).consume() }}"
        ),
        "Droppable",
    );

    // `core::mem::drop` requires `T: Droppable` and rejects `Tok`.
    assert_err_contains(
        &format!("{prelude}\npub fn bad_drop() {{ drop(Tok::make(1)) }}"),
        "Droppable",
    );

    // `core::mem::forget` requires `T: Droppable` and rejects `Tok`.
    assert_err_contains(
        &format!("{prelude}\npub fn bad_forget() {{ forget(Tok::make(1)) }}"),
        "Droppable",
    );

    // The empty variant has no payload. An unknown variant can own a token.
    assert_ok(&format!(
        "{prelude}\npub fn empty() {{ let _o: Option<Tok> = Option::None }}"
    ));
    assert_err_contains(
        &format!("{prelude}\npub fn bad_unknown(_ opt: own Option<Tok>) {{}}"),
        "must be consumed",
    );
}

#[test]
fn coherence_rejects_linear_copy_drop_manual_discard_and_allows_const_fn() {
    // Manual `impl Droppable` is rejected.
    assert_err_contains(
        r#"
use core::marker::Droppable
pub struct S {}
impl Droppable for S {}
"#,
        "compiler",
    );

    // `impl Copy` on a `carry` struct is rejected.
    assert_err_contains(
        r#"
use core::marker::Copy
pub carry struct Tok { id: u256 }
impl Copy for Tok {}
"#,
        "`Tok` doesn't implement `Droppable`",
    );

    // `impl Drop` on a `carry` struct is rejected.
    assert_err_contains(
        r#"
use core::ops::Drop
pub carry struct Tok { id: u256 }
impl Drop for Tok {
    fn drop(own self) { let Tok { id } = self }
}
"#,
        "`Tok` doesn't implement `Droppable`",
    );

    // Pure `const fn` consuming a field-only `carry` token succeeds without `ConstDestructor`.
    assert_ok(
        r#"
pub carry struct ConstTok { v: u256 }
impl ConstTok {
    pub const fn make(_ v: u256) -> Self { Self { v } }
    pub const fn finish(own self) -> u256 {
        let ConstTok { v } = self
        v
    }
}

pub const fn use_const_tok() -> u256 {
    let t = ConstTok::make(42)
    t.finish()
}

const VALUE: u256 = use_const_tok()
static_assert(VALUE == 42)
"#,
    );
}

#[test]
fn field_granular_partial_moves_and_edge_cases() {
    let prelude = r#"
pub carry struct Tok { id: u256 }
impl Tok {
    pub fn make(_ id: u256) -> Self { Self { id } }
    pub fn consume(own self) -> u256 {
        let Tok { id } = self
        id
    }
}

pub struct Wrapper {
    pub tok: Tok,
    pub tag: u256,
}
"#;

    // Moving the linear field out of a non-`carry` wrapper leaves only `Droppable` fields.
    assert_ok(&format!(
        r#"{prelude}
pub fn partial_move_ok() -> u256 {{
    let w = Wrapper {{ tok: Tok::make(5), tag: 9 }}
    let t = w.tok
    t.consume() + w.tag
}}
"#
    ));

    // Leaving the linear field inside a wrapper is rejected.
    assert_err_contains(
        &format!(
            r#"{prelude}
pub fn partial_move_leak() -> u256 {{
    let w = Wrapper {{ tok: Tok::make(5), tag: 9 }}
    w.tag
}}
"#
        ),
        "must be consumed",
    );

    // Empty array `[Tok; 0]` is `Droppable`.
    assert_ok(&format!(
        r#"{prelude}
pub fn empty_array_ok() {{
    let arr: [Tok; 0] = []
    let _ = arr
}}
"#
    ));

    // Dynamic index overwrite `arr[i] = v` on a linear array is rejected.
    assert_err_contains(
        &format!(
            r#"{prelude}
pub fn dynamic_overwrite(_ arr: mut [Tok; 2], _ i: usize) {{
    arr[i] = Tok::make(3)
}}
"#
        ),
        "must be consumed",
    );
}

#[test]
fn associated_output_requires_positive_permission() {
    // Associated type opting out with `: ?Droppable` cannot be dropped in generic code.
    assert_err_contains(
        r#"
pub trait Producer {
    type Out: ?Droppable
    fn make() -> Self::Out
}

pub fn leak<P: Producer>() {
    let x: P::Out = P::make()
}
"#,
        "must be consumed",
    );

    // Under the empty default, even a bare output requires evidence.
    assert_err_contains(
        r#"
pub trait Bare { type Out
    fn make() -> Self::Out
}
pub fn leak<P: Bare>() {
    let x: P::Out = P::make()
}
"#,
        "must be consumed",
    );
    // A required output grants the permission in either policy.
    assert_ok(
        r#"
pub trait DefaultProducer {
    type Out: Droppable
    fn make() -> Self::Out
}

pub fn drop_ok<P: DefaultProducer>() {
    let x: P::Out = P::make()
}
"#,
    );
}

#[test]
fn a_forwarded_ticket_and_a_lost_ticket_exercise_access_analysis() {
    let source = "pub carry struct Ticket {}\npub fn relay<T>(_ x: own T) -> T { x }";
    assert_ok(&format!(
        "{source}\npub fn ok(_ t: own Ticket) -> Ticket {{ relay(t) }}"
    ));
    assert_err_contains(
        &format!("{source}\npub fn leak(_ t: own Ticket) {{}}"),
        "must be consumed",
    );
}
