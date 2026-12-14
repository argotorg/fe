use super::*;
use codegen::{SymbolicCall, SymbolicSite};
use codegen::{SymbolicTestSuite, emit_symbolic_test_suite};
use fe_symbolic::{Outcome, Replay, Trace, check};
use num_bigint::{BigInt, BigUint};

#[derive(Clone)]
pub(super) struct SymbolicTest {
    suite: Arc<SymbolicTestSuite>,
    index: usize,
    replay_target: String,
}

impl fmt::Debug for SymbolicTest {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.suite.tests[self.index].0.fmt(f)
    }
}

/// Render the original workspace selection so replay resolves the same dependencies.
pub(super) fn replay_target(
    db: &DriverDataBase,
    path: &camino::Utf8Path,
    workspace: Option<(&Url, &Url)>,
) -> String {
    if let Some((root, ingot)) = workspace
        && let Ok(root_path) = root.to_file_path()
        && let Some(root_path) = root_path.to_str()
        && let Some(member) = db
            .dependency_graph()
            .workspace_member_records(db, root)
            .into_iter()
            .find(|member| member.url == *ingot)
    {
        return format!(
            "--ingot {} -- {}",
            shell_quote(&member.name),
            shell_quote(root_path)
        );
    }
    format!("-- {}", shell_quote(path.as_str()))
}

pub(super) fn prepare(
    db: &DriverDataBase,
    modules: &[TopLevelMod<'_>],
    suite: &str,
    suite_key: &str,
    replay_target: String,
    filter: Option<&str>,
    exact: bool,
) -> SuitePreparation {
    match emit_symbolic_test_suite(db, modules, filter, exact) {
        Ok(compiled) if exact && compiled.tests.len() > 1 => SuitePreparation {
            results: suite_error_result(
                suite,
                "selection",
                "ambiguous test name; use the qualified name".into(),
            ),
            single_jobs: Vec::new(),
        },
        Ok(compiled) => {
            let suite = Arc::new(compiled);
            let single_jobs = (0..suite.tests.len())
                .map(|index| SingleTestJob {
                    suite_key: suite_key.to_owned(),
                    case: CompiledTest::Symbolic(SymbolicTest {
                        suite: Arc::clone(&suite),
                        index,
                        replay_target: replay_target.clone(),
                    }),
                    evm_trace: None,
                })
                .collect();
            SuitePreparation {
                results: Vec::new(),
                single_jobs,
            }
        }
        Err(err) => SuitePreparation {
            results: suite_error_result(suite, "codegen", err.to_string()),
            single_jobs: Vec::new(),
        },
    }
}

impl SymbolicTest {
    fn calls<'a>(
        &'a self,
        trace: &'a Trace,
    ) -> impl DoubleEndedIterator<Item = (&'a SymbolicCall, &'a SymbolicSite)> {
        trace.windows(2).filter_map(|pair| {
            Some((
                self.suite.calls.get(&pair[1].0)?,
                self.suite.sites.get(&pair[0])?.as_ref(),
            ))
        })
    }

    fn location(&self, trace: &Trace) -> Option<&SymbolicSite> {
        trace
            .iter()
            .rev()
            .find_map(|inst| self.suite.sites.get(inst).map(AsRef::as_ref))
    }

    pub(super) fn run(&self, replay: Option<&Replay>) -> TestOutcome {
        let start = Instant::now();
        let (name, entry) = &self.suite.tests[self.index];
        let outcome = check(&self.suite.module, *entry, replay);
        let (status, error_message) = match outcome {
            Outcome::Pass => (
                if replay.is_some() {
                    TestStatus::ReplayPass
                } else {
                    TestStatus::Pass
                },
                None,
            ),
            Outcome::Counterexample {
                terminal,
                inputs,
                draws,
                site,
            } => {
                let raw = inputs
                    .iter()
                    .map(|(n, v)| format!("{n} = {v}"))
                    .collect::<Vec<_>>()
                    .join(", ");
                let mut message = format!("counterexample ({terminal}): {raw}");
                let assertion = self
                    .calls(&site)
                    .rev()
                    .find(|(c, _)| matches!(c, SymbolicCall::Assert))
                    .map(|(_, s)| s);
                if let Some(s) = assertion.or_else(|| self.location(&site)) {
                    let _ = write!(
                        message,
                        "\n    {}:{}:{}  {}",
                        s.file, s.line, s.column, s.expression
                    );
                }
                for ((input, word), draw) in inputs.iter().zip(&draws) {
                    if let Some((ty, s)) = self.calls(draw).rev().find_map(|(c, s)| match c {
                        SymbolicCall::Draw(ty) => Some((ty, s)),
                        _ => None,
                    }) {
                        let label = s.binding.as_ref().unwrap_or(input);
                        let _ = write!(
                            message,
                            "\n    {label}: {ty} = {}  ({}:{}:{})",
                            display_word(word, ty),
                            s.file,
                            s.line,
                            s.column
                        );
                    }
                }
                let words = inputs
                    .iter()
                    .map(|(_, w)| w.as_str())
                    .collect::<Vec<_>>()
                    .join(",");
                let _ = write!(
                    message,
                    "\n    replay: fe test --engine symbolic --filter {} --replay {} {}",
                    shell_quote(name),
                    shell_quote(&words),
                    self.replay_target
                );
                (TestStatus::Fail, Some(message))
            }
            Outcome::Inconclusive { reason, site } => {
                let status = if reason.starts_with("unsupported ") {
                    TestStatus::Unsupported
                } else {
                    TestStatus::Unproven
                };
                let mut message = reason;
                if let Some(s) = self.location(&site) {
                    let _ = write!(
                        message,
                        "\n    {}:{}:{}  {}",
                        s.file, s.line, s.column, s.expression
                    );
                }
                (status, Some(message))
            }
        };
        TestOutcome {
            result: TestResult {
                name: name.clone(),
                status,
                error_message,
            },
            elapsed: start.elapsed(),
            logs: Vec::new(),
            trace: None,
        }
    }
}

fn shell_quote(value: &str) -> String {
    format!("'{}'", value.replace('\'', "'\\''"))
}

fn display_word(word: &str, ty: &str) -> String {
    let Some(value) = word
        .strip_prefix("0x")
        .and_then(|hex| BigUint::parse_bytes(hex.as_bytes(), 16))
    else {
        return word.to_owned();
    };
    if ty == "bool" {
        return (value != BigUint::from(0u8)).to_string();
    }
    if let Some(width) = ty.strip_prefix('i').and_then(|width| {
        if width == "size" {
            Some(256)
        } else {
            width.parse::<usize>().ok()
        }
    }) && width > 0
        && width <= 256
        && value.bit((width - 1) as u64)
    {
        return (BigInt::from(value) - (BigInt::from(1) << width)).to_string();
    }
    value.to_string()
}
