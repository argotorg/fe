use super::*;
use codegen::{SymbolicTestSuite, emit_symbolic_test_suite};
use fe_symbolic::{Outcome, check};

#[derive(Clone)]
pub(super) struct SymbolicTest {
    suite: Arc<SymbolicTestSuite>,
    index: usize,
}

impl fmt::Debug for SymbolicTest {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.suite.tests[self.index].0.fmt(f)
    }
}

pub(super) fn prepare(
    db: &DriverDataBase,
    modules: &[TopLevelMod<'_>],
    suite: &str,
    suite_key: &str,
    filter: Option<&str>,
) -> SuitePreparation {
    match emit_symbolic_test_suite(db, modules, filter) {
        Ok(compiled) => {
            let suite = Arc::new(compiled);
            let single_jobs = (0..suite.tests.len())
                .map(|index| SingleTestJob {
                    suite_key: suite_key.to_owned(),
                    case: CompiledTest::Symbolic(SymbolicTest {
                        suite: Arc::clone(&suite),
                        index,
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
    pub(super) fn run(&self) -> TestOutcome {
        let start = Instant::now();
        let (name, entry) = &self.suite.tests[self.index];
        let error_message = match check(&self.suite.module, *entry) {
            Outcome::Pass => None,
            Outcome::Counterexample { terminal, inputs } => {
                let inputs = inputs
                    .iter()
                    .map(|(name, value)| format!("{name} = {value}"))
                    .collect::<Vec<_>>()
                    .join(", ");
                Some(format!("counterexample ({terminal}): {inputs}"))
            }
            Outcome::Inconclusive(reason) => Some(format!("inconclusive: {reason}")),
        };
        TestOutcome {
            result: TestResult {
                name: name.clone(),
                passed: error_message.is_none(),
                error_message,
            },
            elapsed: start.elapsed(),
            logs: Vec::new(),
            trace: None,
        }
    }
}
