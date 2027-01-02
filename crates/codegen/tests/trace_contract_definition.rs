use common::InputDb;
use driver::DriverDataBase;
use fe_codegen::{OptLevel, trace};
use trace_facts::{TraceBundle, TraceFact, TraceMetadata, TraceSnapshot};
use url::Url;

/// Traces `source` as a standalone module whose facts are keyed by
/// `input_owner_key`, which need not be the URL of the file.
fn trace_facts(source: &str, file_url: &Url, input_owner_key: &str) -> Vec<TraceFact> {
    let mut db = DriverDataBase::default();
    db.workspace()
        .touch(&mut db, file_url.clone(), Some(source.to_string()));
    let file = db.workspace().get(&db, file_url).unwrap();
    trace::emit_observable_module_trace_facts(
        &db,
        trace::ObservableModuleTraceInput {
            top_mod: db.top_mod(file),
            input_owner_key,
            source_uri: file_url.as_str(),
            source_display_name: "definition.fe",
            source_text: source,
            opt_level: OptLevel::O1,
            contract: None,
        },
    )
    .expect("the module should compile")
}

fn validated(facts: Vec<TraceFact>) -> TraceSnapshot {
    let metadata = TraceMetadata::compiler_emitted(
        "test",
        "evm/sonatina",
        vec!["trace-contract-definition".to_string()],
        "definition.fe",
        vec![],
    );
    TraceSnapshot::new(TraceBundle::new(metadata, facts))
        .expect("the trace should pass the trace validator")
}

/// A contract without a body has no HIR expression or statement span, so its
/// declaration range is the only fact that refers to its source file by the
/// file's own URL. The owner key of the input differs from that URL.
#[test]
fn contract_definition_range_brings_its_source_file_facts() {
    let source = "pub contract Empty {}\n";
    let file_url = Url::parse("file:///definition/empty.fe").unwrap();
    let snapshot = validated(trace_facts(source, &file_url, "demo"));

    let definition_file = snapshot
        .facts()
        .iter()
        .find_map(|fact| match fact {
            TraceFact::SourceSpan(span) if span.origin.kind() == "bytecode.contract" => {
                assert_eq!(
                    (span.start_byte, span.end_byte),
                    (0, source.trim_end().len() as u32)
                );
                Some(span.file.clone())
            }
            _ => None,
        })
        .expect("the contract has a declaration range");
    let recorded = snapshot
        .facts()
        .iter()
        .find_map(|fact| match fact {
            TraceFact::SourceFile(file) if file.file_key == definition_file => Some(file),
            _ => None,
        })
        .expect("the file of the declaration range has a source file fact");
    assert_eq!(recorded.contents.as_deref(), Some(source));
    assert_eq!(recorded.uri, file_url.as_str());
}
