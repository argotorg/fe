use common::{InputDb, diagnostics::Severity};
use fe_driver::DriverDataBase;
use hir::analysis::{
    initialize_analysis_pass,
    semantic::{SemanticAccessAnalysisPass, collect_blocked_semantic_bodies},
    ty::ty_check::SmirLoweringIssue,
};
use url::Url;

#[test]
fn a_warning_cannot_convert_an_issuers_ticket_by_layout() {
    let mut db = DriverDataBase::default();
    for (input, output) in [
        ("issuer::Ticket", "Plain"),
        ("Plain", "issuer::Ticket"),
        ("issuer::Ticket", "issuer::Ticket"),
        ("Plain", "Plain"),
    ] {
        for closure in [false, true] {
            let exit = r#"var cell: u256 = 1
        return {
            var w = get_mut(mut cell)
            t
        }"#;
            let body = if closure {
                format!("let f = || -> {output} {{ {exit} }}\n    f()")
            } else {
                exit.to_owned()
            };
            let source = format!(
                r#"
mod issuer {{ pub carry struct Ticket {{ id: u256 }} }}
struct Plain {{ id: u256 }}
fn get_mut(_ word: mut u256) -> mut u256 {{ mut word }}
fn convert(_ t: own {input}) -> {output} {{
    {body}
}}
"#
            );
            let name = format!(
                "{}_to_{}_{closure}",
                input.replace("::", "_"),
                output.replace("::", "_")
            );
            let url = Url::parse(&format!("file:///{name}.fe")).unwrap();
            let file = db.workspace().touch(&mut db, url, Some(source.clone()));
            let module = db.top_mod(file);
            let mut passes = initialize_analysis_pass();
            passes.add_module_pass("SemanticAccess", Box::new(SemanticAccessAnalysisPass));
            let diagnostics = db
                .run_on_file_with_pass_manager(module, passes)
                .finalize(&db);
            let actual: Vec<_> = diagnostics
                .iter()
                .map(|d| (d.severity, d.error_code.to_string()))
                .collect();
            let mut expected = vec![(Severity::Warning, "8-0121".to_string())];
            if input != output {
                expected.push((Severity::Error, "8-0013".to_string()));
            }
            assert_eq!(actual.len(), expected.len(), "{source}\n{actual:?}");
            assert!(
                expected.iter().all(|diag| actual.contains(diag)),
                "{source}\n{actual:?}"
            );
            let blocked = collect_blocked_semantic_bodies(&db, module);
            if input == output {
                assert!(blocked.is_empty(), "{source}\n{blocked:?}");
            } else {
                assert!(
                    blocked
                        .iter()
                        .flat_map(|body| body.causes.iter())
                        .any(|cause| matches!(cause, SmirLoweringIssue::InvalidStmt(_))),
                    "{source}\n{blocked:?}"
                );
            }
        }
    }
}
