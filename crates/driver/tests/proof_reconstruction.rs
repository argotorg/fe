//! A generic assumption can terminate a chain of implementation obligations.

use common::InputDb;
use fe_driver::DriverDataBase;
use url::Url;

#[test]
fn a_bound_can_end_a_recursive_proof() {
    let src = include_str!("fixtures/proof_reconstruction.fe");
    let mut db = DriverDataBase::default();
    let url = Url::parse("file:///proof_reconstruction.fe").unwrap();
    let file = db.workspace().touch(&mut db, url, Some(src.to_owned()));
    let module = db.top_mod(file);
    let diagnostics = db.run_on_top_mod(module);
    assert!(
        !diagnostics.has_errors(&db),
        "{}",
        diagnostics.format_diags(&db)
    );
    let diagnostics = db.mir_diagnostics_for_top_mod(module);
    assert!(
        diagnostics.is_empty(),
        "{}",
        db.format_complete_diagnostics(&diagnostics)
    );
}
