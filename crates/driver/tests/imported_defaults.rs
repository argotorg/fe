use std::fs;

use common::InputDb;
use fe_driver::{DriverDataBase, init_ingot};
use url::Url;

#[test]
fn template_marker_imported_erased_alias_uses_defining_ingot_defaults() {
    const REQUIRE_DROPPABLE: &str = "#![default_bounds(core::marker::Droppable)]";
    const NO_DEFAULT_BOUNDS: &str = "#![default_bounds()]";

    for (dep_header, app_header, outer_bound, should_reject) in [
        (REQUIRE_DROPPABLE, NO_DEFAULT_BOUNDS, "", true),
        (NO_DEFAULT_BOUNDS, REQUIRE_DROPPABLE, ": ?Droppable", false),
    ] {
        let temp = tempfile::tempdir().unwrap();
        let dep = temp.path().join("dep");
        let app = temp.path().join("app");
        fs::create_dir_all(dep.join("src")).unwrap();
        fs::create_dir_all(app.join("src")).unwrap();
        fs::write(
            dep.join("fe.toml"),
            "[ingot]\nname = \"dep\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        fs::write(
            dep.join("src/lib.fe"),
            format!("{dep_header}\npub type Erase<T> = u256\n"),
        )
        .unwrap();
        fs::write(
            app.join("fe.toml"),
            "[ingot]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\ndep = { path = \"../dep\" }\n",
        )
        .unwrap();
        fs::write(
            app.join("src/lib.fe"),
            format!(
                r#"{app_header}
use core::meta::{{Code, Generate, Item, empty}}
use core::reflect::Reflect
use dep::Erase

carry struct Ticket {{}}
type Outer<const N: usize, T{outer_bound}> = u256

struct RunCheck {{}}
impl Generate for RunCheck {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let n: usize = 1
        let _ = Outer<n, Erase<Ticket>>
        empty<Item>()
    }}
}}
pub mod checked with (RunCheck)
"#
            ),
        )
        .unwrap();

        let app_url = Url::from_directory_path(&app).unwrap();
        let mut db = DriverDataBase::default();
        assert!(!init_ingot(&mut db, &app_url));
        let app_lib = db
            .workspace()
            .get(&db, &app_url.join("src/lib.fe").unwrap())
            .expect("app lib");
        let diags = db.run_on_top_mod(db.top_mod(app_lib)).finalize(&db);
        let formatted = db.format_complete_diagnostics(&diags);
        if should_reject {
            // Require an evaluator diagnostic. The written application can also
            // produce a source diagnostic.
            assert!(
                diags.iter().any(|d| d.error_code.to_string() == "8-0090")
                    && formatted.contains("compile-time type application"),
                "{formatted}"
            );
        } else {
            assert!(diags.is_empty(), "{formatted}");
        }
    }
}
