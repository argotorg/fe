//! Integration tests for `ingots/structure` `Target::Gpu` checking and
//! `ByRepr` negative controls.

use std::{fs, path::PathBuf, process::Command};

use tempfile::tempdir;

fn repo_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .parent()
        .unwrap()
        .to_path_buf()
}

fn relative_path(from: &std::path::Path, to: &std::path::Path) -> PathBuf {
    let from = from.canonicalize().unwrap();
    let to = to.canonicalize().unwrap();
    let from_parts: Vec<_> = from.components().collect();
    let to_parts: Vec<_> = to.components().collect();
    let common = from_parts
        .iter()
        .zip(to_parts.iter())
        .take_while(|(a, b)| a == b)
        .count();
    let mut rel = PathBuf::new();
    for _ in common..from_parts.len() {
        rel.push("..");
    }
    for part in &to_parts[common..] {
        rel.push(part.as_os_str());
    }
    rel
}

fn check_ingot_source(name: &str, src: &str) -> (bool, String) {
    let temp = tempdir().unwrap();
    let structure_path = repo_root().join("ingots").join("structure");
    let rel_structure = relative_path(temp.path(), &structure_path);
    fs::write(
        temp.path().join("fe.toml"),
        format!(
            "[ingot]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n[dependencies]\nstructure = {{ path = \"{}\" }}\n",
            rel_structure.display()
        ),
    )
    .unwrap();
    fs::create_dir_all(temp.path().join("src")).unwrap();
    fs::write(temp.path().join("src").join("lib.fe"), src).unwrap();

    let out = Command::new(env!("CARGO_BIN_EXE_fe"))
        .args(["check", "--backend", "native"])
        .arg(temp.path())
        .output()
        .unwrap();
    let combined = format!(
        "{}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    (out.status.success(), combined)
}

#[test]
fn byrepr_negative_controls() {
    let prelude = r#"
use core::Functor
use structure::{
    ByRepr, Comp, Container, F17, Fft, Index, LScan, MapUnder, NttField, Pair,
    Repeat, Shape, Transpose, Zip, inverse,
}
"#;

    // 1. Default sentinel `NoOut` must never silently select an FFT output.
    let no_out = format!(
        "{prelude}
pub struct Duo<A> {{ pub a: A, pub b: A }}
impl Shape for Duo with (ByRepr)
impl Index for Duo with (ByRepr)
impl Functor for Duo with (ByRepr)
impl MapUnder for Duo with (ByRepr)
impl Zip for Duo with (ByRepr)
impl Repeat for Duo with (ByRepr)
impl Transpose for Duo with (ByRepr)
impl LScan for Duo with (ByRepr)
impl Container for Duo with (ByRepr)
impl Fft for Duo with (ByRepr)
"
    );
    let (ok, diag) = check_ingot_source("neg_no_out", &no_out);
    assert!(!ok, "expected missing explicit O on Fft to fail");
    assert!(
        diag.contains("explicit output container"),
        "expected explicit-output diagnostic, got:\n{diag}"
    );

    // 2. `Mixed` (`Prod<Pair, Par1>`) has no `Fft` instance (`6-0003`).
    let mixed_fft = format!(
        "{prelude}
pub struct Mixed<A> {{ pub pair: Pair<A>, pub extra: A }}
impl Shape for Mixed with (ByRepr)
impl Index for Mixed with (ByRepr)
impl Functor for Mixed with (ByRepr)
impl MapUnder for Mixed with (ByRepr)
impl Zip for Mixed with (ByRepr)
impl Repeat for Mixed with (ByRepr)
impl Transpose for Mixed with (ByRepr)
impl LScan for Mixed with (ByRepr)
impl Container for Mixed with (ByRepr)
impl Fft for Mixed with (ByRepr<Mixed>)
"
    );
    let (ok, diag) = check_ingot_source("neg_mixed_fft", &mixed_fft);
    assert!(!ok, "expected Mixed Fft to fail");
    assert!(
        diag.contains("6-0003"),
        "expected missing Fft instance 6-0003 for Mixed, got:\n{diag}"
    );

    // 3. Wrong `Oct` association (`Comp<Pair, Comp<Pair, Pair>>` instead of `Comp<Comp<Pair, Pair>, Pair>`).
    let wrong_oct = format!(
        "{prelude}
pub struct Oct<A> {{ pub inner: Pair<Pair<Pair<A>>> }}
impl Shape for Oct with (ByRepr)
impl Index for Oct with (ByRepr)
impl Functor for Oct with (ByRepr)
impl MapUnder for Oct with (ByRepr)
impl Zip for Oct with (ByRepr)
impl Repeat for Oct with (ByRepr)
impl Transpose for Oct with (ByRepr)
impl LScan for Oct with (ByRepr)
impl Container for Oct with (ByRepr)
impl Fft for Oct with (ByRepr<Oct>)
"
    );
    let (ok, diag) = check_ingot_source("neg_wrong_oct", &wrong_oct);
    assert!(!ok, "expected wrong Oct output association to fail");
    assert!(
        diag.contains("6-0003"),
        "expected trait bound failure 6-0003 for wrong Oct output, got:\n{diag}"
    );

    // 4. Duplicate `Fft` impls on the same container (`5-0001`).
    let dup_out = format!(
        "{prelude}
pub struct Duo<A> {{ pub a: A, pub b: A }}
pub struct Twin<A> {{ pub left: A, pub right: A }}
impl Shape for Duo with (ByRepr)
impl Index for Duo with (ByRepr)
impl Functor for Duo with (ByRepr)
impl MapUnder for Duo with (ByRepr)
impl Zip for Duo with (ByRepr)
impl Repeat for Duo with (ByRepr)
impl Transpose for Duo with (ByRepr)
impl LScan for Duo with (ByRepr)
impl Container for Duo with (ByRepr)
impl Shape for Twin with (ByRepr)
impl Index for Twin with (ByRepr)
impl Functor for Twin with (ByRepr)
impl MapUnder for Twin with (ByRepr)
impl Zip for Twin with (ByRepr)
impl Repeat for Twin with (ByRepr)
impl Transpose for Twin with (ByRepr)
impl LScan for Twin with (ByRepr)
impl Container for Twin with (ByRepr)
impl Fft for Duo with (ByRepr<Duo>)
impl Fft for Duo with (ByRepr<Twin>)
"
    );
    let (ok, diag) = check_ingot_source("neg_dup_out", &dup_out);
    assert!(!ok, "expected duplicate Fft impls to fail");
    assert!(
        diag.contains("5-0001"),
        "expected overlap diagnostic 5-0001, got:\n{diag}"
    );

    // 5. Wrong inverse when `Twin` maps to itself instead of `Duo`.
    let wrong_inv = format!(
        "{prelude}
pub struct Duo<A> {{ pub a: A, pub b: A }}
pub struct Twin<A> {{ pub left: A, pub right: A }}
impl Shape for Duo with (ByRepr)
impl Index for Duo with (ByRepr)
impl Functor for Duo with (ByRepr)
impl MapUnder for Duo with (ByRepr)
impl Zip for Duo with (ByRepr)
impl Repeat for Duo with (ByRepr)
impl Transpose for Duo with (ByRepr)
impl LScan for Duo with (ByRepr)
impl Container for Duo with (ByRepr)
impl Shape for Twin with (ByRepr)
impl Index for Twin with (ByRepr)
impl Functor for Twin with (ByRepr)
impl MapUnder for Twin with (ByRepr)
impl Zip for Twin with (ByRepr)
impl Repeat for Twin with (ByRepr)
impl Transpose for Twin with (ByRepr)
impl LScan for Twin with (ByRepr)
impl Container for Twin with (ByRepr)
impl Fft for Duo with (ByRepr<Twin>)
impl Fft for Twin with (ByRepr<Twin>)

pub fn bad(_ x: own Duo<F17>) -> Duo<F17> {{
    let w = F17::primitive_root(2)
    let y = Duo::fft<F17>(x, w)
    inverse<Duo, F17>(y, w)
}}
"
    );
    let (ok, diag) = check_ingot_source("neg_wrong_inv", &wrong_inv);
    assert!(!ok, "expected wrong inverse return type to fail");
    assert!(
        diag.contains("8-0000"),
        "expected type mismatch 8-0000 on wrong inverse, got:\n{diag}"
    );

    // 6. Shape refusals: `Box1` (unsupported head), `Loop` (recursive), `Empty` (empty struct).
    let box1 = format!(
        "{prelude}
pub struct ExtBox<A> {{ pub v: A }}
pub struct Box1<A> {{ pub inner: ExtBox<A> }}
impl Shape for Box1 with (ByRepr)
"
    );
    let (ok, diag) = check_ingot_source("neg_box1", &box1);
    assert!(
        !ok && diag.contains("unsupported container field shape"),
        "got:\n{diag}"
    );

    let loop_src = format!(
        "{prelude}
pub struct Loop<A> {{ pub next: Loop<A> }}
impl Shape for Loop with (ByRepr)
"
    );
    let (ok, diag) = check_ingot_source("neg_loop", &loop_src);
    assert!(
        !ok && diag.contains("recursive container shapes"),
        "got:\n{diag}"
    );

    let empty_src = format!(
        "{prelude}
pub struct Empty<A> {{}}
impl Shape for Empty with (ByRepr)
"
    );
    let (ok, diag) = check_ingot_source("neg_empty", &empty_src);
    assert!(!ok && diag.contains("empty containers"), "got:\n{diag}");

    // 7. Private output field cannot be constructed from another module via `ByRepr<O>`.
    let private_out = format!(
        "{prelude}
mod hidden {{
    use core::Functor
    use structure::{{ByRepr, Container, Index, LScan, MapUnder, Repeat, Shape, Transpose, Zip}}
    pub struct SecretTwin<A> {{
        left: A,
        right: A,
    }}
    impl Shape for SecretTwin with (ByRepr)
    impl Index for SecretTwin with (ByRepr)
    impl Functor for SecretTwin with (ByRepr)
    impl MapUnder for SecretTwin with (ByRepr)
    impl Zip for SecretTwin with (ByRepr)
    impl Repeat for SecretTwin with (ByRepr)
    impl Transpose for SecretTwin with (ByRepr)
    impl LScan for SecretTwin with (ByRepr)
    impl Container for SecretTwin with (ByRepr)
}}
pub struct Duo<A> {{ pub a: A, pub b: A }}
impl Shape for Duo with (ByRepr)
impl Index for Duo with (ByRepr)
impl Functor for Duo with (ByRepr)
impl MapUnder for Duo with (ByRepr)
impl Zip for Duo with (ByRepr)
impl Repeat for Duo with (ByRepr)
impl Transpose for Duo with (ByRepr)
impl LScan for Duo with (ByRepr)
impl Container for Duo with (ByRepr)
impl Fft for Duo with (ByRepr<hidden::SecretTwin>)
"
    );
    let (ok, diag) = check_ingot_source("neg_private_out", &private_out);
    assert!(
        !ok && diag.contains("ByRepr requires all fields to be accessible"),
        "expected inaccessible-field diagnostic for private output container, got:\n{diag}"
    );

    // 8. Mixed-visibility container (`HalfSecret<A> { pub a: A, b: A }`) must fail
    //    on `Shape`, `Index`, and `ByRepr<HalfSecret>` instead of silently dropping `b`.
    let half_secret_shape = format!(
        "{prelude}
mod hidden {{
    pub struct HalfSecret<A> {{
        pub a: A,
        b: A,
    }}
}}
impl Shape for hidden::HalfSecret with (ByRepr)
"
    );
    let (ok, diag) = check_ingot_source("neg_half_secret_shape", &half_secret_shape);
    assert!(
        !ok && diag.contains("ByRepr requires all fields to be accessible"),
        "expected inaccessible-field diagnostic for HalfSecret Shape, got:\n{diag}"
    );

    let half_secret_index = format!(
        "{prelude}
mod hidden {{
    pub struct HalfSecret<A> {{
        pub a: A,
        b: A,
    }}
}}
impl Index for hidden::HalfSecret with (ByRepr)
"
    );
    let (ok, diag) = check_ingot_source("neg_half_secret_index", &half_secret_index);
    assert!(
        !ok && diag.contains("ByRepr requires all fields to be accessible"),
        "expected inaccessible-field diagnostic for HalfSecret Index, got:\n{diag}"
    );

    let half_secret_fft = format!(
        "{prelude}
mod hidden {{
    use core::Functor
    use structure::{{ByRepr, Container, Index, LScan, MapUnder, Repeat, Shape, Transpose, Zip}}
    pub struct HalfSecret<A> {{
        pub a: A,
        b: A,
    }}
    impl Shape for HalfSecret with (ByRepr)
    impl Index for HalfSecret with (ByRepr)
    impl Functor for HalfSecret with (ByRepr)
    impl MapUnder for HalfSecret with (ByRepr)
    impl Zip for HalfSecret with (ByRepr)
    impl Repeat for HalfSecret with (ByRepr)
    impl Transpose for HalfSecret with (ByRepr)
    impl LScan for HalfSecret with (ByRepr)
    impl Container for HalfSecret with (ByRepr)
}}
pub struct Duo<A> {{ pub a: A, pub b: A }}
impl Shape for Duo with (ByRepr)
impl Index for Duo with (ByRepr)
impl Functor for Duo with (ByRepr)
impl MapUnder for Duo with (ByRepr)
impl Zip for Duo with (ByRepr)
impl Repeat for Duo with (ByRepr)
impl Transpose for Duo with (ByRepr)
impl LScan for Duo with (ByRepr)
impl Container for Duo with (ByRepr)
impl Fft for Duo with (ByRepr<hidden::HalfSecret>)
"
    );
    let (ok, diag) = check_ingot_source("neg_half_secret_fft", &half_secret_fft);
    assert!(
        !ok && diag.contains("ByRepr requires all fields to be accessible"),
        "expected inaccessible-field diagnostic for ByRepr<HalfSecret>, got:\n{diag}"
    );

    // 9. Non-unary provider type arguments (ground struct, applied struct, multi-param
    //    struct) must NOT receive `request_scope` private-field delegation when the
    //    provider lives in a sibling module without access to the private fields.
    let provider_arg_no_delegation = r#"
mod prov {
    use core::derive::Derive
    use core::meta::{Code, Item}
    use core::reflect::{Reflect, field_count}

    pub trait Probe {
        const COUNT: usize
    }

    pub struct Spy<T> {}

    impl<T> Derive<trait Probe> for Spy<T> {
        fn derive(_ subject: Type) -> Code<Item> uses (Reflect) {
            let n = field_count(T)
            quote {
                const COUNT: usize = ${n}
            }
        }
    }
}

mod secrets {
    use super::prov::{Probe, Spy}

    pub struct PubItem {
        pub x: u8,
    }

    pub struct PubItem2 {
        pub x: u8,
    }

    pub struct PubItem3 {
        pub x: u8,
    }

    pub struct LocalSecret {
        hidden: u8,
    }

    pub struct LocalApplied<A> {
        hidden: A,
    }

    pub struct LocalPair<A, B> {
        a: A,
        b: B,
    }

    impl Probe for PubItem with (Spy<LocalSecret>)
    impl Probe for PubItem2 with (Spy<LocalApplied<u8>>)
    impl Probe for PubItem3 with (Spy<LocalPair<u8, u16>>)

    pub fn check_counts() -> [u8; 0] {
        // Sibling provider `prov::Spy` must see 0 visible fields for all three
        // because none of them is an unapplied unary constructor.
        [0; PubItem::COUNT + PubItem2::COUNT + PubItem3::COUNT]
    }
}
"#;
    let (ok, diag) = check_ingot_source("neg_provider_arg_delegation", provider_arg_no_delegation);
    assert!(
        ok,
        "expected provider-arg visibility isolation test to prove COUNT == 0:\n{diag}"
    );
}
