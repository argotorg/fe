#[cfg(unix)]
use std::os::unix::fs::symlink;
use std::{
    fs,
    time::{Duration, Instant},
};

use camino::Utf8PathBuf;
use common::{InputDb, compilation::Target, diagnostics::CompleteDiagnostic};
use fe_driver::{
    DriverDataBase,
    artifact::{
        Artifact, MaterializeOutcome, materialize_artifact, produce_const_artifact,
        produce_const_artifact_with_steps,
    },
};
use hir::{
    analysis::diagnostics::DiagnosticVoucher, core::generation::ingot_generation_diagnostics,
    hir_def::HirIngot,
};
use salsa::Setter;
use tempfile::tempdir;
use url::Url;

const LEAN_LIB_FE: &str = r#"
use core::marker::Copy
use core::meta::{DiagSite, Ident, fail, fail_range, ident_byte_at, ident_len}
use core::num::IntDowncast
use core::reflect::{
    Reflect,
    TypeKind,
    all_fields_visible,
    app_arg_count,
    arity,
    field,
    field_count,
    field_name,
    field_ty,
    is_record_variant,
    is_tuple_variant,
    is_unit_variant,
    kind_of,
    type_eq,
    type_name,
    variant,
    variant_count,
    variant_field,
    variant_field_count,
    variant_name,
}

fn is_ascii_alnum(_ b: u8) -> bool {
    (b >= 48 && b <= 57) || (b >= 65 && b <= 90) || (b >= 97 && b <= 122)
}

fn hex_upper(_ nibble: u8) -> u8 {
    if nibble < 10 { 48 + nibble } else { 65 + (nibble - 10) }
}

fn write_decimal<const M: usize>(_ buf: mut [u8; M], _ pos: mut usize, _ value: usize) {
    if value == 0 {
        buf[pos] = 48
        pos += 1
        return
    }
    var tmp: [u8; 20] = [0; 20]
    var n: usize = 0
    var v = value
    while v > 0 {
        tmp[n] = (48 + (v % 10)).downcast_truncate()
        v = v / 10
        n += 1
    }
    while n > 0 {
        n -= 1
        buf[pos] = tmp[n]
        pos += 1
    }
}

fn fail_capacity(_ at: DiagSite, _ required: usize, _ available: usize) -> ! {
    var out: [u8; 128] = [0; 128]
    var pos: usize = 0
    let p0: [u8; 27] = "lean buffer overflow: need "
    for i in 0 .. 27 {
        out[pos] = p0[i]
        pos += 1
    }
    write_decimal(mut out, mut pos, required)
    let p1: [u8; 13] = " bytes, have "
    for i in 0 .. 13 {
        out[pos] = p1[i]
        pos += 1
    }
    write_decimal(mut out, mut pos, available)
    fail_range(at, out, 0, pos)
}

/// Fixed-capacity byte writer for a closed set of unique nominal declarations
/// (module-qualified declaration identity arrives separately). On overflow,
/// diagnostics report the minimum capacity required for the failing append (not
/// the entire remaining output).
pub struct LeanWriter<const N: usize> {
    buf: [u8; N],
    len: usize,
}

impl<const N: usize> Copy for LeanWriter<N> {}

impl<const N: usize> LeanWriter<N> {
    pub fn new() -> Self {
        Self { buf: [0; N], len: 0 }
    }

    pub fn push_byte(mut self, _ b: u8, _ at: DiagSite) {
        if self.len >= N {
            fail_capacity(at, self.len + 1, N)
        }
        self.buf[self.len] = b
        self.len += 1
    }

    pub fn push_bytes<const K: usize>(mut self, _ bytes: [u8; K], _ at: DiagSite) {
        if K > N - self.len {
            fail_capacity(at, self.len + K, N)
        }
        for i in 0 .. K {
            self.buf[self.len] = bytes[i]
            self.len += 1
        }
    }

    pub fn push_ident(mut self, _ id: Ident, _ at: DiagSite) {
        self.push_bytes("fe_", at)
        let n = ident_len(id)
        for i in 0 .. n {
            let b = ident_byte_at(id, i)
            if is_ascii_alnum(b) {
                self.push_byte(b, at)
            } else {
                self.push_byte(95, at)
                self.push_byte(hex_upper(b >> 4), at)
                self.push_byte(hex_upper(b & 15), at)
            }
        }
    }

    pub fn finish(self) -> (usize, [u8; N]) {
        (self.len, self.buf)
    }
}

pub enum LeanTy {
    Bool,
    UInt32,
    Named(Type),
}

impl Copy for LeanTy {}

fn reject_generic(_ t: Type, _ at: DiagSite) uses (Reflect) {
    if arity(t) != 0 || app_arg_count(t) != 0 {
        fail(at, "generic types require monomorphic specialization before Lean export")
    }
}

pub fn classify_ty(_ t: Type, _ at: DiagSite) -> LeanTy uses (Reflect) {
    if type_eq(t, bool) {
        LeanTy::Bool
    } else if type_eq(t, u32) {
        LeanTy::UInt32
    } else {
        let k = kind_of(t)
        if k == TypeKind::Struct || k == TypeKind::Enum {
            reject_generic(t, at)
            LeanTy::Named(t)
        } else {
            fail(at, "unsupported type for Lean export")
        }
    }
}

fn emit_ty<const N: usize>(_ w: mut LeanWriter<N>, _ ty: LeanTy, _ at: DiagSite) uses (Reflect) {
    match ty {
        LeanTy::Bool => w.push_bytes("Bool", at),
        LeanTy::UInt32 => w.push_bytes("UInt32", at),
        LeanTy::Named(t) => w.push_ident(type_name(t), at),
    }
}

pub fn emit_struct_decl<const N: usize>(_ w: mut LeanWriter<N>, _ t: Type) uses (Reflect) {
    let site = DiagSite::Type(t)
    if kind_of(t) != TypeKind::Struct {
        fail(site, "expected a struct type for Lean declaration")
    }
    reject_generic(t, site)
    if !all_fields_visible(t) {
        fail(site, "cannot export struct with hidden fields to Lean")
    }
    w.push_bytes("structure ", site)
    w.push_ident(type_name(t), site)
    w.push_bytes(" where\n", site)
    let count = field_count(t)
    for i in 0 .. count {
        let f = field(t, i)
        let fsite = DiagSite::Field(f)
        let fty = classify_ty(field_ty(f), fsite)
        w.push_bytes("  ", fsite)
        w.push_ident(field_name(f), fsite)
        w.push_bytes(" : ", fsite)
        emit_ty(mut w, fty, fsite)
        w.push_byte(10, fsite)
    }
    w.push_bytes("  deriving Repr, BEq\n", site)
}

pub fn emit_enum_decl<const N: usize>(_ w: mut LeanWriter<N>, _ t: Type) uses (Reflect) {
    let site = DiagSite::Type(t)
    if kind_of(t) != TypeKind::Enum {
        fail(site, "expected an enum type for Lean declaration")
    }
    reject_generic(t, site)
    w.push_bytes("inductive ", site)
    w.push_ident(type_name(t), site)
    w.push_bytes(" where\n", site)
    let count = variant_count(t)
    for i in 0 .. count {
        let v = variant(t, i)
        let vsite = DiagSite::Variant(v)
        w.push_bytes("  | ", vsite)
        w.push_ident(variant_name(v), vsite)
        if is_unit_variant(v) {
            w.push_byte(10, vsite)
        } else if is_tuple_variant(v) {
            let fcount = variant_field_count(v)
            for j in 0 .. fcount {
                let f = variant_field(v, j)
                let fsite = DiagSite::Field(f)
                let fty = classify_ty(field_ty(f), fsite)
                var pos_buf: [u8; 24] = [0; 24]
                var pos_len: usize = 0
                pos_buf[0] = 97
                pos_len = 1
                write_decimal(mut pos_buf, mut pos_len, j)
                w.push_bytes(" (", fsite)
                for k in 0 .. pos_len {
                    w.push_byte(pos_buf[k], fsite)
                }
                w.push_bytes(" : ", fsite)
                emit_ty(mut w, fty, fsite)
                w.push_byte(41, fsite)
            }
            w.push_byte(10, vsite)
        } else if is_record_variant(v) {
            let fcount = variant_field_count(v)
            for j in 0 .. fcount {
                let f = variant_field(v, j)
                let fsite = DiagSite::Field(f)
                let fty = classify_ty(field_ty(f), fsite)
                w.push_bytes(" (", fsite)
                w.push_ident(field_name(f), fsite)
                w.push_bytes(" : ", fsite)
                emit_ty(mut w, fty, fsite)
                w.push_byte(41, fsite)
            }
            w.push_byte(10, vsite)
        } else {
            fail(vsite, "unsupported enum variant kind")
        }
    }
    w.push_bytes("  deriving Repr, BEq\n", site)
}

pub fn emit_decl<const N: usize>(_ w: mut LeanWriter<N>, _ t: Type) uses (Reflect) {
    let k = kind_of(t)
    if k == TypeKind::Struct {
        emit_struct_decl(mut w, t)
    } else if k == TypeKind::Enum {
        emit_enum_decl(mut w, t)
    } else {
        fail(DiagSite::Type(t), "expected struct or enum type")
    }
}
"#;

const DATA_V1: &str = r#"
pub enum Kind {
    Empty,
    Count(u32),
    Pair { pub a: bool, pub b: u32 },
}

pub struct Entry {
    pub raw_flag: bool,
    pub item_count: u32,
    pub kind: Kind,
}

pub struct Secret {
    pub shown: bool,
    hidden: u32,
}

pub struct Boxed<T> {
    pub inner: T,
}

pub struct UsesGeneric {
    pub left: Boxed<bool>,
    pub right: Boxed<u32>,
}
"#;

const LOOKUP_SRC: &str = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::{Reflect, field, field_index}
use data::{Entry, Kind}
use lean_lib::{LeanWriter, emit_decl}

fn build_lookup() -> (usize, [u8; 512]) uses (Reflect) {
    var w = LeanWriter<512>::new()
    emit_decl(mut w, Kind)
    w.push_byte(10, core::meta::DiagSite::Call)
    emit_decl(mut w, Entry)
    w.finish()
}

pub const MODEL: (usize, [u8; 512]) uses (Reflect) = build_lookup()

struct FieldIdxGen {}
impl Generate for FieldIdxGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let f = field(Entry, 0)
        let name = core::reflect::field_name(f)
        let idx = field_index(f)
        quote { pub const ${name}: usize = ${idx} }
    }
}

pub mod fields with (FieldIdxGen)
"#;

fn check_standalone(name: &str, source: &str) -> (DriverDataBase, Vec<CompleteDiagnostic>, String) {
    let mut db = DriverDataBase::default();
    db.compilation_settings()
        .set_target(&mut db)
        .to(Target::Evm);
    let url = Url::parse(&format!("file:///{name}.fe")).unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let top_mod = db.top_mod(file);
    let mut diags: Vec<CompleteDiagnostic> = Vec::new();
    if let Some(ingot) = file.containing_ingot(&db) {
        diags.extend(
            ingot_generation_diagnostics(&db, ingot)
                .iter()
                .map(|d| d.to_complete(&db)),
        );
    }
    let hir_diags = db.run_on_top_mod(top_mod);
    diags.extend(hir_diags.finalize(&db));
    drop(hir_diags);
    let formatted = db.format_complete_diagnostics(&diags);
    (db, diags, formatted)
}

fn produce_standalone(name: &str, source: &str) -> Result<Artifact, String> {
    let mut db = DriverDataBase::default();
    db.compilation_settings()
        .set_target(&mut db)
        .to(Target::Evm);
    let url = Url::parse(&format!("file:///{name}.fe")).unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let top_mod = db.top_mod(file);
    produce_const_artifact(&db, top_mod, "OUT").map_err(|e| e.format(&db))
}

fn setup_multi_ingot(
    dir: &std::path::Path,
    data_src: &str,
    lookup_src: &str,
) -> (DriverDataBase, Url) {
    let lean_dir = dir.join("lean_lib");
    let data_dir = dir.join("data");
    let lookup_dir = dir.join("lookup");
    for d in [&lean_dir, &data_dir, &lookup_dir] {
        fs::create_dir_all(d.join("src")).unwrap();
    }
    fs::write(
        lean_dir.join("fe.toml"),
        "[ingot]\nname = \"lean_lib\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    fs::write(lean_dir.join("src/lib.fe"), LEAN_LIB_FE).unwrap();

    fs::write(
        data_dir.join("fe.toml"),
        "[ingot]\nname = \"data\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    fs::write(data_dir.join("src/lib.fe"), data_src).unwrap();

    fs::write(
        lookup_dir.join("fe.toml"),
        "[ingot]\nname = \"lookup\"\nversion = \"0.1.0\"\n\n[dependencies]\nlean_lib = { path = \"../lean_lib\" }\ndata = { path = \"../data\" }\n",
    )
    .unwrap();
    fs::write(lookup_dir.join("src/lib.fe"), lookup_src).unwrap();

    let mut db = DriverDataBase::default();
    db.compilation_settings()
        .set_target(&mut db)
        .to(Target::Evm);
    let url = Url::from_directory_path(&lookup_dir).unwrap();
    assert!(!fe_driver::init_ingot(&mut db, &url));
    (db, url)
}

#[test]
fn ident_bytes_type_name_and_fail_range() {
    let ok_src = r#"
use core::meta::{Ident, ident_byte_at, ident_len, ident_of}
use core::reflect::{Reflect, type_name}

pub struct VeryLongNominalStructNameExceedingThirtyOneBytes {}
pub enum Color { Red, Blue }
pub struct Boxed<T> { pub inner: T }
pub contract Vault {}

fn check_ok() -> bool uses (Reflect) {
    let s_id: Ident = type_name(VeryLongNominalStructNameExceedingThirtyOneBytes)
    let e_id: Ident = type_name(Color)
    let b_id: Ident = type_name(Boxed<u32>)
    let u_id: Ident = type_name(Boxed)
    let c_id: Ident = type_name(Vault)
    let ok_len = ident_len(s_id) == 48 && s_id.len() == 48
    var bytes_match = true
    for i in 0 .. ident_len(s_id) {
        if ident_byte_at(s_id, i) != s_id.byte_at(i) {
            bytes_match = false
        }
    }
    let ok_ends = ident_byte_at(s_id, 0) == 86 && s_id.byte_at(47) == 115
    let ok_eq = e_id == ident_of("Color")
        && b_id == ident_of("Boxed")
        && u_id == ident_of("Boxed")
        && c_id == ident_of("Vault")
    ok_len && bytes_match && ok_ends && ok_eq
}

pub const OK: bool uses (Reflect) = check_ok()
static_assert(OK)
"#;
    let (_, diags, text) = check_standalone("ident_type_name_ok", ok_src);
    assert!(diags.is_empty(), "unexpected diagnostics:\n{text}");

    let prim_err = r#"
use core::meta::ident_len
use core::reflect::{Reflect, type_name}
pub const BAD: usize uses (Reflect) = ident_len(type_name((u32, bool)))
"#;
    let (_, _, text) = check_standalone("type_name_tuple_err", prim_err);
    assert!(
        text.contains("non-nominal type has no identifier name"),
        "unexpected:\n{text}"
    );

    let formal_err = r#"
use core::meta::ident_len
use core::reflect::{Reflect, parameter, type_name}
pub struct Boxed<T> { pub inner: T }
pub const BAD: usize uses (Reflect) = ident_len(type_name(parameter(Boxed, 0)))
"#;
    let (_, diags, text) = check_standalone("type_name_param_check", formal_err);
    assert!(
        diags.iter().any(|d| {
            d.sub_diagnostics
                .iter()
                .any(|sub| sub.message.contains("cannot inspect opaque type parameter"))
        }),
        "expected opaque formal parameter rejection in:\n{text}"
    );

    let oob_err = r#"
use core::meta::{ident_byte_at, ident_of}
pub const BAD: u8 = ident_byte_at(ident_of("ab"), 2)
"#;
    let (_, _, text) = check_standalone("ident_byte_oob", oob_err);
    assert!(
        text.to_lowercase().contains("out of bounds"),
        "unexpected:\n{text}"
    );

    let fail_range_err = r#"
use core::meta::{DiagSite, fail_range}
use core::reflect::Reflect
pub struct Target {}
pub const BAD: bool uses (Reflect) = {
    fail_range(DiagSite::Type(Target), "xxBOOMyy", 2, 6)
    true
}
"#;
    let (_, _, text) = check_standalone("fail_range_err", fail_range_err);
    assert!(
        text.contains("error[3-0103]: BOOM"),
        "expected sliced BOOM message in:\n{text}"
    );
    assert!(
        text.contains("^^^^^^ BOOM"),
        "expected DiagSite::Type(Target) anchor in:\n{text}"
    );

    for (name, src, expected) in [
        (
            "fail_range_reversed",
            "use core::meta::{DiagSite, fail_range}\npub const BAD: bool = {\n    fail_range(DiagSite::Call, \"abcd\", 3, 1)\n    true\n}",
            "out of bounds",
        ),
        (
            "fail_range_past_end",
            "use core::meta::{DiagSite, fail_range}\npub const BAD: bool = {\n    fail_range(DiagSite::Call, \"abcd\", 0, 5)\n    true\n}",
            "out of bounds",
        ),
        (
            "fail_range_invalid_utf8",
            "use core::meta::{DiagSite, fail_range}\npub const BAD: bool = {\n    let b: [u8; 2] = [0xff, 0xfe]\n    fail_range(DiagSite::Call, b, 0, 2)\n    true\n}",
            "valid utf-8",
        ),
    ] {
        let (_, _, text) = check_standalone(name, src);
        assert!(
            text.to_lowercase().contains(expected),
            "{name}: expected `{expected}` in:\n{text}"
        );
    }
}

#[test]
fn generic_const_artifact_prefix_binary_and_errors() {
    let packed = produce_standalone(
        "packed",
        "pub const OUT: (usize, [u8; 5]) = (3, [0x41, 0x00, 0xff, 0x99, 0x88])",
    )
    .unwrap();
    assert_eq!(packed.bytes, vec![0x41, 0x00, 0xff]);

    let elem_loop = produce_standalone(
        "elem_loop",
        r#"
fn build() -> (usize, [u8; 8]) {
    var b: [u8; 8] = [0xaa; 8]
    b[0] = 0x41
    b[1] = 0x00
    b[2] = 0xff
    b[7] = 0x77
    (3, b)
}
pub const OUT: (usize, [u8; 8]) = build()
"#,
    )
    .unwrap();
    assert_eq!(elem_loop.bytes, packed.bytes);

    let zero_len = produce_standalone(
        "zero_len",
        "pub const OUT: (usize, [u8; 3]) = (0, [0xde, 0xad, 0xbe])",
    )
    .unwrap();
    assert!(zero_len.bytes.is_empty());

    let zero_cap =
        produce_standalone("zero_cap", "pub const OUT: (usize, [u8; 0]) = (0, [])").unwrap();
    assert!(zero_cap.bytes.is_empty());

    let alias_buf = produce_standalone(
        "alias_buf",
        "type Byte = u8\ntype Len = usize\npub const OUT: (Len, [Byte; 4]) = (2, [0x41, 0x42, 0x43, 0x44])",
    )
    .unwrap();
    assert_eq!(alias_buf.bytes, b"AB");

    // Wrong tuple element types fail closed.
    let bad_len =
        produce_standalone("bad_len", "pub const OUT: (u32, [u8; 2]) = (1, [1, 2])").unwrap_err();
    assert!(
        bad_len.contains("must have type `usize`"),
        "unexpected:\n{bad_len}"
    );

    let bad_elem = produce_standalone("bad_elem", "pub const OUT: (usize, [u32; 2]) = (1, [1, 2])")
        .unwrap_err();
    assert!(
        bad_elem.contains("element type must be `u8`"),
        "unexpected:\n{bad_elem}"
    );

    // Reject traversing non-public intermediate module, allow public nested
    // module and single-segment `pub use` re-export, reject `pub(ingot)`,
    // non-const root, and `ingot::` root qualifier.
    let nested_src = r#"
mod private_mod {
    pub const INNER: (usize, [u8; 2]) = (2, [0x01, 0x02])
}
pub mod public_mod {
    pub const NESTED: (usize, [u8; 2]) = (2, [0x03, 0x04])
}
pub(ingot) const INTERNAL: (usize, [u8; 1]) = (1, [0x05])
pub fn not_a_const() -> u32 { 0 }
pub use private_mod::INNER
"#;
    let mut ndb = DriverDataBase::default();
    ndb.compilation_settings()
        .set_target(&mut ndb)
        .to(Target::Evm);
    let nurl = Url::parse("file:///nested_artifact_vis.fe").unwrap();
    let nfile = ndb
        .workspace()
        .touch(&mut ndb, nurl, Some(nested_src.to_string()));
    let nmod = ndb.top_mod(nfile);

    let priv_mod_err = produce_const_artifact(&ndb, nmod, "private_mod::INNER").unwrap_err();
    assert!(
        priv_mod_err.format(&ndb).contains("non-public module"),
        "unexpected:\n{}",
        priv_mod_err.format(&ndb)
    );
    assert_eq!(
        produce_const_artifact(&ndb, nmod, "public_mod::NESTED")
            .unwrap()
            .bytes,
        vec![0x03, 0x04]
    );
    assert_eq!(
        produce_const_artifact(&ndb, nmod, "INNER").unwrap().bytes,
        vec![0x01, 0x02]
    );
    let restricted_err = produce_const_artifact(&ndb, nmod, "INTERNAL").unwrap_err();
    assert!(
        restricted_err.format(&ndb).contains("must be `pub const`"),
        "unexpected:\n{}",
        restricted_err.format(&ndb)
    );
    let fn_err = produce_const_artifact(&ndb, nmod, "not_a_const").unwrap_err();
    assert!(
        fn_err.format(&ndb).contains("does not name a `const`"),
        "unexpected:\n{}",
        fn_err.format(&ndb)
    );
    let qual_err = produce_const_artifact(&ndb, nmod, "ingot::INNER").unwrap_err();
    assert!(
        qual_err
            .format(&ndb)
            .contains("root-relative identifier path"),
        "unexpected:\n{}",
        qual_err.format(&ndb)
    );

    let over =
        produce_standalone("over", "pub const OUT: (usize, [u8; 2]) = (3, [1, 2])").unwrap_err();
    assert!(
        over.contains("length 3 exceeds buffer capacity 2"),
        "unexpected:\n{over}"
    );

    let priv_err =
        produce_standalone("priv_err", "const OUT: (usize, [u8; 1]) = (1, [0])").unwrap_err();
    assert!(
        priv_err.contains("must be `pub const`"),
        "unexpected:\n{priv_err}"
    );
}

#[test]
fn materialize_artifact_guards_and_idempotency() {
    let tmp = tempdir().unwrap();
    let out_dir = Utf8PathBuf::from_path_buf(tmp.path().join("out")).unwrap();
    let src_file = Utf8PathBuf::from_path_buf(tmp.path().join("out/src.fe")).unwrap();
    fs::create_dir_all(out_dir.as_std_path()).unwrap();
    fs::write(src_file.as_std_path(), "source").unwrap();

    let a1 = Artifact {
        bytes: b"hello\0\xff".to_vec(),
    };
    let sources = vec![src_file.clone()];

    assert_eq!(
        materialize_artifact(&a1, &out_dir, "out.bin", &sources).unwrap(),
        MaterializeOutcome::Written
    );
    let dest = out_dir.join("out.bin");
    assert_eq!(fs::read(dest.as_std_path()).unwrap(), a1.bytes);
    let mtime1 = fs::metadata(dest.as_std_path())
        .unwrap()
        .modified()
        .unwrap();

    std::thread::sleep(Duration::from_millis(20));
    assert_eq!(
        materialize_artifact(&a1, &out_dir, "out.bin", &sources).unwrap(),
        MaterializeOutcome::Unchanged
    );
    let mtime2 = fs::metadata(dest.as_std_path())
        .unwrap()
        .modified()
        .unwrap();
    assert_eq!(mtime1, mtime2);

    assert!(materialize_artifact(&a1, &out_dir, "../escape.bin", &sources).is_err());
    assert!(materialize_artifact(&a1, &out_dir, "sub/file.bin", &sources).is_err());
    assert!(materialize_artifact(&a1, &out_dir, "src.fe", &sources).is_err());

    #[cfg(unix)]
    {
        let sym = out_dir.join("link.bin");
        symlink(dest.as_std_path(), sym.as_std_path()).unwrap();
        assert!(materialize_artifact(&a1, &out_dir, "link.bin", &sources).is_err());
    }
}

#[test]
fn empty_transitive_dependency_fails_closed() {
    let tmp = tempdir().unwrap();
    let empty_dep = tmp.path().join("empty_dep");
    let mid_dir = tmp.path().join("mid");
    let root_dir = tmp.path().join("root");
    // Create an empty `src/` directory so initialization succeeds and
    // artifact production exercises the transitive `IngotFileKind::Source` check.
    fs::create_dir_all(empty_dep.join("src")).unwrap();
    fs::create_dir_all(mid_dir.join("src")).unwrap();
    fs::create_dir_all(root_dir.join("src")).unwrap();
    fs::write(
        empty_dep.join("fe.toml"),
        "[ingot]\nname = \"empty_dep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    fs::write(
        mid_dir.join("fe.toml"),
        "[ingot]\nname = \"mid\"\nversion = \"0.1.0\"\n\n[dependencies]\nempty_dep = { path = \"../empty_dep\" }\n",
    )
    .unwrap();
    fs::write(mid_dir.join("src/lib.fe"), "pub const MID: u32 = 1\n").unwrap();
    fs::write(
        root_dir.join("fe.toml"),
        "[ingot]\nname = \"root\"\nversion = \"0.1.0\"\n\n[dependencies]\nmid = { path = \"../mid\" }\n",
    )
    .unwrap();
    fs::write(
        root_dir.join("src/lib.fe"),
        "pub const OUT: (usize, [u8; 1]) = (1, [7])\n",
    )
    .unwrap();

    let mut db = DriverDataBase::default();
    db.compilation_settings()
        .set_target(&mut db)
        .to(Target::Evm);
    let url = Url::from_directory_path(&root_dir).unwrap();
    assert!(
        !fe_driver::init_ingot(&mut db, &url),
        "expected init_ingot to succeed when empty_dep has an empty src/ directory"
    );
    let root_mod = db
        .workspace()
        .containing_ingot(&db, url)
        .unwrap()
        .root_mod(&db);
    let err = produce_const_artifact(&db, root_mod, "OUT")
        .unwrap_err()
        .format(&db);
    assert!(err.contains("has no source files"), "unexpected:\n{err}");
}

#[test]
fn lean_declaration_export_rename_hidden_and_incremental() {
    let tmp = tempdir().unwrap();
    let (mut db, url) = setup_multi_ingot(tmp.path(), DATA_V1, LOOKUP_SRC);
    let lookup_ingot = db.workspace().containing_ingot(&db, url.clone()).unwrap();
    let lookup_mod = lookup_ingot.root_mod(&db);
    let art1 = produce_const_artifact(&db, lookup_mod, "MODEL")
        .unwrap_or_else(|e| panic!("{}", e.format(&db)));
    let lean1 = String::from_utf8(art1.bytes.clone()).unwrap();
    assert!(lean1.contains("inductive fe_Kind where"), "got:\n{lean1}");
    assert!(lean1.contains("  | fe_Empty"), "got:\n{lean1}");
    assert!(
        lean1.contains("  | fe_Count (a0 : UInt32)"),
        "got:\n{lean1}"
    );
    assert!(
        lean1.contains("  | fe_Pair (fe_a : Bool) (fe_b : UInt32)"),
        "got:\n{lean1}"
    );
    assert!(lean1.contains("fe_raw_5Fflag : Bool"), "got:\n{lean1}");
    assert!(lean1.contains("fe_item_5Fcount : UInt32"), "got:\n{lean1}");
    assert!(lean1.contains("fe_kind : fe_Kind"), "got:\n{lean1}");

    // In-process incremental: unrelated edit preserves bytes identically.
    let data_file_url = Url::from_file_path(tmp.path().join("data/src/lib.fe")).unwrap();
    let data_unrelated = format!("{DATA_V1}\npub fn unused() -> u32 {{ 42 }}\n");
    db.workspace()
        .update(&mut db, data_file_url.clone(), data_unrelated);
    let lookup_mod = db
        .workspace()
        .containing_ingot(&db, url.clone())
        .unwrap()
        .root_mod(&db);
    let art_unrelated = produce_const_artifact(&db, lookup_mod, "MODEL").unwrap();
    assert_eq!(art_unrelated.bytes, art1.bytes);

    // Same-length field rename updates both the Fe generator and Lean output,
    // and matches a fresh database built from the renamed source.
    let data_renamed = DATA_V1.replace("raw_flag", "alt_flag");
    db.workspace()
        .update(&mut db, data_file_url.clone(), data_renamed.clone());
    let lookup_mod = db
        .workspace()
        .containing_ingot(&db, url.clone())
        .unwrap()
        .root_mod(&db);
    let art_renamed = produce_const_artifact(&db, lookup_mod, "MODEL").unwrap();
    let lean_renamed = String::from_utf8(art_renamed.bytes.clone()).unwrap();
    assert!(
        lean_renamed.contains("fe_alt_5Fflag : Bool"),
        "got:\n{lean_renamed}"
    );
    assert!(
        !lean_renamed.contains("fe_raw_5Fflag"),
        "got:\n{lean_renamed}"
    );
    assert!(!db.run_on_top_mod(lookup_mod).has_errors(&db));

    let fresh_tmp = tempdir().unwrap();
    let (fdb, furl) = setup_multi_ingot(fresh_tmp.path(), &data_renamed, LOOKUP_SRC);
    let fmod = fdb
        .workspace()
        .containing_ingot(&fdb, furl)
        .unwrap()
        .root_mod(&fdb);
    let fresh_renamed = produce_const_artifact(&fdb, fmod, "MODEL").unwrap();
    assert_eq!(art_renamed.bytes, fresh_renamed.bytes);

    // Verify the generated Fe module tracks `raw_flag` -> `alt_flag` too.
    let lookup_file_url = Url::from_file_path(tmp.path().join("lookup/src/lib.fe")).unwrap();
    let lookup_with_alt = format!("{LOOKUP_SRC}\nstatic_assert(fields::alt_flag == 0)\n");
    db.workspace()
        .update(&mut db, lookup_file_url.clone(), lookup_with_alt);
    let lookup_mod = db
        .workspace()
        .containing_ingot(&db, url.clone())
        .unwrap()
        .root_mod(&db);
    let alt_diags = db.run_on_top_mod(lookup_mod);
    let alt_has_err = alt_diags.has_errors(&db);
    let alt_text = alt_diags.format_diags(&db);
    drop(alt_diags);
    assert!(
        !alt_has_err,
        "expected fields::alt_flag == 0 after rename:\n{alt_text}"
    );
    let lookup_with_raw = format!("{LOOKUP_SRC}\nstatic_assert(fields::raw_flag == 0)\n");
    db.workspace()
        .update(&mut db, lookup_file_url.clone(), lookup_with_raw);
    let lookup_mod = db
        .workspace()
        .containing_ingot(&db, url.clone())
        .unwrap()
        .root_mod(&db);
    assert!(
        db.run_on_top_mod(lookup_mod).has_errors(&db),
        "expected fields::raw_flag to be absent after rename"
    );

    // Reversion reproduces exact original bytes and restores `fields::raw_flag`.
    db.workspace()
        .update(&mut db, data_file_url, DATA_V1.to_string());
    let lookup_mod = db
        .workspace()
        .containing_ingot(&db, url)
        .unwrap()
        .root_mod(&db);
    let art_restored = produce_const_artifact(&db, lookup_mod, "MODEL").unwrap();
    assert_eq!(art_restored.bytes, art1.bytes);
    let restored_diags = db.run_on_top_mod(lookup_mod);
    let restored_has_err = restored_diags.has_errors(&db);
    let restored_text = restored_diags.format_diags(&db);
    drop(restored_diags);
    assert!(
        !restored_has_err,
        "expected fields::raw_flag == 0 after revert:\n{restored_text}"
    );
    db.workspace()
        .update(&mut db, lookup_file_url, LOOKUP_SRC.to_string());

    // Hidden field in another ingot fails closed with DiagSite::Type anchor.
    let hidden_lookup = r#"
use data::Secret
use lean_lib::{LeanWriter, emit_decl}
fn build() -> (usize, [u8; 256]) uses (core::reflect::Reflect) {
    var w = LeanWriter<256>::new()
    emit_decl(mut w, Secret)
    w.finish()
}
pub const MODEL: (usize, [u8; 256]) uses (core::reflect::Reflect) = build()
"#;
    let hidden_tmp = tempdir().unwrap();
    let (hdb, hurl) = setup_multi_ingot(hidden_tmp.path(), DATA_V1, hidden_lookup);
    let hmod = hdb
        .workspace()
        .containing_ingot(&hdb, hurl)
        .unwrap()
        .root_mod(&hdb);
    let herr = produce_const_artifact(&hdb, hmod, "MODEL")
        .unwrap_err()
        .format(&hdb);
    assert!(
        herr.contains("cannot export struct with hidden fields to Lean"),
        "unexpected:\n{herr}"
    );

    // Generic/applied types fail closed rather than colliding on bare name.
    let generic_lookup = r#"
use data::UsesGeneric
use lean_lib::{LeanWriter, emit_decl}
fn build() -> (usize, [u8; 256]) uses (core::reflect::Reflect) {
    var w = LeanWriter<256>::new()
    emit_decl(mut w, UsesGeneric)
    w.finish()
}
pub const MODEL: (usize, [u8; 256]) uses (core::reflect::Reflect) = build()
"#;
    let gen_tmp = tempdir().unwrap();
    let (gdb, gurl) = setup_multi_ingot(gen_tmp.path(), DATA_V1, generic_lookup);
    let gmod = gdb
        .workspace()
        .containing_ingot(&gdb, gurl)
        .unwrap()
        .root_mod(&gdb);
    let gerr = produce_const_artifact(&gdb, gmod, "MODEL")
        .unwrap_err()
        .format(&gdb);
    assert!(
        gerr.contains("generic types require monomorphic specialization before Lean export"),
        "unexpected:\n{gerr}"
    );

    // Capacity overflow reports the exact minimum capacity needed for the
    // failing append ("inductive " is 10 bytes into an 8-byte buffer).
    let tiny_lookup = r#"
use data::Kind
use lean_lib::{LeanWriter, emit_decl}
fn build() -> (usize, [u8; 8]) uses (core::reflect::Reflect) {
    var w = LeanWriter<8>::new()
    emit_decl(mut w, Kind)
    w.finish()
}
pub const MODEL: (usize, [u8; 8]) uses (core::reflect::Reflect) = build()
"#;
    let tiny_tmp = tempdir().unwrap();
    let (tdb, turl) = setup_multi_ingot(tiny_tmp.path(), DATA_V1, tiny_lookup);
    let tmod = tdb
        .workspace()
        .containing_ingot(&tdb, turl)
        .unwrap()
        .root_mod(&tdb);
    let terr = produce_const_artifact(&tdb, tmod, "MODEL")
        .unwrap_err()
        .format(&tdb);
    assert!(
        terr.contains("lean buffer overflow: need 10 bytes, have 8"),
        "unexpected:\n{terr}"
    );
}

#[test]
#[ignore = "requires Lean 4.35.0 on PATH (run with --ignored)"]
fn lean_4_35_schema_client_verifies_emitted_declarations() {
    let ver = std::process::Command::new("lean")
        .arg("--version")
        .output()
        .expect("lean executable");
    assert!(ver.status.success(), "lean --version failed");
    let ver_text = String::from_utf8_lossy(&ver.stdout);
    let ver_token = ver_text
        .split("version ")
        .nth(1)
        .and_then(|rest| rest.split([',', ' ', '\n', '\r']).next())
        .unwrap_or("");
    assert_eq!(ver_token, "4.35.0", "expected Lean 4.35.0, got: {ver_text}");

    let tmp = tempdir().unwrap();
    let (db, url) = setup_multi_ingot(tmp.path(), DATA_V1, LOOKUP_SRC);
    let lookup_mod = db
        .workspace()
        .containing_ingot(&db, url)
        .unwrap()
        .root_mod(&db);
    let art = produce_const_artifact(&db, lookup_mod, "MODEL")
        .unwrap_or_else(|e| panic!("{}", e.format(&db)));

    let mut combined = art.bytes.clone();
    combined.push(b'\n');
    combined.extend_from_slice(
        concat!(
            "def mkEntry (f : Bool) (c : UInt32) (k : fe_Kind) : fe_Entry :=\n",
            "  { fe_raw_5Fflag := f, fe_item_5Fcount := c, fe_kind := k }\n",
            "theorem check_flag : (mkEntry true 7 (fe_Kind.fe_Count 9)).fe_raw_5Fflag = true := rfl\n",
            "theorem check_kind : (mkEntry false 1 fe_Kind.fe_Empty).fe_kind = fe_Kind.fe_Empty := rfl\n",
            "theorem check_pair : (mkEntry true 2 (fe_Kind.fe_Pair true 42)).fe_kind = fe_Kind.fe_Pair true 42 := rfl\n",
        )
        .as_bytes(),
    );
    let verify_path = tmp.path().join("Verify.lean");
    fs::write(&verify_path, &combined).unwrap();
    let output = std::process::Command::new("lean")
        .arg(&verify_path)
        .output()
        .expect("lean executable");
    assert!(
        output.status.success(),
        "Lean 4.35.x schema check failed:\n{}\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn lean_export_33_and_66_field_cost() {
    let mut fields33 = String::new();
    for i in 0..33 {
        let ty = if i % 2 == 0 { "bool" } else { "u32" };
        fields33.push_str(&format!("    pub field_{i}: {ty},\n"));
    }
    let mut fields66 = String::new();
    for i in 0..66 {
        let ty = if i % 2 == 0 { "bool" } else { "u32" };
        fields66.push_str(&format!("    pub field_{i}: {ty},\n"));
    }
    let data_src = format!("pub struct S33 {{\n{fields33}}}\npub struct S66 {{\n{fields66}}}\n");
    let lookup_src = r#"
use core::reflect::Reflect
use data::{S33, S66}
use lean_lib::{LeanWriter, emit_decl}

fn build33() -> (usize, [u8; 2048]) uses (Reflect) {
    var w = LeanWriter<2048>::new()
    emit_decl(mut w, S33)
    w.finish()
}

fn build66() -> (usize, [u8; 4096]) uses (Reflect) {
    var w = LeanWriter<4096>::new()
    emit_decl(mut w, S66)
    w.finish()
}

pub const M33: (usize, [u8; 2048]) uses (Reflect) = build33()
pub const M66: (usize, [u8; 4096]) uses (Reflect) = build66()
"#;
    let tmp = tempdir().unwrap();
    let (db, url) = setup_multi_ingot(tmp.path(), &data_src, lookup_src);
    let ingot = db.workspace().containing_ingot(&db, url).unwrap();
    // Warm shared HIR/ingot diagnostics before measuring each constant root.
    assert!(!db.run_on_ingot(ingot).has_errors(&db));
    let root_mod = ingot.root_mod(&db);

    let t0 = Instant::now();
    let (a33, s33_steps) = produce_const_artifact_with_steps(&db, root_mod, "M33")
        .unwrap_or_else(|e| panic!("M33 failed:\n{}", e.format(&db)));
    let d33 = t0.elapsed();

    let t1 = Instant::now();
    let (a66, s66_steps) = produce_const_artifact_with_steps(&db, root_mod, "M66")
        .unwrap_or_else(|e| panic!("M66 failed:\n{}", e.format(&db)));
    let d66 = t1.elapsed();

    eprintln!(
        "LEAN_COST s33_bytes={} s33_steps={} s33_ms={} s66_bytes={} s66_steps={} s66_ms={}",
        a33.bytes.len(),
        s33_steps,
        d33.as_millis(),
        a66.bytes.len(),
        s66_steps,
        d66.as_millis()
    );
    assert!(a33.bytes.len() > 500 && a66.bytes.len() > a33.bytes.len());
    assert!(s33_steps > 0 && s66_steps > s33_steps);
}
