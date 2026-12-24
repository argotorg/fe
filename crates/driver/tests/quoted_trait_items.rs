use common::InputDb;
use fe_driver::DriverDataBase;
use url::Url;

fn check_single_file(name: &str, source: &str) -> String {
    let mut db = DriverDataBase::default();
    let url = Url::parse(&format!("file:///{name}.fe")).unwrap();
    let file = db.workspace().touch(&mut db, url, Some(source.to_string()));
    let top_mod = db.top_mod(file);
    let diags = db.run_on_top_mod(top_mod);
    if diags.has_errors(&db) {
        diags.format_diags(&db)
    } else {
        String::new()
    }
}

#[test]
fn quoted_trait_associated_items_defaults_and_nested_splices() {
    let source = r#"
use core::meta::{BindMode, Code, Generate, Item, append, with_type_pat}
use core::reflect::Reflect

pub struct Seed {
    pub x: u256,
}

pub struct TraitGen {}
impl Generate for TraitGen {
    fn generate() -> Code<Item> uses (Reflect) {
        let m_req: Code<Item> = quote {
            fn base(self) -> u256
        }
        // Splice-only wrapper exercises `quote_expr.block()` lowering.
        let m_wrapped: Code<Item> = quote { ${m_req} }
        let m_default: Code<Item> = quote {
            fn plus_one(self) -> u256 {
                self.base() + 1
            }
        }
        let m_scoped: Code<Item> = with_type_pat<Item>(Seed, BindMode::Ref, |_ pat, _ scope| {
            quote {
                fn from_seed(self, _ s: Seed) -> u256 {
                    match s {
                        ${pat} => Self::BIAS,
                    }
                }
            }
        })
        let assoc_ty: Code<Item> = quote {
            type Output = u256
        }
        let assoc_const: Code<Item> = quote {
            const BIAS: u256 = 7
        }
        let assoc_uses: Code<Item> = quote {
            uses Ctx
        }
        let assoc_shape: Code<Item> = quote {
            shape Step
        }

        var body: Code<Item> = append<Item>(assoc_ty, assoc_const)
        body = append<Item>(body, assoc_uses)
        body = append<Item>(body, assoc_shape)
        body = append<Item>(body, m_wrapped)
        body = append<Item>(body, m_default)
        body = append<Item>(body, m_scoped)

        quote {
            pub trait GeneratedTrait {
                ${body}
            }

            pub struct Impl {}
            impl GeneratedTrait for Impl {
                type Output = u256
                const BIAS: u256 = 7
                uses Ctx = ()
                shape Step = ()
                fn base(self) -> u256 {
                    41
                }
            }
        }
    }
}

pub mod gen with (TraitGen)

static_assert(gen::Impl {}.plus_one() == 42)
static_assert(gen::Impl {}.from_seed(Seed { x: 0 }) == 7)
"#;

    let diags = check_single_file("quoted_trait_items_ok", source);
    assert!(diags.is_empty(), "unexpected diagnostics:\n{diags}");
}

#[test]
fn quoted_trait_rejects_visibility_modifiers_on_methods() {
    for (label, vis) in [
        ("pub", "pub"),
        ("pub_ingot", "pub(ingot)"),
        ("pub_super", "pub(super)"),
    ] {
        let source = format!(
            r#"
use core::meta::{{Code, Generate, Item}}
use core::reflect::Reflect

pub struct BadVisGen {{}}
impl Generate for BadVisGen {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let m: Code<Item> = quote {{
            {vis} fn bad(self) -> u256
        }}
        quote {{
            pub trait BadTrait {{
                ${{m}}
            }}
        }}
    }}
}}

pub mod bad with (BadVisGen)
"#
        );
        let combined = check_single_file(&format!("quoted_trait_vis_{label}"), &source);
        assert!(
            combined.contains("visibility modifiers are not allowed on trait methods"),
            "expected visibility diagnostic for `{vis} fn`, got:\n{combined}"
        );
    }
}

#[test]
fn quoted_trait_rejects_unsupported_attrs_on_associated_items() {
    for (label, item_src) in [
        (
            "type",
            "#[cfg(target = \"evm\")]\n            type Out = u256",
        ),
        (
            "const",
            "#[cfg(target = \"evm\")]\n            const N: u256 = 1",
        ),
        ("shape", "#[cfg(target = \"evm\")]\n            shape Step"),
    ] {
        let source = format!(
            r#"
use core::meta::{{Code, Generate, Item}}
use core::reflect::Reflect

pub struct BadAttrGen {{}}
impl Generate for BadAttrGen {{
    fn generate() -> Code<Item> uses (Reflect) {{
        let assoc: Code<Item> = quote {{
            {item_src}
        }}
        quote {{
            pub trait BadAttrTrait {{
                ${{assoc}}
            }}
        }}
    }}
}}

pub mod bad_attr with (BadAttrGen)
"#
        );
        let combined = check_single_file(&format!("quoted_trait_attr_{label}"), &source);
        assert!(
            combined.contains("cfg") || combined.contains("attribute"),
            "expected unsupported attribute diagnostic for associated `{label}`, got:\n{combined}"
        );
    }
}

fn rejected_member(member: &str, reason: &str) {
    let source = r#"
use core::meta::{Code, Generate, Item}
use core::reflect::Reflect
pub struct G {}
impl Generate for G {
    fn generate() -> Code<Item> uses (Reflect) {
        let member: Code<Item> = quote { MEMBER }
        quote { pub trait Example { ${member} } }
    }
}
pub mod generated with (G)
"#
    .replace("MEMBER", member);
    let errors = check_single_file("trait_member", &source);
    assert!(errors.contains(reason), "{errors}");
}

#[test]
fn reject_generic_associated_alias() {
    rejected_member(
        "type Output<T> = u256",
        "associated types cannot declare generic parameters",
    );
}

#[test]
fn reject_effectful_associated_constant() {
    rejected_member(
        "const VALUE: u256 uses (Reflect) = 7",
        "associated constants cannot declare effects",
    );
}
