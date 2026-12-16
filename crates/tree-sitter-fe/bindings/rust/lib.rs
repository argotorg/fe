use tree_sitter_language::LanguageFn;

unsafe extern "C" {
    fn tree_sitter_fe() -> *const ();
}

pub const LANGUAGE: LanguageFn = unsafe { LanguageFn::from_raw(tree_sitter_fe) };

pub const HIGHLIGHTS_QUERY: &str = include_str!("../../queries/highlights.scm");

#[cfg(test)]
mod tests {
    #[test]
    fn callable_family_arguments_in_expression_paths() {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&super::LANGUAGE.into()).unwrap();
        let mut failures = Vec::new();
        for (source, expected_node) in [
            (
                "fn f() { accept<trait Fn(u8) -> u16>() }",
                "trait_family_type",
            ),
            (
                "fn f() { accept<<T as Trait<trait FnMut(u8) -> u16>>::Out>() }",
                "trait_family_type",
            ),
            ("fn f(a: u8, b: u8) { let n = a < b }", "binary_expression"),
            ("fn f(a: u8, b: u8) { let n = a << b }", "binary_expression"),
        ] {
            let tree = parser.parse(source, None).unwrap();
            let root = tree.root_node();
            let parsed = root.to_sexp();
            if root.has_error() || !parsed.contains(expected_node) {
                failures.push((source, parsed));
            }
        }
        assert!(failures.is_empty(), "{failures:#?}");
    }

    #[test]
    fn family_keywords_are_ordinary_associated_binding_names() {
        let mut parser = tree_sitter::Parser::new();
        parser.set_language(&super::LANGUAGE.into()).unwrap();
        let source = "
trait Has { type Constraint
           type Fn
           type FnMut }
fn f<T: Has<Constraint = u8, Fn = u8, FnMut = u8>>() {}
";
        let tree = parser.parse(source, None).unwrap();
        let root = tree.root_node();
        let parsed = root.to_sexp();
        assert!(!root.has_error(), "{parsed}");
        assert_eq!(
            parsed.matches("(assoc_type_generic_arg ").count(),
            3,
            "{parsed}"
        );
    }

    #[test]
    fn test_can_load_grammar() {
        let mut parser = tree_sitter::Parser::new();
        parser
            .set_language(&super::LANGUAGE.into())
            .expect("Error loading Fe parser");
    }
}
