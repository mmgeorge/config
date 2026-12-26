//! Keep lambda parameters local to their Kotlin function literals.
use super::{Action, Boundary, Rules, Space};
use tree_sitter::Node;

pub(super) static RULES: Rules = Rules {
    classify,
    identifiers: &["simple_identifier"],
    pattern_names: &["simple_identifier"],
    ..Rules::LEXICAL
};

fn classify(node: Node<'_>) -> Action<'_> {
    use Action::*;
    use Boundary::*;
    let name = || {
        let mut cursor = node.walk();
        node.named_children(&mut cursor)
            .find(|child| child.kind() == "simple_identifier")
    };
    match node.kind() {
        "function_declaration" => Declare(name(), Space::Value, Detached),
        "parameter" | "variable_declaration" => Declare(name(), Space::Value, Same),
        "lambda_literal" | "class_body" | "statements" => Visit(Nested),
        "navigation_suffix" | "user_type" | "import_header" | "package_header" => Skip,
        "simple_identifier" => Identifier,
        _ => Visit(Same),
    }
}
