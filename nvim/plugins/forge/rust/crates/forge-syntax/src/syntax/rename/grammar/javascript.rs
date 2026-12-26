//! Resolve lexical JavaScript names without inferring dynamic object receivers.
use super::{Action, Boundary, Rules, Space, Target, typescript};
use tree_sitter::Node;

pub(super) static RULES: Rules = Rules {
    classify,
    target,
    local: "variable_declarator",
    pattern_names: &["identifier", "shorthand_property_identifier_pattern"],
    shorthand: typescript::RULES.shorthand,
    pattern_reference: typescript::RULES.pattern_reference,
    ..Rules::LEXICAL
};

fn classify(node: Node<'_>) -> Action<'_> {
    match node.kind() {
        "identifier"
            if node
                .parent()
                .is_some_and(|parent| parent.kind() == "formal_parameters") =>
        {
            Action::Declare(Some(node), Space::Value, Boundary::Same)
        }
        "object_pattern" | "array_pattern" | "assignment_pattern" | "rest_pattern" => {
            Action::Pattern(Some(node), Boundary::Same)
        }
        "class_declaration" | "class" => Action::Skip,
        "import_statement" => Action::Import,
        _ => typescript::classify(node),
    }
}

fn target<'a>(node: Node<'a>, text: &'a str) -> Option<Target<'a>> {
    match typescript::target(node, text)? {
        Target::Lexical(Space::Value) => Some(Target::Lexical(Space::Value)),
        _ => None,
    }
}
