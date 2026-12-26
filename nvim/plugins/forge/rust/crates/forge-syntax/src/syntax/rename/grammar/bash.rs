//! Resolve direct function-local bindings and variable expansions.
use super::{Action, Boundary, Rules, Space};
use tree_sitter::Node;

pub(super) static RULES: Rules = Rules {
    classify,
    identifiers: &["word", "variable_name"],
    pattern_names: &["variable_name"],
    local: "variable_assignment",
    ..Rules::LEXICAL
};

fn classify(node: Node<'_>) -> Action<'_> {
    use Action::*;
    use Boundary::*;
    match node.kind() {
        "function_definition" => Declare(node.child_by_field_name("name"), Space::Value, Detached),
        "variable_assignment"
            if node.parent().is_some_and(|parent| {
                parent.kind() == "declaration_command"
                    && parent
                        .child(0)
                        .is_some_and(|command| command.kind() == "local")
            }) =>
        {
            Declare(node.child_by_field_name("name"), Space::Value, Same)
        }
        "variable_name" => Identifier,
        "subshell" | "command_substitution" => Visit(Nested),
        _ => Visit(Same),
    }
}
