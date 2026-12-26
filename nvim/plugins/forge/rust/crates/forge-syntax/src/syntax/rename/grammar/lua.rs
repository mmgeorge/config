//! Resolve Lua locals and closure captures while keeping literal table keys separate.
use super::{Action, Boundary, Rules, Space, Target};
use tree_sitter::Node;

pub(super) static RULES: Rules = Rules {
    classify,
    target,
    local: "variable_declaration",
    ..Rules::LEXICAL
};

fn classify(node: Node<'_>) -> Action<'_> {
    use Action::*;
    use Boundary::*;
    match node.kind() {
        "function_declaration" => Declare(node.child_by_field_name("name"), Space::Value, Nested),
        "function_definition" | "block" => Visit(Nested),
        "variable_declaration" => {
            let Some(statement) = node.named_child(0) else {
                return Skip;
            };
            let list = if statement.kind() == "assignment_statement" {
                statement.named_child(0)
            } else {
                Some(statement)
            };
            match list {
                Some(names) if names.named_child_count() == 1 => {
                    Declare(names.named_child(0), Space::Value, Same)
                }
                _ => Pattern(list, Same),
            }
        }
        "identifier" if node.parent().is_some_and(|p| p.kind() == "parameters") => {
            Declare(Some(node), Space::Value, Same)
        }
        "identifier" => Identifier,
        _ => Visit(Same),
    }
}

fn target<'a>(node: Node<'a>, _: &'a str) -> Option<Target<'a>> {
    let parent = node.parent()?;
    match parent.kind() {
        "field"
            if parent.child_by_field_name("name") == Some(node)
                && parent.child(0) == Some(node) =>
        {
            None
        }
        "dot_index_expression" | "method_index_expression"
            if parent.named_child(0) != Some(node) =>
        {
            None
        }
        "label_statement" | "goto_statement" => None,
        _ => Some(Target::Lexical(Space::Value)),
    }
}
