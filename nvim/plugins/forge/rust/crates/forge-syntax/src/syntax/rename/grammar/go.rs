//! Group Go methods by named receiver and resolve selectors on typed bindings.
use super::{Action, Boundary, Rules, Space, Target};
use tree_sitter::Node;

pub(super) static RULES: Rules = Rules {
    classify,
    target,
    type_name: "type_identifier",
    identifiers: &["identifier", "field_identifier", "type_identifier"],
    ..Rules::LEXICAL
};

fn classify(node: Node<'_>) -> Action<'_> {
    use Action::*;
    use Boundary::*;
    let name = || node.child_by_field_name("name");
    match node.kind() {
        "type_spec" => Declare(name(), Space::Type, Nested),
        "function_declaration" => Declare(name(), Space::Value, Detached),
        "method_declaration" => {
            let receiver = node
                .child_by_field_name("receiver")
                .and_then(|list| list.named_child(0))
                .and_then(|parameter| parameter.child_by_field_name("type"));
            match (name(), receiver) {
                (Some(name), Some(qualifier)) if qualifier.kind() == "type_identifier" => {
                    Method { name, qualifier }
                }
                _ => Visit(Detached),
            }
        }
        "parameter_declaration" | "var_spec" => Declare(name(), Space::Value, Same),
        "short_var_declaration" => Pattern(node.child_by_field_name("left"), Same),
        "block" | "func_literal" | "for_statement" | "if_statement" => Visit(Nested),
        "field_identifier" => Identifier,
        _ => Visit(Same),
    }
}

fn target<'a>(node: Node<'a>, text: &'a str) -> Option<Target<'a>> {
    let selector = node.parent()?;
    if selector.kind() != "selector_expression" {
        return None;
    }
    let receiver = selector.child_by_field_name("operand")?;
    (receiver.kind() == "identifier").then(|| Target::Method {
        receiver: &text[receiver.byte_range()],
        argument: None,
    })
}
