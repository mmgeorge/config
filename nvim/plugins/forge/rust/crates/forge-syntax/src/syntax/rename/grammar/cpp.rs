//! Require a named receiver and exact argument type for overload correspondence.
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
    let declarator = || node.child_by_field_name("declarator");
    match node.kind() {
        "class_specifier" | "struct_specifier" => {
            Declare(node.child_by_field_name("name"), Space::Type, Receiver)
        }
        "function_definition" => {
            let Some(function) = declarator() else {
                return Skip;
            };
            let Some(name) = function.child_by_field_name("declarator") else {
                return Visit(Detached);
            };
            if name.kind() != "field_identifier" {
                return Declare(Some(name), Space::Value, Detached);
            }
            let ty = function
                .child_by_field_name("parameters")
                .filter(|list| list.named_child_count() == 1)
                .and_then(|list| list.named_child(0))
                .and_then(|parameter| parameter.child_by_field_name("type"));
            match ty {
                Some(qualifier) => Method { name, qualifier },
                None => Visit(Nested),
            }
        }
        "parameter_declaration" | "declaration" => {
            let name = declarator().and_then(|decl| match decl.kind() {
                "reference_declarator" => decl.named_child(0),
                "init_declarator" => decl.child_by_field_name("declarator"),
                _ => Some(decl),
            });
            Declare(name, Space::Value, Same)
        }
        "compound_statement" | "lambda_expression" => Visit(Nested),
        "field_identifier" => Identifier,
        _ => Visit(Same),
    }
}

fn target<'a>(node: Node<'a>, text: &'a str) -> Option<Target<'a>> {
    let field = node.parent()?;
    if field.kind() != "field_expression" {
        return None;
    }
    let receiver = field.child_by_field_name("argument")?;
    let call = field.parent()?;
    if call.kind() != "call_expression" || call.child_by_field_name("function") != Some(field) {
        return None;
    }
    let arguments = call.child_by_field_name("arguments")?;
    let argument = arguments.named_child(0)?;
    (receiver.kind() == "identifier"
        && arguments.named_child_count() == 1
        && argument.kind() == "identifier")
        .then(|| Target::Method {
            receiver: &text[receiver.byte_range()],
            argument: Some(&text[argument.byte_range()]),
        })
}
