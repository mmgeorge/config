//! TypeScript and TSX parameter, class and member binding rules.
use super::{Action, Boundary, Space, Target};
use tree_sitter::Node;

pub(super) static RULES: super::Rules = super::Rules {
    classify,
    target,
    constructors: &[
        "class_declaration",
        "abstract_class_declaration",
        "enum_declaration",
    ],
    local: "variable_declarator",
    type_wrapper: "type_annotation",
    type_name: "type_identifier",
    identifiers: &["identifier", "type_identifier", "property_identifier"],
    pattern_names: &["identifier", "shorthand_property_identifier_pattern"],
    pattern_reference: |node| {
        node.parent().is_some_and(|parent| {
            matches!(
                parent.kind(),
                "assignment_pattern" | "object_assignment_pattern"
            ) && parent.child_by_field_name("right") == Some(node)
        })
    },
    shorthand: &["shorthand_property_identifier"],
};

/// Classify declarations and preserve the lexical receiver of arrow functions.
pub(super) fn classify(node: Node<'_>) -> Action<'_> {
    use Action::*;
    use Boundary::*;
    use Space::*;

    let parent = || node.parent().map(|p| p.kind());
    let member = || {
        matches!(
            parent(),
            Some("class_body" | "interface_body" | "enum_body")
        )
    };
    let name = || node.child_by_field_name("name");
    match node.kind() {
        "string" | "comment" | "export_clause" | "import_statement" => Skip,
        "variable_declarator" => Declare(name(), Value, Same),
        "required_parameter" | "optional_parameter" => {
            Declare(node.child_by_field_name("pattern"), Value, Same)
        }
        "function_declaration" | "generator_function_declaration" => {
            let scope = if node.kind() == "function_declaration" {
                Detached
            } else {
                Nested
            };
            Declare(name(), if member() { Member } else { Value }, scope)
        }
        "type_parameter" => Declare(name(), Type, Same),
        "class_declaration" | "abstract_class_declaration" => Declare(name(), Type, Receiver),
        "type_alias_declaration" | "interface_declaration" | "enum_declaration" => {
            Declare(name(), Type, Nested)
        }
        "method_definition" | "method_signature" if member() => Declare(name(), Member, Nested),
        "public_field_definition" | "enum_assignment" | "property_signature" if member() => {
            Declare(name(), Member, Same)
        }
        "property_identifier" if parent() == Some("enum_body") => Declare(Some(node), Member, Same),
        "identifier"
            if parent() == Some("arrow_function")
                && node
                    .parent()
                    .and_then(|p| p.child_by_field_name("parameter"))
                    == Some(node) =>
        {
            Declare(Some(node), Value, Same)
        }
        "catch_clause" => Pattern(node.child_by_field_name("parameter"), Nested),
        "for_in_statement" => Pattern(node.child_by_field_name("left"), Nested),
        "function_expression" => Visit(Detached),
        "statement_block" | "arrow_function" | "method_definition" | "method_signature"
        | "for_statement" => Visit(Nested),
        "identifier"
        | "property_identifier"
        | "type_identifier"
        | "shorthand_property_identifier" => Identifier,
        _ => Visit(Same),
    }
}

/// Ignore labels and patterns without a reliable lexical binding.
pub(super) fn target<'a>(node: Node<'a>, text: &'a str) -> Option<Target<'a>> {
    let parent = node.parent()?;
    match parent.kind() {
        "object_pattern"
        | "pair_pattern"
        | "break_statement"
        | "continue_statement"
        | "labeled_statement"
        | "jsx_attribute"
        | "nested_type_identifier"
        | "meta_property" => None,
        "member_expression" if node.kind() == "property_identifier" => {
            let receiver = parent.child_by_field_name("object")?;
            Some(match &text[receiver.byte_range()] {
                "this" => Target::Receiver,
                owner => Target::Member(owner, Space::Value),
            })
        }
        _ if node.kind() == "property_identifier" => None,
        _ if node.kind() == RULES.type_name => Some(Target::Lexical(Space::Type)),
        _ => Some(Target::Lexical(Space::Value)),
    }
}
