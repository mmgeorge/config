//! Rust pattern, item and implementation binding rules.
use super::{Action, Boundary, Space, Target};
use tree_sitter::Node;

pub(super) static RULES: super::Rules = super::Rules {
    classify,
    target,
    constructors: &["struct_item"],
    local: "let_declaration",
    type_wrapper: "reference_type",
    type_name: "type_identifier",
    identifiers: &["identifier", "type_identifier", "field_identifier"],
    pattern_names: &["identifier"],
    pattern_reference: |node| node.kind() == "scoped_identifier",
    shorthand: &[],
};

/// Classify an item or pattern within its lexical parent.
pub(super) fn classify(node: Node<'_>) -> Action<'_> {
    use Action::*;
    use Boundary::*;
    use Space::*;

    let parent = || node.parent().map(|p| p.kind());
    let member = || {
        matches!(
            parent(),
            Some("declaration_list" | "field_declaration_list" | "enum_variant_list")
        )
    };
    let name = || node.child_by_field_name("name");
    match node.kind() {
        "macro_invocation" | "macro_definition" | "attribute_item" | "line_comment"
        | "block_comment" => Skip,
        "use_declaration" => Import,
        "const_item" | "static_item" => Declare(name(), Value, Same),
        "let_declaration" | "parameter" => {
            Declare(node.child_by_field_name("pattern"), Value, Same)
        }
        "function_item" | "function_signature_item" => {
            Declare(name(), if member() { Member } else { Value }, Nested)
        }
        "type_parameter" => Declare(name(), Type, Same),
        "struct_item" | "enum_item" | "type_item" | "trait_item" | "union_item" => {
            Declare(name(), Type, Nested)
        }
        "field_declaration" | "enum_variant" if member() => Declare(name(), Member, Same),
        "identifier" if parent() == Some("closure_parameters") => Declare(Some(node), Value, Same),
        "impl_item" => Visit(Implementation {
            ty: node.child_by_field_name("type"),
            body_start: node
                .child_by_field_name("body")
                .map_or(node.end_byte(), |body| body.start_byte()),
            inherent: node.child_by_field_name("trait").is_none(),
        }),
        "for_expression" | "match_arm" => Pattern(node.child_by_field_name("pattern"), Nested),
        "let_condition" => Pattern(node.child_by_field_name("pattern"), Same),
        "block" | "closure_expression" | "mod_item" => Visit(Nested),
        "identifier" | "field_identifier" | "type_identifier" => Identifier,
        _ => Visit(Same),
    }
}

/// Resolve field initializers and qualified paths against the type namespace.
pub(super) fn target<'a>(node: Node<'a>, text: &'a str) -> Option<Target<'a>> {
    let parent = node.parent()?;
    let kind = parent.kind();
    if matches!(kind, "shorthand_field_initializer" | "field_pattern") {
        return None;
    }
    let field = |key| parent.child_by_field_name(key);
    let qualified = matches!(kind, "scoped_identifier" | "scoped_type_identifier");
    if node.kind() == "field_identifier" || qualified && field("name") == Some(node) {
        let (receiver, space) = match kind {
            "field_expression" => (field("value")?, Space::Value),
            "scoped_identifier" | "scoped_type_identifier" => (field("path")?, Space::Type),
            "field_initializer" => (
                parent.parent()?.parent()?.child_by_field_name("name")?,
                Space::Type,
            ),
            _ => return None,
        };
        return Some(match &text[receiver.byte_range()] {
            "self" | "Self" => Target::Receiver,
            owner => Target::Member(owner, space),
        });
    }
    if node.kind() == RULES.type_name || qualified && field("path") == Some(node) {
        Some(Target::Lexical(Space::Type))
    } else {
        Some(Target::Lexical(Space::Value))
    }
}
