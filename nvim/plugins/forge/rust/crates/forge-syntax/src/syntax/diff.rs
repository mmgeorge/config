//! Statement alignment and whole syntax units for source comparisons. All coordinates are source-relative.
use super::ParsedSource;
use super::normalized::{Kind, classify};
use crate::workers::WorkBudget;
use std::collections::HashMap;
use std::ops::Range;
use tree_sitter::Node;

pub struct DiffToken<'a> {
    /// Identifier roles can change when destructuring removes a receiver.
    /// Compare these by spelling inside the already matched syntax unit.
    pub kind: Option<Kind>,
    /// Keep a call's arguments inside their own initializer when its target changes.
    pub in_initializer_call: bool,
    /// Distinguish delimiters belonging to different nested expressions.
    pub punctuation_owner: Option<&'a str>,
    pub text: &'a str,
    pub row: usize,
    pub columns: Range<usize>,
}

pub struct DiffUnit<'a> {
    pub kind: Kind,
    pub subject: &'a str,
    /// Callee text segments separated by argument lists inside the receiver.
    pub initializer_call: Option<Vec<&'a str>>,
    /// A callback's enclosing call and parameter list survive a binding rename.
    pub callback: Option<(&'a str, &'a str)>,
    /// Adjacent complete comment siblings at this unit's indentation.
    pub leading_comments: Range<usize>,
    pub lines: Range<usize>,
    pub tokens: Vec<DiffToken<'a>>,
}

/// Whole-line statement extents in corresponding lexical scopes.
pub struct StatementPair {
    pub old: Range<usize>,
    pub new: Range<usize>,
}

/// Whitespace and grouping punctuation do not independently signal a content change.
pub fn delimiters_only(text: &str) -> bool {
    text.chars()
        .all(|c| c.is_whitespace() || "(){}[],;".contains(c))
}

type SiblingIndex<'tree, 'source> =
    HashMap<(Kind, Option<&'source str>, Option<&'tree str>), Option<Node<'tree>>>;

fn children<'tree, 'source>(
    parent: Node<'tree>,
    source: &'source str,
    budget: &WorkBudget,
) -> Result<SiblingIndex<'tree, 'source>, super::SyntaxError> {
    let mut cursor = parent.walk();
    let mut index = HashMap::new();
    for child in parent.named_children(&mut cursor) {
        budget.check().map_err(super::service::stop_error)?;
        if child.child_count() == 0 || child.is_error() {
            continue;
        }
        let kind = classify(binding(child).unwrap_or(child));
        if kind == Kind::Unknown {
            continue;
        }
        // A function's parameter list and its body can both be anonymous
        // expression wrappers. Keep their grammar roles distinct during descent.
        let name = subject(child).map(|key| &source[key.byte_range()]);
        let key = (kind, name, name.is_none().then(|| child.kind()));
        index
            .entry(key)
            .and_modify(|value| *value = None)
            .or_insert(Some(child));
    }
    Ok(index)
}

/// Visit corresponding syntax nodes in matching scopes.
pub(super) fn visit_pairs(
    before: &ParsedSource,
    after: &ParsedSource,
    budget: &WorkBudget,
    mut visit: impl FnMut(Node<'_>, Node<'_>, bool),
) -> Result<(), super::SyntaxError> {
    let mut pending = vec![(before.root_node(), after.root_node())];
    while let Some((left, right)) = pending.pop() {
        budget.check().map_err(super::service::stop_error)?;
        let old = children(left, before.source().text(), budget)?;
        let new = children(right, after.source().text(), budget)?;
        for (key, child) in old {
            let (Some(a), Some(Some(b))) = (child, new.get(&key).copied()) else {
                continue;
            };
            let unchanged =
                before.source().text()[a.byte_range()] == after.source().text()[b.byte_range()];
            if key.1.is_some() {
                visit(a, b, unchanged);
            }
            if unchanged {
                continue;
            }
            // An anonymous callback can occupy the same argument slot while
            // binding different names. Its inner statements cannot anchor
            // the enclosing replacement until the parameters correspond.
            if is_callback(a)
                && callback_parameters(a, before.source().text())
                    != callback_parameters(b, after.source().text())
            {
                continue;
            }
            if a.start_position().row != a.end_position().row
                || b.start_position().row != b.end_position().row
            {
                pending.push((a, b));
            }
        }
    }

    Ok(())
}

/// Collect syntax units covering a source range or signature.
pub(super) fn collect_diff_units(
    before: &ParsedSource,
    bytes: Range<usize>,
    signature: bool,
) -> Option<Vec<DiffUnit<'_>>> {
    let source = before.source().text();
    let mut rest = source.get(bytes.clone())?;
    let mut units = Vec::new();
    let root = before.root_node();
    while !rest.trim_start().is_empty() {
        let start = bytes.end - rest.trim_start().len();
        let mut node = root
            .descendant_for_byte_range(start, if signature { bytes.end } else { start + 1 })?;
        while let Some(parent) = node.parent() {
            if parent == root || parent.start_byte() != start || parent.end_byte() > bytes.end {
                break;
            }
            node = parent;
        }
        if !node.is_named()
            || node.has_error()
            || node.start_byte() != start
            || !signature && node.end_byte() > bytes.end
            || node.end_byte() <= start
        {
            return None;
        }
        let first = node.start_position().row;
        let end = if signature {
            before.line.partition_point(|offset| *offset < bytes.end)
        } else {
            node.end_position().row + 1
        };
        if units
            .last()
            .is_some_and(|unit: &DiffUnit<'_>| unit.lines.end > first)
        {
            return None;
        }
        let subject = subject(node)
            .map(|key| &source[key.byte_range()])
            .unwrap_or("");
        let initializer = binding(node)
            .and_then(|binding| binding.child_by_field_name("value"))
            .and_then(|value| {
                Some((
                    value.byte_range(),
                    call_target(value.child_by_field_name("function")?, source),
                ))
            });
        let mut tokens = Vec::new();
        let mut cursor = node.walk();
        loop {
            let item = cursor.node();
            if item.start_byte() >= bytes.end {
                break;
            }
            let literal = matches!(
                item.kind(),
                "string"
                    | "string_literal"
                    | "raw_string_literal"
                    | "template_string"
                    | "comment"
                    | "line_comment"
                    | "block_comment"
            );
            if !literal && cursor.goto_first_child() {
                continue;
            }
            let position = item.start_position();
            if item.is_missing() || item.end_position().row != position.row {
                return None;
            }
            if item.end_byte() > item.start_byte() {
                tokens.push(DiffToken {
                    kind: (!matches!(
                        item.kind(),
                        "identifier"
                            | "property_identifier"
                            | "field_identifier"
                            | "shorthand_property_identifier"
                            | "shorthand_property_identifier_pattern"
                    ))
                    .then(|| classify(item)),
                    punctuation_owner: punctuation_owner(item)
                        .map(|owner| &source[owner.byte_range()]),
                    in_initializer_call: initializer
                        .as_ref()
                        .is_some_and(|(range, _)| range.contains(&item.start_byte())),
                    text: &source[item.byte_range()],
                    row: position.row,
                    columns: position.column..item.end_position().column,
                });
            }
            while !cursor.goto_next_sibling() {
                if !cursor.goto_parent() {
                    break;
                }
            }
            if cursor.node() == node {
                break;
            }
        }
        units.push(DiffUnit {
            kind: classify(binding(node).unwrap_or(node)),
            subject,
            initializer_call: initializer.map(|(_, target)| target),
            callback: callback(node, source),
            leading_comments: before.leading_comments(node),
            lines: first..end,
            tokens,
        });
        rest = &source[node.end_byte().min(bytes.end)..bytes.end];
    }
    Some(units)
}

fn call_target<'a>(callee: Node<'_>, source: &'a str) -> Vec<&'a str> {
    let mut segments = Vec::new();
    let mut start = callee.start_byte();
    let mut cursor = callee.walk();
    loop {
        let node = cursor.node();
        if cursor.field_name() == Some("arguments")
            && node
                .parent()
                .is_some_and(|parent| parent.child_by_field_name("function").is_some())
        {
            segments.push(&source[start..node.start_byte()]);
            start = node.end_byte();
        } else if cursor.goto_first_child() {
            continue;
        }
        while !cursor.goto_next_sibling() {
            if !cursor.goto_parent() {
                segments.push(&source[start..callee.end_byte()]);
                return segments;
            }
        }
    }
}

fn punctuation_owner(node: Node<'_>) -> Option<Node<'_>> {
    match node.kind() {
        "." => node
            .parent()?
            .child_by_field_name("property")
            .or_else(|| node.parent()?.child_by_field_name("field")),
        "(" | ")" if node.parent()?.kind() == "arguments" => {
            node.parent()?.parent()?.child_by_field_name("function")
        }
        _ => None,
    }
}

pub(super) fn callback<'a>(node: Node<'_>, source: &'a str) -> Option<(&'a str, &'a str)> {
    let declaration = binding(node)?;
    let name = subject(declaration)?;
    if name.kind() != "identifier" {
        return None;
    }
    let call = declaration.child_by_field_name("value")?;
    let function = call.child_by_field_name("function")?;
    let arguments = call.child_by_field_name("arguments")?;
    let mut cursor = arguments.walk();
    let mut callbacks = arguments
        .named_children(&mut cursor)
        .filter(|child| is_callback(*child));
    let callback = callbacks.next()?;
    if callbacks.next().is_some() {
        return None;
    }
    Some((
        &source[function.byte_range()],
        callback_parameters(callback, source)?,
    ))
}

fn is_callback(node: Node<'_>) -> bool {
    matches!(
        node.kind(),
        "arrow_function" | "closure_expression" | "function_expression"
    )
}

fn callback_parameters<'a>(callback: Node<'_>, source: &'a str) -> Option<&'a str> {
    let parameters = callback
        .child_by_field_name("parameters")
        .or_else(|| callback.child_by_field_name("parameter"))?;
    source.get(parameters.byte_range())
}

fn binding(mut node: Node<'_>) -> Option<Node<'_>> {
    // Sibling exports share a keyword. Match the declaration inside each one.
    if node.kind() == "export_statement" {
        node = node.child_by_field_name("declaration")?;
    }
    while matches!(
        node.kind(),
        "expression_statement" | "lexical_declaration" | "variable_declaration"
    ) && node.named_child_count() == 1
    {
        node = node.named_child(0)?;
    }
    Some(node)
}

/// Call targets, declared names and conditions survive changes to arguments or bodies.
pub(super) fn subject(node: Node<'_>) -> Option<Node<'_>> {
    let node = binding(node)?;
    if node.kind() == "assignment_statement" {
        let variables = node.named_child(0)?;
        return (variables.named_child_count() == 1)
            .then(|| variables.named_child(0))
            .flatten();
    }
    [
        "function",
        "name",
        "condition",
        "pattern",
        "left",
        "key",
        "declarator",
    ]
    .into_iter()
    .find_map(|field| node.child_by_field_name(field))
    .or_else(|| {
        // An anonymous leading keyword is a stable leaf even if the entire
        // operand changes. Punctuation and named expressions are not keys.
        let first = node.child(0)?;
        (node.kind().ends_with("_statement")
            && !first.is_named()
            && first.kind().starts_with(char::is_alphabetic))
        .then_some(first)
    })
}
