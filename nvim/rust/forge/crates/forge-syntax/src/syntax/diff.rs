//! Statement alignment and whole syntax units for source comparisons. All coordinates are source-relative.
use super::ParsedSource;
use crate::workers::WorkBudget;
use std::collections::HashMap;
use std::ops::Range;
use tree_sitter::Node;

pub struct DiffToken<'a> {
    /// Identifier roles can change when destructuring removes a receiver.
    /// Compare these by spelling inside the already matched syntax unit.
    pub kind: Option<u16>,
    /// Keep a call's arguments inside their own initializer when its target changes.
    pub initializer_call: Option<&'a str>,
    /// Distinguish delimiters belonging to different nested expressions.
    pub punctuation_owner: Option<&'a str>,
    pub text: &'a str,
    pub row: usize,
    pub columns: Range<usize>,
}

pub struct DiffUnit<'a> {
    pub kind: u16,
    pub subject: &'a str,
    /// A callback's enclosing call and parameter list survive a binding rename.
    pub callback: Option<(&'a str, &'a str)>,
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

type SiblingIndex<'tree, 'source> = HashMap<(u16, Option<&'source str>), Option<Node<'tree>>>;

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
        let key = (
            child.kind_id(),
            subject(child).map(|key| &source[key.byte_range()]),
        );
        index
            .entry(key)
            .and_modify(|value| *value = None)
            .or_insert(Some(child));
    }
    Ok(index)
}

impl ParsedSource {
    /// Align siblings before line matching so a blank line cannot split a
    /// replacement. Never search another function for a missing sibling.
    pub fn statement_pairs(
        &self,
        after: &Self,
        budget: &WorkBudget,
    ) -> Result<Vec<StatementPair>, super::SyntaxError> {
        let mut pending = vec![(self.root_node(), after.root_node())];
        let mut pairs = Vec::new();
        while let Some((left, right)) = pending.pop() {
            budget.check().map_err(super::service::stop_error)?;
            let old = children(left, self.source().text(), budget)?;
            let new = children(right, after.source().text(), budget)?;
            for (key, child) in old {
                let (Some(a), Some(Some(b))) = (child, new.get(&key).copied()) else {
                    continue;
                };
                if self.source().text()[a.byte_range()] == after.source().text()[b.byte_range()] {
                    continue;
                }
                if key.1.is_some()
                    && (a.kind().ends_with("_statement")
                        || a.kind().ends_with("_declaration")
                            && a.child_by_field_name("body").is_none())
                    && let (Some(old), Some(new)) =
                        (self.statement_lines(a), after.statement_lines(b))
                {
                    pairs.push(StatementPair { old, new });
                }
                if a.start_position().row != a.end_position().row
                    || b.start_position().row != b.end_position().row
                {
                    pending.push((a, b));
                }
            }
        }

        Ok(pairs)
    }

    /// The innermost multiline construct owning a standalone delimiter.
    /// Include the opening column so a preserved prefix on that line does
    /// not count as preserved content inside the construct.
    pub fn delimiter_owner(&self, row: usize) -> Option<Range<(usize, usize)>> {
        let text = self.source_row(row)?;
        let trimmed = text.trim_start();
        if !trimmed.starts_with(['{', '}', '(', ')', '[', ']']) || !delimiters_only(trimmed) {
            return None;
        }
        let offset = self.line[row] + text.len() - trimmed.len();
        let leaf = self
            .root_node()
            .descendant_for_byte_range(offset, offset + 1)?;
        let owner = leaf.parent()?;
        let start = owner.start_position();
        let end = owner.end_position();
        (!leaf.is_named()
            && !owner.has_error()
            && start.row < end.row
            && owner.named_child_count() > 0)
            .then_some((start.row, start.column)..(end.row, end.column))
    }

    pub(super) fn statement_lines(&self, node: Node<'_>) -> Option<Range<usize>> {
        let first = node.start_position();
        let last = node.end_position();
        (!node.has_error()
            && self
                .source_row(first.row)?
                .get(..first.column)?
                .trim()
                .is_empty()
            && self
                .source_row(last.row)?
                .get(last.column..)?
                .trim()
                .is_empty())
        .then_some(first.row..last.row + 1)
    }

    /// Visit only complete nodes in the requested byte interval. Reject partial
    /// statements, recovery nodes and multiline literals rather than losing text.
    pub fn diff_units(&self, bytes: Range<usize>) -> Option<Vec<DiffUnit<'_>>> {
        let source = self.source().text();
        let mut rest = source.get(bytes.clone())?;
        let mut units = Vec::new();
        let root = self.root_node();
        while !rest.trim_start().is_empty() {
            let start = bytes.end - rest.trim_start().len();
            let mut node = root.descendant_for_byte_range(start, start + 1)?;
            while let Some(parent) = node.parent() {
                if parent == root || parent.start_byte() != start || parent.end_byte() > bytes.end {
                    break;
                }
                node = parent;
            }
            if !node.is_named()
                || node.has_error()
                || node.start_byte() != start
                || node.end_byte() > bytes.end
                || node.end_byte() <= start
            {
                return None;
            }
            let first = node.start_position().row;
            let end = node.end_position().row + 1;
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
                        &source[value.child_by_field_name("function")?.byte_range()],
                    ))
                });
            let mut tokens = Vec::new();
            let mut cursor = node.walk();
            loop {
                let item = cursor.node();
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
                        .then(|| item.kind_id()),
                        punctuation_owner: punctuation_owner(item)
                            .map(|owner| &source[owner.byte_range()]),
                        initializer_call: initializer.as_ref().and_then(|(range, target)| {
                            range.contains(&item.start_byte()).then_some(*target)
                        }),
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
                kind: node.kind_id(),
                subject,
                callback: callback(node, source),
                lines: first..end,
                tokens,
            });
            rest = &source[node.end_byte()..bytes.end];
        }
        Some(units)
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

fn callback<'a>(node: Node<'_>, source: &'a str) -> Option<(&'a str, &'a str)> {
    let declaration = binding(node)?;
    let name = subject(declaration)?;
    if name.kind() != "identifier" {
        return None;
    }
    let call = declaration.child_by_field_name("value")?;
    let function = call.child_by_field_name("function")?;
    let arguments = call.child_by_field_name("arguments")?;
    let mut cursor = arguments.walk();
    let mut callbacks = arguments.named_children(&mut cursor).filter(|child| {
        matches!(
            child.kind(),
            "arrow_function" | "closure_expression" | "function_expression"
        )
    });
    let callback = callbacks.next()?;
    if callbacks.next().is_some() {
        return None;
    }
    let parameters = callback
        .child_by_field_name("parameters")
        .or_else(|| callback.child_by_field_name("parameter"))?;
    Some((
        &source[function.byte_range()],
        &source[parameters.byte_range()],
    ))
}

fn binding(mut node: Node<'_>) -> Option<Node<'_>> {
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
fn subject(node: Node<'_>) -> Option<Node<'_>> {
    let node = binding(node)?;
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
