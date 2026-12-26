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

impl ParsedSource {
    fn callable_at(&self, row: usize) -> Option<&super::SourceDeclaration> {
        let declarations = self.declaration_slice();
        let first = declarations.partition_point(|entry| entry.range_start_line <= row);
        let mut candidates = declarations[first..]
            .iter()
            .take_while(|entry| entry.range_start_line == row + 1)
            .filter(|entry| entry.callable && entry.syntax_valid);
        let entry = candidates.next()?;
        candidates.next().is_none().then_some(entry)
    }

    /// Get the name and final signature row of an unambiguous multiline callable starting here.
    pub fn callable_signature_tail(&self, row: usize) -> Option<(&str, usize)> {
        let entry = self.callable_at(row)?;
        let body = entry.body_bytes.as_ref()?;
        let last = self.line.partition_point(|offset| *offset <= body.start) - 1;
        (last > row).then_some((entry.name.as_str(), last))
    }

    /// Locate a named field's value starting on the same row as its key.
    pub fn field_value_start(&self, row: usize) -> Option<(usize, u16, usize)> {
        let line = self.source_row(row)?;
        let start = self.line[row] + line.len() - line.trim_start().len();
        let mut node = self
            .root_node()
            .descendant_for_byte_range(start, start + 1)?;
        while node.start_byte() == start {
            if let Some(value) = node.child_by_field_name("value")
                && let Some(key) = node
                    .child_by_field_name("key")
                    .or_else(|| node.child_by_field_name("field"))
                && key.start_byte() == start
                && value.start_position().row == row
                && self
                    .source()
                    .text()
                    .get(key.end_byte()..value.start_byte())?
                    .trim()
                    == ":"
                && !value.has_error()
                && !value.is_missing()
            {
                return Some((
                    value.start_position().column,
                    value.kind_id(),
                    value.end_position().row,
                ));
            }
            node = node.parent()?;
        }
        None
    }

    /// Find a value of the specified syntax kind at the first token of a bare row.
    pub fn bare_value_end(&self, row: usize, kind: u16) -> Option<usize> {
        let line = self.source_row(row)?;
        let start = self.line[row] + line.len() - line.trim_start().len();
        let mut node = self
            .root_node()
            .descendant_for_byte_range(start, start + 1)?;
        while node.start_byte() == start {
            if node.kind_id() == kind && !node.has_error() {
                return Some(node.end_position().row);
            }
            node = node.parent()?;
        }
        None
    }

    /// Identify a line whose leading whitespace is outside its first syntax token.
    pub fn unindented_code(&self, row: usize) -> Option<&str> {
        if !self.outline().indentation_trivia {
            return None;
        }
        let line = self.source_row(row)?;
        let code = line.trim_start_matches([' ', '\t']);
        if code.is_empty() {
            return None;
        }
        let start = self.line[row] + line.len() - code.len();
        let token = self
            .root_node()
            .descendant_for_byte_range(start, start + 1)?;
        (token.start_byte() == start && !token.is_error() && !token.has_error()).then_some(code)
    }

    /// Get the row extent and opening indentation of a standalone multiline comment.
    pub fn block_comment_layout(&self, row: usize) -> Option<(Range<usize>, &str)> {
        let line = self.source_row(row)?;
        let offset = self.line[row] + line.len() - line.trim_start_matches([' ', '\t']).len();
        let mut node = self
            .root_node()
            .descendant_for_byte_range(offset, offset + 1)?;
        while !matches!(node.kind(), "comment" | "line_comment" | "block_comment") {
            node = node.parent()?;
        }
        let start = node.start_position();
        let end = node.end_position();
        if start.row == end.row || end.column == 0 || node.has_error() {
            return None;
        }
        let indent = self.source_row(start.row)?.get(..start.column)?;
        let tail = self.source_row(end.row)?.get(end.column..)?;
        (indent.trim_matches([' ', '\t']).is_empty() && tail.trim().is_empty())
            .then_some((start.row..end.row + 1, indent))
    }

    /// Byte columns of the wording in a standalone, single-line comment.
    pub fn comment_body(&self, row: usize) -> Option<Range<usize>> {
        let line = self.source_row(row)?;
        let text = line.trim();
        let prefix = if text.starts_with("///") || text.starts_with("/**") {
            3
        } else if text.starts_with("//") || text.starts_with("/*") {
            2
        } else {
            return None;
        };
        let column = line.len() - line.trim_start().len();
        let start = self.line[row] + column;
        let end = start + text.len();
        let node = self.root_node().descendant_for_byte_range(start, end)?;
        if !matches!(node.kind(), "comment" | "line_comment" | "block_comment")
            || node.start_byte() != start
            || node.has_error()
            || !self
                .source()
                .text()
                .get(end..node.end_byte())?
                .trim()
                .is_empty()
        {
            return None;
        }
        let body = if text.starts_with("/*") {
            text.strip_suffix("*/")?
        } else {
            text
        };
        let content = body.get(prefix..)?;
        let first = column + prefix + content.len() - content.trim_start().len();
        Some(first..first + content.trim().len())
    }

    /// Find contiguous standalone comment siblings at the owner's indentation.
    pub(super) fn leading_comments(&self, node: Node<'_>) -> Range<usize> {
        let owner = node.start_position();
        let mut start = owner.row;
        let Some(indent) = self
            .source_row(start)
            .and_then(|line| line.get(..owner.column))
        else {
            return start..start;
        };
        if !indent.trim().is_empty() {
            return start..start;
        }
        let mut previous = node.prev_sibling();
        while let Some(comment) = previous {
            let first = comment.start_position();
            let last = comment.end_position();
            if !matches!(comment.kind(), "comment" | "line_comment" | "block_comment")
                || comment.has_error()
                || last.row + usize::from(last.column != 0) != start
                || self
                    .source_row(first.row)
                    .and_then(|line| line.get(..first.column))
                    != Some(indent)
                || last.column != 0
                    && !self.source().text()[comment.end_byte()..]
                        .split('\n')
                        .next()
                        .is_some_and(|tail| tail.trim().is_empty())
            {
                break;
            }
            start = first.row;
            previous = comment.prev_sibling();
        }
        start..owner.row
    }

    /// Align siblings before line matching so a blank line cannot split a
    /// replacement. Never search another function for a missing sibling.
    pub fn statement_pairs(
        &self,
        after: &Self,
        budget: &WorkBudget,
    ) -> Result<Vec<StatementPair>, super::SyntaxError> {
        if self.language() != after.language() {
            return Ok(Vec::new());
        }
        if !self
            .language()
            .supports(super::LanguageCapability::Declarations)
        {
            return super::normalized::anchors::pairs(self, after, budget);
        }
        let mut pairs = Vec::new();
        self.visit_pairs(after, budget, |a, b, unchanged| {
            if !unchanged
                && (a.kind().ends_with("_statement")
                    || a.kind().ends_with("_declaration")
                        && a.child_by_field_name("body").is_none())
                && let (Some(old), Some(new)) = (self.statement_lines(a), after.statement_lines(b))
            {
                pairs.push(StatementPair { old, new });
            }
        })?;
        Ok(pairs)
    }

    /// Pair unique, unchanged methods inside corresponding class bodies.
    /// Include the full attached comment so a documentation edit stays visible.
    pub fn unchanged_methods(
        &self,
        after: &Self,
    ) -> Result<Vec<StatementPair>, super::SyntaxError> {
        let mut pairs = Vec::new();
        let outline = self.outline();
        if outline.movable_methods.is_empty() {
            return Ok(pairs);
        }
        self.visit_pairs(after, &super::tree::budget(), |a, b, unchanged| {
            if !unchanged || !outline.movable_methods.contains(&a.id()) {
                return;
            }
            let (Some(mut old), Some(mut new)) =
                (self.statement_lines(a), after.statement_lines(b))
            else {
                return;
            };
            old.start = self.leading_comments(a).start;
            new.start = after.leading_comments(b).start;
            if old.len() == new.len()
                && old
                    .clone()
                    .zip(new.clone())
                    .all(|(left, right)| self.source_row(left) == after.source_row(right))
            {
                pairs.push(StatementPair { old, new });
            }
        })?;
        Ok(pairs)
    }

    /// Match complete adjacent comments by their owners, even after reordering.
    /// The first line after each range belongs to the owner.
    pub fn comment_pairs(&self, after: &Self) -> Result<Vec<StatementPair>, super::SyntaxError> {
        let mut pairs = Vec::new();
        self.visit_pairs(after, &super::tree::budget(), |a, b, _| {
            if a.has_error() || b.has_error() {
                return;
            }
            let old = self.leading_comments(a);
            if old.is_empty() {
                return;
            }
            let new = after.leading_comments(b);
            if !new.is_empty() {
                pairs.push(StatementPair { old, new })
            }
        })?;
        Ok(pairs)
    }

    fn visit_pairs(
        &self,
        after: &Self,
        budget: &WorkBudget,
        mut visit: impl FnMut(Node<'_>, Node<'_>, bool),
    ) -> Result<(), super::SyntaxError> {
        let mut pending = vec![(self.root_node(), after.root_node())];
        while let Some((left, right)) = pending.pop() {
            budget.check().map_err(super::service::stop_error)?;
            let old = children(left, self.source().text(), budget)?;
            let new = children(right, after.source().text(), budget)?;
            for (key, child) in old {
                let (Some(a), Some(Some(b))) = (child, new.get(&key).copied()) else {
                    continue;
                };
                let unchanged =
                    self.source().text()[a.byte_range()] == after.source().text()[b.byte_range()];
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
                    && callback_parameters(a, self.source().text())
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

    /// Identify the outermost list closed on a delimiter row by its opener's row,
    /// grammar kind and source prefix. Bare openers do not identify a construct.
    pub fn closing_list_anchor(&self, row: usize) -> Option<(usize, u16, &str)> {
        let line = self.source_row(row)?;
        if !delimiters_only(line) {
            return None;
        }
        let column = line.rfind([')', ']', '}'])?;
        let offset = self.line[row] + column;
        let token = self
            .root_node()
            .descendant_for_byte_range(offset, offset + 1)?;
        let owner = token.parent()?;
        let open = owner.child(0)?;
        if token.is_named()
            || open.is_named()
            || owner.has_error()
            || token.byte_range() != (offset..offset + 1)
            || owner.end_byte() != token.end_byte()
            || open.start_position().row >= row
            || !matches!(
                (open.kind(), token.kind()),
                ("(", ")") | ("[", "]") | ("{", "}")
            )
        {
            return None;
        }
        let end = open.end_position();
        let prefix = self.source_row(end.row)?.get(..end.column)?.trim_start();
        prefix
            .chars()
            .any(|c| c.is_alphanumeric() || c == '_')
            .then_some((end.row, owner.kind_id(), prefix))
    }

    /// Visit the opposite rows of multiline delimiter pairs on this source row.
    /// Only concrete anonymous tokens belonging to the same syntax node form a pair.
    pub fn delimiter_partners(&self, row: usize) -> impl Iterator<Item = usize> + '_ {
        self.source_row(row).into_iter().flat_map(move |text| {
            text.match_indices(['(', ')', '[', ']', '{', '}'])
                .filter_map(move |(column, _)| {
                    self.delimiter_partner(row, column)
                        .map(|p| p.0)
                        .filter(|&other| other != row)
                })
        })
    }

    /// Find the source position of the matching delimiter in the same syntax node.
    pub fn delimiter_partner(&self, row: usize, column: usize) -> Option<(usize, usize)> {
        self.source_row(row)?.as_bytes().get(column)?;
        let offset = self.line[row] + column;
        let token = self
            .root_node()
            .descendant_for_byte_range(offset, offset + 1)?;
        if token.is_named() || token.byte_range() != (offset..offset + 1) {
            return None;
        }
        let owner = token.parent()?;
        if owner.has_error() {
            return None;
        }
        let (mate, forward) = match token.kind() {
            "(" => (")", true),
            "[" => ("]", true),
            "{" => ("}", true),
            ")" => ("(", false),
            "]" => ("[", false),
            "}" => ("{", false),
            _ => return None,
        };
        fn sibling_of(node: Node<'_>, forward: bool) -> Option<Node<'_>> {
            if forward {
                node.next_sibling()
            } else {
                node.prev_sibling()
            }
        }
        let mut depth = 0;
        let mut sibling = sibling_of(token, forward);
        while let Some(node) = sibling {
            if !node.is_named() && !node.is_missing() {
                if node.kind() == token.kind() {
                    depth += 1;
                } else if node.kind() == mate {
                    if depth == 0 {
                        let point = node.start_position();
                        return Some((point.row, point.column));
                    }
                    depth -= 1;
                }
            }
            sibling = sibling_of(node, forward);
        }
        None
    }

    /// Find the actual opening token paired with the first closer on a punctuation-only row.
    pub fn matching_opener_line(&self, row: usize) -> Option<usize> {
        let line = self.source_row(row)?;
        let text = line.trim_start();
        if !text.starts_with(['}', ')', ']']) || !delimiters_only(text) {
            return None;
        }
        self.delimiter_partner(row, line.len() - text.len())
            .map(|p| p.0)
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
        self.collect_diff_units(bytes, false)
    }

    /// Get the complete signature through its body opener, without consuming a body statement.
    pub fn signature_unit(&self, row: usize, limit: usize) -> Option<DiffUnit<'_>> {
        let declaration = self.callable_at(row)?;
        let start = *self.line.get(row)?;
        let body = declaration.body_bytes.as_ref()?.start;
        if body >= limit {
            return None;
        }
        let opener = self.root_node().descendant_for_byte_range(body, body + 1)?;
        if opener.is_named() || opener.is_missing() || opener.start_byte() != body {
            return None;
        }
        let end = opener.end_position();
        if !self
            .source_row(end.row)?
            .get(end.column..)?
            .trim()
            .is_empty()
        {
            return None;
        }
        let mut units = self.collect_diff_units(start..opener.end_byte(), true)?;
        let unit = units.pop()?;
        (units.is_empty() && unit.subject == declaration.name).then_some(unit)
    }

    fn collect_diff_units(
        &self,
        bytes: Range<usize>,
        signature: bool,
    ) -> Option<Vec<DiffUnit<'_>>> {
        let source = self.source().text();
        let mut rest = source.get(bytes.clone())?;
        let mut units = Vec::new();
        let root = self.root_node();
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
                self.line.partition_point(|offset| *offset < bytes.end)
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
                leading_comments: self.leading_comments(node),
                lines: first..end,
                tokens,
            });
            rest = &source[node.end_byte().min(bytes.end)..bytes.end];
        }
        Some(units)
    }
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
