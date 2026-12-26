use std::collections::BTreeSet;
use std::ops::Range;

use super::{HighlightedSource, SyntaxFamily, SyntaxRange};
use tree_sitter::{Node, Point};

/// Describes structural context in zero-based coordinates of one immutable source version.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct HunkContext {
    pub label: String,
    pub scope: SyntaxRange,
    pub ancestor: Vec<SyntaxRange>,
    pub before: Vec<usize>,
    pub after: Vec<usize>,
}

impl HighlightedSource {
    /// Find the rows following a standalone annotation through its owner's header.
    /// A leading sibling can precede every named scope in the file.
    pub fn forward_context(&self, row: usize) -> Option<Range<usize>> {
        let anchor = self
            .context_captures_intersecting_rows(row, row + 1)
            .find(|capture| {
                capture.family == SyntaxFamily::Context
                    && capture.name.as_ref() == "context.leading"
                    && final_row(capture.range) >= row
            })?;
        let root = self.context_tree_for(anchor)?.root_node();
        let mut node =
            root.named_descendant_for_byte_range(anchor.range.start_byte, anchor.range.end_byte)?;
        let start = node.start_position();
        let indent = self.source_row(start.row)?.get(..start.column)?;
        if !indent.trim().is_empty() {
            return None;
        }

        // Walk direct siblings only. A closing delimiter cannot own a comment.
        loop {
            let next = node.next_sibling().or_else(|| {
                let parent = node.parent()?;
                self.context_captures_intersecting_rows(start.row, start.row + 1)
                    .any(|capture| {
                        capture.family == SyntaxFamily::Context
                            && capture.tree == anchor.tree
                            && capture.name.as_ref() == "context.wrapper"
                            && capture.range.start_byte == parent.start_byte()
                            && capture.range.end_byte == parent.end_byte()
                    })
                    .then(|| parent.next_sibling())?
            })?;
            let end = node.end_position();
            let position = next.start_position();
            if node.has_error()
                || next.has_error()
                || next.is_missing()
                || position.row != end.row + usize::from(end.column != 0)
                || self.source_row(position.row)?.get(..position.column)? != indent
            {
                return None;
            }
            let captures = || {
                self.context_captures_intersecting_rows(position.row, position.row + 1)
                    .filter(|capture| {
                        capture.family == SyntaxFamily::Context && capture.tree == anchor.tree
                    })
            };
            if captures().any(|capture| {
                capture.name.as_ref() == "context.leading"
                    && capture.range.start_byte == next.start_byte()
                    && capture.range.end_byte == next.end_byte()
            }) {
                node = next;
                continue;
            }
            // Some grammars place decorators inside the declaration before its keyword.
            if !next.is_named()
                && !captures().any(|capture| {
                    matches!(capture.name.as_ref(), "scope" | "context.wrapper")
                        && Some(capture.range.start_byte)
                            == next.parent().map(|parent| parent.start_byte())
                        && capture.range.start.row <= start.row
                })
            {
                return None;
            }
            let last = captures()
                .find(|capture| {
                    capture.name.as_ref() == "context.parameters"
                        && capture.range.start.row == position.row
                })
                .map_or(position.row, |capture| final_row(capture.range));
            return Some(row + 1..last + 1);
        }
    }

    /// Finds parent boundaries and nearby siblings in the same parsed source used for highlights.
    /// Display grouping can use scope relationships without changing raw edit identities.
    pub fn hunk_context(&self, row: usize) -> Option<HunkContext> {
        let line = self.source_row(row)?;
        let content = self.line.get(row)? + line.len() - line.trim_start().len();
        let mut scope: Vec<_> = self
            .context_captures_intersecting_rows(row, row + 1)
            .filter(|capture| {
                capture.family == SyntaxFamily::Context && capture.name.as_ref() == "scope"
            })
            .filter(|capture| {
                capture.range.start.row <= row
                    && final_row(capture.range) >= row
                    && capture.range.end_byte > content
            })
            .collect();
        scope.sort_by_key(|capture| {
            (
                capture.range.end_byte - capture.range.start_byte,
                std::cmp::Reverse(capture.tree),
            )
        });
        let selected = *scope.first()?;
        // Adjacent siblings can both intersect a line. HTML void elements
        // can end in the indentation before the next opening tag.
        scope.retain(|capture| {
            capture.tree == selected.tree
                && capture.range.start_byte <= selected.range.start_byte
                && capture.range.end_byte >= selected.range.end_byte
        });
        scope.truncate(3);
        let mut names = Vec::new();
        for scope in scope.iter().rev() {
            let scope_end = final_row(scope.range) + 1;
            let header_end = scope.range.start.row.saturating_add(16).min(scope_end);
            let find_name = |start_row: usize, end_row: usize| {
                self.context_captures_intersecting_rows(start_row, end_row)
                    .filter(|capture| {
                        capture.family == SyntaxFamily::Context
                            && capture.name.as_ref() == "scope.name"
                            && capture.tree == scope.tree
                            && capture.range.start_byte >= scope.range.start_byte
                            && capture.range.end_byte <= scope.range.end_byte
                    })
                    .min_by_key(|capture| capture.range.start_byte)
            };
            if let Some(name) = find_name(scope.range.start.row, header_end).or_else(|| {
                (header_end < scope_end)
                    .then(|| find_name(header_end, scope_end))
                    .flatten()
            }) {
                names.push(
                    self.source()
                        .text()
                        .get(name.range.start_byte..name.range.end_byte)?
                        .to_owned(),
                );
            }
        }
        if names.is_empty() {
            return None;
        }
        let root = self.context_tree_for(selected)?.root_node();
        let mut node = row_node(root, &self.line, self.source().text(), row)?;
        let target_parent = node.parent();
        let mut before = BTreeSet::new();
        let mut after = BTreeSet::new();
        before.insert(selected.range.start.row);
        after.insert(final_row(selected.range));
        loop {
            if node.start_byte() < selected.range.start_byte
                || node.end_byte() > selected.range.end_byte
            {
                break;
            }
            if node.start_position().row < row {
                before.insert(node.start_position().row);
            }
            let end = node.end_position();
            let end_row = end.row.saturating_sub(usize::from(
                end.column == 0 && end.row > node.start_position().row,
            ));
            if end_row > row {
                after.insert(end_row);
            }
            let Some(parent) = node.parent() else {
                break;
            };
            node = parent;
        }
        for direction in [-1isize, 1] {
            for distance in 1..=3 {
                let Some(neighbor) = row.checked_add_signed(direction * distance) else {
                    break;
                };
                if neighbor < selected.range.start.row || neighbor > final_row(selected.range) {
                    break;
                }
                let Some(node) = row_node(root, &self.line, self.source().text(), neighbor) else {
                    break;
                };
                if node.parent() != target_parent {
                    break;
                }
                if direction < 0 {
                    before.insert(neighbor);
                } else {
                    after.insert(neighbor);
                }
            }
        }
        let ancestor: Vec<_> = scope.iter().skip(1).map(|scope| scope.range).collect();
        for ancestor in &ancestor {
            before.insert(ancestor.start.row);
            after.insert(final_row(*ancestor));
        }
        before.retain(|candidate| *candidate < row);
        after.retain(|candidate| *candidate > row);
        Some(HunkContext {
            label: names.join("."),
            scope: selected.range,
            ancestor,
            before: before.into_iter().collect(),
            after: after.into_iter().collect(),
        })
    }
}

fn final_row(range: SyntaxRange) -> usize {
    range.end.row.saturating_sub(usize::from(
        range.end.column == 0 && range.end.row > range.start.row,
    ))
}

fn row_node<'tree>(
    root: Node<'tree>,
    line: &[usize],
    source: &str,
    row: usize,
) -> Option<Node<'tree>> {
    let start = *line.get(row)?;
    let end = line.get(row + 1).copied().unwrap_or(source.len());
    let text = source.get(start..end)?.trim_end();
    if text.is_empty() {
        return None;
    }
    let column = text.len() - text.trim_start().len();
    let mut node = root
        .named_descendant_for_point_range(Point::new(row, column), Point::new(row, text.len()))?;
    while let Some(parent) = node.parent() {
        if parent.start_position().row != row || parent.end_position().row != row {
            break;
        }
        node = parent;
    }
    Some(node)
}
