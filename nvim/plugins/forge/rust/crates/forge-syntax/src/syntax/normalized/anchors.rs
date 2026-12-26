//! Whole-line anchors for query packs without a declaration outline.
//! Compare immediate siblings only. An ambiguous owner also excludes its descendants.

use std::collections::HashMap;
use std::ops::Range;

use super::{Kind, Role, SyntaxNode, SyntaxView};
use crate::syntax::service::stop_error;
use crate::syntax::{ParsedSource, StatementPair, SyntaxError};
use crate::workers::WorkBudget;

type Key<'a> = (Kind, Role, Option<&'a str>);

pub(in crate::syntax) fn pairs(
    before: &ParsedSource,
    after: &ParsedSource,
    budget: &WorkBudget,
) -> Result<Vec<StatementPair>, SyntaxError> {
    budget.check().map_err(stop_error)?;
    if before.root_node().has_error() || after.root_node().has_error() {
        return Ok(Vec::new());
    }
    let Some(old_view) = SyntaxView::new(before, None, budget)? else {
        return Ok(Vec::new());
    };
    let Some(new_view) = SyntaxView::new(after, None, budget)? else {
        return Ok(Vec::new());
    };
    let mut pending = vec![(old_view.root(), new_view.root())];
    let mut pairs = Vec::new();
    while let Some((left_parent, right_parent)) = pending.pop() {
        let a = siblings(before.source().text(), left_parent, budget)?;
        let b = siblings(after.source().text(), right_parent, budget)?;
        for (key, left_opt) in a {
            budget.check().map_err(stop_error)?;
            let (Some(left), Some(&Some(right))) = (left_opt, b.get(&key)) else {
                continue;
            };
            if key.2.is_some()
                && let (Some(old), Some(new)) =
                    (lines(before, left.bytes()), lines(after, right.bytes()))
                && !crosses_indent_change(before, &old, after, &new)
            {
                pairs.push(StatementPair { old, new });
            }
            pending.push((left, right));
        }
    }
    Ok(pairs)
}

// An indented sibling can become the last child of the preceding field.
// Keep comparing its siblings, but don't split the same line across two edits.
fn crosses_indent_change(
    before: &ParsedSource,
    old: &Range<usize>,
    after: &ParsedSource,
    new: &Range<usize>,
) -> bool {
    let (outside, inside) = match old.len().cmp(&new.len()) {
        std::cmp::Ordering::Less => (before.source_row(old.end), after.source_row(new.end - 1)),
        std::cmp::Ordering::Greater => (after.source_row(new.end), before.source_row(old.end - 1)),
        std::cmp::Ordering::Equal => return false,
    };
    matches!((outside, inside), (Some(a), Some(b))
        if a.len() < b.len() && !a.trim_start().is_empty() && a.trim_start() == b.trim_start())
}

fn siblings<'a, 'tree>(
    text: &'a str,
    parent: SyntaxNode<'tree>,
    budget: &WorkBudget,
) -> Result<HashMap<Key<'a>, Option<SyntaxNode<'tree>>>, SyntaxError> {
    let mut index = HashMap::new();
    let mut error = None;
    parent.visit_semantic_children(|child| {
        if error.is_some() {
            return;
        }
        if let Err(stop) = budget.check() {
            error = Some(stop_error(stop));
            return;
        }
        let (kind, role, subject, _) = child.summary();
        // Skip sequences and their descendants. Position alone cannot identify a record.
        if matches!(
            kind,
            Kind::Object | Kind::Field | Kind::Binding | Kind::Function | Kind::Type
        ) {
            let name = subject.as_ref().map(|bytes| &text[bytes.clone()]);
            index
                .entry((kind, role, name))
                .and_modify(|slot| *slot = None)
                .or_insert(Some(child));
        }
    });
    if let Some(err) = error {
        return Err(err);
    }
    Ok(index)
}

fn lines(source: &ParsedSource, bytes: Range<usize>) -> Option<Range<usize>> {
    let first = source.line.partition_point(|&offset| offset <= bytes.start) - 1;
    let end = source.line.partition_point(|&offset| offset < bytes.end);
    let prefix = source
        .source_row(first)?
        .get(..bytes.start - source.line[first])?;
    let suffix = source
        .source_row(end - 1)?
        .get(bytes.end - source.line[end - 1]..)?;
    (prefix.trim().is_empty() && matches!(suffix.trim(), "" | "," | ";")).then_some(first..end)
}
