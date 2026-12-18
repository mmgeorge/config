//! Whole-line anchors for query packs without a declaration outline.
//! Compare immediate siblings only. An ambiguous owner also excludes its descendants.

use std::collections::HashMap;
use std::ops::Range;

use super::{Kind, Role, Unit};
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
    let old = before.units(budget)?;
    let new = after.units(budget)?;
    let mut pending = vec![(0..old.len(), 0..new.len())];
    let mut pairs = Vec::new();
    while let Some((left, right)) = pending.pop() {
        let a = siblings(before.source().text(), &old, left, budget)?;
        let b = siblings(after.source().text(), &new, right, budget)?;
        for (key, index) in a {
            budget.check().map_err(stop_error)?;
            let (Some(i), Some(&Some(j))) = (index, b.get(&key)) else {
                continue;
            };
            let (left, right) = (&old[i], &new[j]);
            if key.2.is_some()
                && let (Some(old), Some(new)) = (lines(before, left), lines(after, right))
                && !crosses_indent_change(before, &old, after, &new)
            {
                pairs.push(StatementPair { old, new });
            }
            if i + 1 < left.subtree_end && j + 1 < right.subtree_end {
                pending.push((i + 1..left.subtree_end, j + 1..right.subtree_end));
            }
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

fn siblings<'a>(
    text: &'a str,
    units: &[Unit],
    range: Range<usize>,
    budget: &WorkBudget,
) -> Result<HashMap<Key<'a>, Option<usize>>, SyntaxError> {
    let mut index = HashMap::new();
    let mut i = range.start;
    while i < range.end {
        budget.check().map_err(stop_error)?;
        let unit = &units[i];
        // Skip sequences and their descendants. Position alone cannot identify a record.
        if matches!(unit.kind, Kind::Object | Kind::Field | Kind::Binding | Kind::Function | Kind::Type) {
            let name = unit.subject.as_ref().map(|bytes| &text[bytes.clone()]);
            index.entry((unit.kind, unit.role, name)).and_modify(|slot| *slot = None).or_insert(Some(i));
        }
        i = unit.subtree_end;
    }
    Ok(index)
}

fn lines(source: &ParsedSource, unit: &Unit) -> Option<Range<usize>> {
    let first = source.line.partition_point(|&offset| offset <= unit.bytes.start) - 1;
    let end = source.line.partition_point(|&offset| offset < unit.bytes.end);
    let prefix = source.source_row(first)?.get(..unit.bytes.start - source.line[first])?;
    let suffix = source.source_row(end - 1)?.get(unit.bytes.end - source.line[end - 1]..)?;
    (prefix.trim().is_empty() && matches!(suffix.trim(), "" | "," | ";")).then_some(first..end)
}
