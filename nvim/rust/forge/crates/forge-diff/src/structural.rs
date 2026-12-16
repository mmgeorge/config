//! Match complete syntax units inside one raw edit, then project changed leaves onto new rows.
use crate::intraline::{InlineRemoval, IntralinePolicy, LineComparison, hunk_lines};
use crate::raw::RawDiff;
use forge_syntax::syntax::{DiffToken, DiffUnit, HighlightedSource};
use imara_diff::{Algorithm, Diff, InternedInput};
use std::ops::Range;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Change {
    Preserved,
    Added,
    Removed,
    Insertion,
    Deletion,
    Substitution,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct StructuralRow {
    pub old: Range<usize>,
    pub new: Range<usize>,
    pub change: Change,
}

/// Return comparisons in raw removal-then-addition order. An absent result
/// delegates the complete hunk to the ordinary line matcher.
pub fn compare(
    diff: &RawDiff,
    index: usize,
    before: &HighlightedSource,
    after: &HighlightedSource,
    scope: Option<&crate::semantic_view::SourceComparison>,
) -> Option<Vec<LineComparison>> {
    if before.language() != after.language()
        || before.source_identity() != diff.source().old.identity()
        || after.source_identity() != diff.source().new.identity()
    {
        return None;
    }
    let policy = IntralinePolicy::default();
    let (old, new) = hunk_lines(diff, index, policy).ok()?;
    policy.validate(&old, &new).ok()?;
    let hunk = &diff.hunks()[index];
    let left = before.diff_units(hunk.old_bytes.clone())?;
    let right = after.diff_units(hunk.new_bytes.clone())?;
    let mut rows = vec![LineComparison::default(); old.len() + new.len()];
    let (removed, added) = rows.split_at_mut(old.len());
    let mut next = 0;
    let mut matched = false;
    let mut remaining = policy.output_spans;
    for a in &left {
        if a.subject.is_empty() {
            continue;
        }
        let same = |b: &DiffUnit<'_>| a.kind == b.kind && a.subject == b.subject;
        if left.iter().filter(|b| same(b)).count() != 1 {
            continue;
        }
        let mut candidates = right.iter().enumerate().filter(|(_, b)| same(b));
        let Some((position, b)) = candidates.next() else {
            continue;
        };
        if candidates.next().is_some() || position < next {
            return None;
        }
        next = position + 1;
        if let Some(scope) = scope {
            // A combined row must stay in the same declaration and visibility
            // class on both sides, including after a cached Public projection.
            let class = |old, line| {
                (
                    scope.row_change(old, line),
                    scope.visible_source_line(old, line, crate::visibility::DiffVisibility::Public),
                )
            };
            let owner = class(true, a.lines.start);
            if !a.lines.clone().all(|line| class(true, line) == owner)
                || !b.lines.clone().all(|line| class(false, line) == owner)
            {
                return None;
            }
        }
        let range = b.lines.start - hunk.new_lines.start..b.lines.end - hunk.new_lines.start;
        let output = added.get_mut(range)?;
        let old_rows = removed
            .get_mut(a.lines.start - hunk.old_lines.start..a.lines.end - hunk.old_lines.start)?;
        if !project(before, after, a, b, old_rows, output, &mut remaining)? {
            // Keep formatting-only edits visible through the ordinary matcher.
            return None;
        }
        for row in old_rows.iter_mut().filter(|row| row.structural.is_none()) {
            row.inline = Some(Vec::new());
        }
        output[0].counterpart = old_rows
            .iter()
            .position(|row| row.inline.is_some())
            .map(|offset| a.lines.start + offset);
        matched = true;
    }
    matched.then_some(rows)
}

fn mark_delimiters(
    source: &HighlightedSource,
    unit: &DiffUnit<'_>,
    rows: &mut [LineComparison],
    changed: impl Fn(u32) -> bool,
) {
    for (line, row) in unit.lines.clone().zip(rows) {
        let Some(owner) = source.delimiter_owner(line) else {
            continue;
        };
        if !unit.lines.contains(&owner.start.0) || !unit.lines.contains(&owner.end.0) {
            continue;
        }
        let mut content = false;
        let mut delimiter_changed = false;
        for (index, token) in unit.tokens.iter().enumerate() {
            if token.row > owner.end.0 {
                break;
            }
            if !owner.contains(&(token.row, token.columns.start)) {
                continue;
            }
            if forge_syntax::syntax::delimiters_only(token.text) {
                delimiter_changed |= token.row == line && changed(index as u32);
            } else if changed(index as u32) {
                content = true;
            } else {
                content = false;
                break;
            }
        }
        row.whole_line_change = content && delimiter_changed;
    }
}

fn project(
    before: &HighlightedSource,
    after: &HighlightedSource,
    a: &DiffUnit<'_>,
    b: &DiffUnit<'_>,
    old_rows: &mut [LineComparison],
    rows: &mut [LineComparison],
    remaining: &mut usize,
) -> Option<bool> {
    let mut input = InternedInput::default();
    input.update_before(
        a.tokens
            .iter()
            .map(|token| (token.kind, token.text, token.initializer_call)),
    );
    input.update_after(
        b.tokens
            .iter()
            .map(|token| (token.kind, token.text, token.initializer_call)),
    );
    let diff = Diff::compute(Algorithm::Histogram, &input);
    mark_delimiters(before, a, old_rows, |index| diff.is_removed(index));
    mark_delimiters(after, b, rows, |index| diff.is_added(index));
    // Matching a statement determines its write range. It does not make a
    // multiline replacement readable as a single row of virtual text.
    if (a.lines.len() > 1 || b.lines.len() > 1)
        && diff.hunks().any(|edit| {
            !edit.before.is_empty()
                && !edit.after.is_empty()
                && a.tokens[edit.before.start as usize..edit.before.end as usize]
                    .iter()
                    .chain(&b.tokens[edit.after.start as usize..edit.after.end as usize])
                    .any(|token| !forge_syntax::syntax::delimiters_only(token.text))
        })
    {
        for (side, change) in [(old_rows, Change::Removed), (rows, Change::Added)] {
            for row in side {
                row.structural = Some(StructuralRow {
                    old: a.lines.clone(),
                    new: b.lines.clone(),
                    change,
                });
            }
        }
        return Some(true);
    }
    let mut old_counts = vec![0; old_rows.len()];
    for token in &a.tokens {
        old_counts[token.row - a.lines.start] += 1;
    }
    let mut changed = false;
    let mut preserved = vec![false; rows.len()];
    let mut previous = 0;
    let mut mark = |tokens: &[DiffToken<'_>]| {
        for token in tokens {
            preserved[token.row - b.lines.start] = true;
        }
    };
    for edit in diff.hunks() {
        changed = true;
        let start = edit.after.start as usize;
        let end = edit.after.end as usize;
        mark(&b.tokens[previous..start]);
        previous = end;
        let deleted = &a.tokens[edit.before.start as usize..edit.before.end as usize];
        for group in deleted.chunk_by(|left, right| left.row == right.row) {
            let first = group.first()?;
            let last = group.last()?;
            let offset = first.row - a.lines.start;
            if old_rows[offset].whole_line_change
                || old_counts[offset] == group.len()
                    && (start == end || first.row != deleted[0].row)
            {
                old_rows[offset].structural = Some(StructuralRow {
                    old: a.lines.clone(),
                    new: b.lines.clone(),
                    change: Change::Removed,
                });
                continue;
            }
            let (row, column) = if start == end
                && start > 0
                && edit.before.start > 0
                && a.tokens[edit.before.start as usize - 1].row == first.row
            {
                let token = &b.tokens[start - 1];
                (token.row, token.columns.end)
            } else if let Some(token) = b.tokens.get(start) {
                (token.row, token.columns.start)
            } else {
                let token = b.tokens.last()?;
                (token.row, token.columns.end)
            };
            let text = before
                .source_row(first.row)?
                .get(first.columns.start..last.columns.end)?
                .to_owned();
            *remaining = remaining.checked_sub(1)?;
            rows[row - b.lines.start]
                .inline
                .get_or_insert_default()
                .push(InlineRemoval { column, text });
        }
        for group in b.tokens[start..end].chunk_by(|l, r| l.row == r.row) {
            *remaining = remaining.checked_sub(1)?;
            let first = group.first()?;
            rows[first.row - b.lines.start]
                .spans
                .push(first.columns.start..group.last()?.columns.end);
        }
    }
    mark(&b.tokens[previous..]);
    for (row, kept) in rows.iter_mut().zip(preserved) {
        let removed = row.inline.get_or_insert_default();
        let change = match (
            removed.is_empty(),
            row.spans.is_empty(),
            kept && !row.whole_line_change,
        ) {
            (true, true, _) => Change::Preserved,
            (true, false, false) => {
                row.spans.clear();
                Change::Added
            }
            (true, false, true) => Change::Insertion,
            (false, true, _) => Change::Deletion,
            (false, false, _) => Change::Substitution,
        };
        row.structural = Some(StructuralRow {
            old: a.lines.clone(),
            new: b.lines.clone(),
            change,
        });
    }
    Some(changed)
}
