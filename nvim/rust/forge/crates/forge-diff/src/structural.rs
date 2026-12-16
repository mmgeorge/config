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
    if let Some(rows) = reflowed_signatures(diff, index, before, after, scope, &old, &new) {
        return Some(rows);
    }
    if let Some(rows) = reindented_comment(before, after, hunk, &old, &new) {
        return Some(rows);
    }
    let mut remaining = policy.output_spans;
    if scope.is_none()
        && old.len() == 1
        && new.len() == 1
        && let Some(comparison) = comment_line(
            before,
            after,
            hunk.old_lines.start,
            hunk.new_lines.start,
            &mut remaining,
        )
    {
        return Some(vec![
            LineComparison {
                inline: Some(Vec::new()),
                ..Default::default()
            },
            comparison,
        ]);
    }
    let left = before.diff_units(hunk.old_bytes.clone())?;
    let right = after.diff_units(hunk.new_bytes.clone())?;
    let mut rows = vec![LineComparison::default(); old.len() + new.len()];
    let (removed, added) = rows.split_at_mut(old.len());
    let mut next = 0;
    let mut matched = false;
    for a in &left {
        if a.subject.is_empty() {
            continue;
        }
        let same = |b: &DiffUnit<'_>| a.kind == b.kind && a.subject == b.subject;
        if left.iter().filter(|b| same(b)).count() != 1 {
            continue;
        }
        let renamed = !right.iter().any(same) && a.callback.is_some();
        let same_call = |b: &DiffUnit<'_>| a.kind == b.kind && a.callback == b.callback;
        if renamed && left.iter().filter(|b| same_call(b)).count() != 1 {
            continue;
        }
        let mut candidates = right
            .iter()
            .enumerate()
            .filter(|(_, b)| if renamed { same_call(b) } else { same(b) });
        let Some((position, b)) = candidates.next() else {
            continue;
        };
        if renamed
            && ((a.lines.len() == 1) == (b.lines.len() == 1)
                || left
                    .iter()
                    .any(|other| other.kind == b.kind && other.subject == b.subject))
        {
            continue;
        }
        if candidates.next().is_some() || position < next {
            return None;
        }
        next = position + 1;
        // Flattened leaf alignment can transfer an inner list's closing brace
        // to the end of an outer call. Keep the two owners distinct by using
        // the opener-aware line matcher when the unit's closing row changes.
        let last_old = a.lines.end - 1;
        let last_new = b.lines.end - 1;
        if before.source_row(last_old)?.trim() != after.source_row(last_new)?.trim()
            && before.closing_list_anchor(last_old).is_some()
            && after.closing_list_anchor(last_new).is_some()
        {
            return None;
        }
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
        if scope.is_none()
            && !a.leading_comments.is_empty()
            && !b.leading_comments.is_empty()
            && a.leading_comments.start >= hunk.old_lines.start
            && b.leading_comments.start >= hunk.new_lines.start
        {
            for (left, right) in a.leading_comments.clone().zip(b.leading_comments.clone()) {
                let comparison =
                    comment_line(before, after, left, right, &mut remaining).or_else(|| {
                        moved_line(
                            before.source_row(left)?,
                            after.source_row(right)?,
                            left,
                            right,
                            &mut remaining,
                        )
                    })?;
                removed[left - hunk.old_lines.start].inline = Some(Vec::new());
                added[right - hunk.new_lines.start] = comparison;
            }
        }
    }
    matched.then_some(rows)
}

fn reindented_comment(
    before: &HighlightedSource,
    after: &HighlightedSource,
    hunk: &crate::raw::RawHunk,
    old: &[&str],
    new: &[&str],
) -> Option<Vec<LineComparison>> {
    let (left, old_indent) = before.block_comment_layout(hunk.old_lines.start)?;
    let (right, new_indent) = after.block_comment_layout(hunk.new_lines.start)?;
    if old_indent == new_indent || left.len() != right.len() || old.len() != new.len()
        || hunk.old_lines.end > left.end || hunk.new_lines.end > right.end
        || hunk.old_lines.start - left.start != hunk.new_lines.start - right.start
    {
        return None;
    }

    let mut rows = vec![LineComparison::default(); old.len() + new.len()];
    for (offset, (original, current)) in old.iter().zip(new).enumerate() {
        if original.strip_prefix(old_indent)? != current.strip_prefix(new_indent)? {
            return None;
        }
        let old_line = hunk.old_lines.start + offset;
        let new_line = hunk.new_lines.start + offset;
        let comparison = LineComparison {
            inline: Some(Vec::new()),
            structural: Some(StructuralRow {
                old: old_line..old_line + 1,
                new: new_line..new_line + 1,
                change: Change::Preserved,
            }),
            ..Default::default()
        };
        rows[offset] = LineComparison { counterpart: Some(new_line), ..comparison.clone() };
        rows[old.len() + offset] = LineComparison { counterpart: Some(old_line), ..comparison };
    }
    Some(rows)
}

fn reflowed_signatures(
        diff: &RawDiff,
        index: usize,
        before: &HighlightedSource,
        after: &HighlightedSource,
        scope: Option<&crate::semantic_view::SourceComparison>,
        old: &[&str],
        new: &[&str],
    ) -> Option<Vec<LineComparison>> {
        let hunk = &diff.hunks()[index];
        fn signatures(source: &HighlightedSource, lines: Range<usize>, end: usize) -> Vec<DiffUnit<'_>> {
            lines.filter_map(|row| source.signature_unit(row, end)).collect::<Vec<_>>()
        }
        let left = signatures(before, hunk.old_lines.clone(), hunk.old_bytes.end);
        if left.is_empty() { return None; }
        let right = signatures(after, hunk.new_lines.clone(), hunk.new_bytes.end);
        let mut matched = Vec::new();
        for a in &left {
            let same = |unit: &DiffUnit<'_>| unit.kind == a.kind && unit.subject == a.subject;
            if left.iter().filter(|unit| same(unit)).count() != 1 { continue; }
            let mut partners = right.iter().filter(|unit| same(unit));
            let Some(b) = partners.next() else { continue };
            if partners.next().is_some() || (a.lines.len() == 1) == (b.lines.len() == 1) { continue; }
            if let Some(scope) = scope {
                let class = |old, row| (scope.row_change(old, row),
                    scope.visible_source_line(old, row, crate::visibility::DiffVisibility::Public));
                let owner = class(true, a.lines.start);
                if !a.lines.clone().all(|row| class(true, row) == owner)
                    || !b.lines.clone().all(|row| class(false, row) == owner) { continue; }
            }
            matched.push((a, b));
        }
        if matched.is_empty() { return None; }
        let mut output = vec![LineComparison::default(); old.len() + new.len()];
        let (removed, added) = output.split_at_mut(old.len());
        let mut consumed = (0, 0);
        let mut remaining = IntralinePolicy::default().output_spans;
        // Partition both sources before matching. No row in a claimed signature
        // is eligible for a second match in an adjacent gap.
        for pair in matched.into_iter().map(Some).chain([None]) {
            let (end_old, end_new) = pair.map_or((old.len(), new.len()), |(a, b)|
                (a.lines.start - hunk.old_lines.start, b.lines.start - hunk.new_lines.start));
            let old_gap = old.get(consumed.0..end_old)?;
            let new_gap = new.get(consumed.1..end_new)?;
            if !old_gap.is_empty() && !new_gap.is_empty() {
                for matched in crate::line_matching::match_lines(Default::default(), old_gap, new_gap).ok()? {
                    let i = consumed.0 + matched.old;
                    let j = consumed.1 + matched.new;
                    added[j] = compare_fragments((old[i], 0), (new[j], 0), hunk.old_lines.start + i, hunk.new_lines.start + j, &mut remaining)?;
                    removed[i].inline = Some(Vec::new());
                }
            }
            let Some((a, b)) = pair else { break };
            consumed = (end_old + a.lines.len(), end_new + b.lines.len());
            let left = &mut removed[end_old..consumed.0];
            let right = &mut added[end_new..consumed.1];
            project(before, after, a, b, left, right, &mut remaining)?;
            for row in left.iter_mut().filter(|row| row.structural.is_none()) {
                row.inline = Some(Vec::new());
            }
            right[0].counterpart = Some(a.lines.start);
        }
    Some(output)
}

/// Compare comments at a moved owner's destination. Both original edits remain
/// independently addressable while the owner itself is visible at both sites.
pub fn moved_comments(
    diff: &RawDiff,
    before: &HighlightedSource,
    after: &HighlightedSource,
) -> std::collections::BTreeMap<usize, LineComparison> {
    let mut output = std::collections::BTreeMap::new();
    if before.language() != after.language()
        || before.source_identity() != diff.source().old.identity()
        || after.source_identity() != diff.source().new.identity()
        || diff.hunks().len() < 2
    {
        return output;
    }
    let Ok(pairs) = before.comment_pairs(after) else {
        return output;
    };
    for pair in pairs {
        let old = diff
            .hunks()
            .partition_point(|h| h.old_lines.end <= pair.old.start);
        let new = diff
            .hunks()
            .partition_point(|h| h.new_lines.end <= pair.new.start);
        if old != new
            && diff.hunks().get(old).is_some_and(|h| {
                h.old_lines.contains(&pair.old.start) && h.old_lines.contains(&pair.old.end)
            })
            && diff.hunks().get(new).is_some_and(|h| {
                h.new_lines.contains(&pair.new.start) && h.new_lines.contains(&pair.new.end)
            })
        {
            let mut remaining = IntralinePolicy::default().output_spans;
            compare_comments(
                before,
                after,
                pair.old,
                pair.new,
                &mut remaining,
                &mut output,
            );
        }
    }
    output
}

/// Compare corresponding comment lines independently of the owning code.
pub(crate) fn compare_comments(
    before: &HighlightedSource,
    after: &HighlightedSource,
    old: Range<usize>,
    new: Range<usize>,
    remaining: &mut usize,
    output: &mut std::collections::BTreeMap<usize, LineComparison>,
) {
    for (left, right) in old.zip(new) {
        let Some(original) = before.source_row(left) else {
            continue;
        };
        let Some(current) = after.source_row(right) else {
            continue;
        };
        let Some(comparison) = comment_line(before, after, left, right, remaining)
            .or_else(|| moved_line(original, current, left, right, remaining))
        else {
            continue;
        };
        output.insert(right, comparison);
    }
}

fn comment_line(
    before: &HighlightedSource,
    after: &HighlightedSource,
    left: usize,
    right: usize,
    remaining: &mut usize,
) -> Option<LineComparison> {
    let old = before.comment_body(left)?;
    let new = after.comment_body(right)?;
    compare_fragments(
        (before.source_row(left)?.get(old.clone())?, old.start),
        (after.source_row(right)?.get(new.clone())?, new.start),
        left,
        right,
        remaining,
    )
}

/// Compare moved content in the new line's indentation and byte coordinates.
pub(crate) fn moved_line(
    original: &str,
    current: &str,
    old: usize,
    line: usize,
    remaining: &mut usize,
) -> Option<LineComparison> {
    let trimmed = current.trim_start();
    let old_indent = original.len() - original.trim_start().len();
    let original = original.trim_start();
    let indent = current.len() - trimmed.len();
    compare_fragments(
        (original, old_indent),
        (trimmed, indent),
        old,
        line,
        remaining,
    )
}

fn compare_fragments(
    (original, old_indent): (&str, usize),
    (trimmed, indent): (&str, usize),
    old: usize,
    line: usize,
    remaining: &mut usize,
) -> Option<LineComparison> {
    IntralinePolicy::default()
        .validate(&[original], &[trimmed])
        .ok()?;
    let mut spans = Vec::new();
    let mut removed = Vec::new();
    crate::intraline::compare_tokens(
        original,
        trimmed,
        remaining,
        &mut Vec::new(),
        &mut spans,
        Some(&mut removed),
    )
    .ok()?;
    for part in &mut removed {
        part.column += indent;
        part.old_line = Some(old);
        part.old_column += old_indent;
    }
    for range in &mut spans {
        range.start += indent;
        range.end += indent;
    }
    let change = match (removed.is_empty(), spans.is_empty()) {
        (true, true) => Change::Preserved,
        (true, false) => Change::Insertion,
        (false, true) => Change::Deletion,
        (false, false) => Change::Substitution,
    };
    Some(LineComparison {
        counterpart: Some(old),
        spans,
        inline: Some(removed),
        structural: Some(StructuralRow {
            old: old..old + 1,
            new: line..line + 1,
            change,
        }),
        ..Default::default()
    })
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
        let mut changed_content = false;
        let mut retained_content = false;
        let mut opener_changed = false;
        let mut delimiter_changed = false;
        for (index, token) in unit.tokens.iter().enumerate() {
            if token.row > owner.end.0 {
                break;
            }
            if !owner.contains(&(token.row, token.columns.start)) {
                continue;
            }
            if forge_syntax::syntax::delimiters_only(token.text) {
                opener_changed |= (token.row, token.columns.start) == owner.start && changed(index as u32);
                delimiter_changed |= token.row == line && changed(index as u32);
            } else if changed(index as u32) {
                changed_content = true;
            } else {
                retained_content = true;
            }
        }
        // A shared identifier inside a replacement does not preserve the old
        // block when its boundaries and body changed.
        row.whole_line_change = changed_content && delimiter_changed
            && (!retained_content || opener_changed);
    }
}

fn project<'source>(
    before: &HighlightedSource,
    after: &HighlightedSource,
    a: &DiffUnit<'source>,
    b: &DiffUnit<'source>,
    old_rows: &mut [LineComparison],
    rows: &mut [LineComparison],
    remaining: &mut usize,
) -> Option<bool> {
    let reflow = (a.lines.len() == 1) != (b.lines.len() == 1);
    let mut input = InternedInput::default();
    let same_call = a.initializer_call == b.initializer_call;
    let key = |token: &DiffToken<'source>, different_call: bool| {
        (
            token.kind,
            token.text,
            token.in_initializer_call.then_some(different_call),
            if reflow {
                token.punctuation_owner
            } else {
                None
            },
        )
    };
    input.update_before(a.tokens.iter().map(|token| key(token, false)));
    input.update_after(b.tokens.iter().map(|token| key(token, !same_call)));
    let diff = Diff::compute(Algorithm::Histogram, &input);
    mark_delimiters(before, a, old_rows, |index| diff.is_removed(index));
    mark_delimiters(after, b, rows, |index| diff.is_added(index));
    // A single source line can distribute its edits across the opposite
    // statement. Keep distinct initializer calls and two multiline bodies split.
    if (a.lines.len() > 1 || b.lines.len() > 1)
        && (!reflow || !same_call)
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
        if let ([old], [new]) = (deleted, &b.tokens[start..end])
            && a.subject != b.subject
            && old.text == a.subject
            && new.text == b.subject
            && old.kind.is_none()
            && new.kind.is_none()
            && let Some((removed, added)) = renamed_prefix(old.text, new.text)
        {
            *remaining = remaining.checked_sub(2)?;
            let row = &mut rows[new.row - b.lines.start];
            row.inline.get_or_insert_default().push(InlineRemoval {
                column: new.columns.start,
                old_line: Some(old.row),
                old_column: old.columns.start,
                text: removed.to_owned(),
            });
            row.spans
                .push(new.columns.start..new.columns.start + added.len());
            continue;
        }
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
            // A removed prefix belongs after the separator's whitespace.
            let prefix = a
                .tokens
                .get(edit.before.end as usize)
                .is_some_and(|next| next.row == last.row && next.columns.start == last.columns.end);
            let (row, column) = if start == end
                && !prefix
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
                .push(InlineRemoval {
                    column,
                    text,
                    old_line: Some(first.row),
                    old_column: first.columns.start,
                });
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

// Preserve a common identifier suffix only at a word boundary, never
// an incidental shared last letter. Columns are UTF-8 byte offsets.
fn renamed_prefix<'a>(old: &'a str, new: &'a str) -> Option<(&'a str, &'a str)> {
    let suffix = old
        .char_indices()
        .rev()
        .zip(new.chars().rev())
        .take_while(|((_, a), b)| a == b)
        .filter(|((_, c), _)| c.is_uppercase() || *c == '_')
        .map(|((index, _), _)| old.len() - index)
        .last()?;
    (suffix < old.len() && suffix < new.len())
        .then(|| (&old[..old.len() - suffix], &new[..new.len() - suffix]))
}
