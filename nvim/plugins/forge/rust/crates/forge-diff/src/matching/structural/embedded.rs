//! Lift local comparisons into the parent's unchanged raw hunk boundaries.
use std::ops::Range;

use forge_syntax::{
    source::{Representation, SourceSide, SourceVersion},
    syntax::normalized::{Embedded, Text, Unit},
};

use crate::{
    comparison::{
        ComparisonError,
        state::{ComparisonContext, ComparisonState},
    },
    intraline::{IntralinePolicy, LineComparison},
    source::{DocumentPair, PairId},
};

/// Compare text in the owning document and recurse only into corresponding children.
pub(super) fn resolve(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    let Some(roots) = context.roots() else {
        return Ok(());
    };
    let units = &state.affected.units;
    if !units[0].iter().any(|unit| unit.text.is_some()) {
        return Ok(());
    }
    let raw = &state.raw;
    let docs = context.container == Some(Text::Documentation);
    let [before, after] = [0, 1].map(|side| Embedded::collect(roots[side], &units[side], docs));
    for (index, hunk) in raw.hunks().iter().enumerate() {
        context.check()?;
        if hunk.old_lines.is_empty() || hunk.new_lines.is_empty() {
            continue;
        }
        let decision = &mut state.decisions.hunks[index];
        if let Some(rows) = text_rows(raw, hunk, units) {
            decision.structural = Some(rows);
        }
    }
    for left in before {
        context.check()?;
        let line = raw.opposite_line(left.first, SourceSide::Old);
        let Ok(position) = after.binary_search_by_key(&line, |child| child.first) else {
            continue;
        };
        let right = &after[position];
        if left.kind != right.kind
            || left.language != right.language
            || left.source == right.source
            || raw.opposite_line(right.first, SourceSide::New) != left.first
            || left.source.len() >= raw.source().old().bytes().len()
            || right.source.len() >= raw.source().new_side().bytes().len()
        {
            continue;
        }
        let version = |child: &Embedded| {
            SourceVersion::new(child.source.as_bytes().to_vec(), Representation::Raw)
                .map_err(crate::engine::EngineError::Partition)
        };
        let pair = DocumentPair::Both(version(&left)?, version(right)?);
        let nested = crate::engine::embedded(context, pair, left.language, left.kind)?;
        let child = &nested.files[&PairId(0)];
        for (child_index, change) in child.hunks().iter().enumerate() {
            context.check()?;
            let old = shift(&change.old_lines, left.first);
            let new = shift(&change.new_lines, right.first);
            let index = raw
                .hunks()
                .partition_point(|h| h.old_lines.end <= old.start);
            let Some(hunk) = raw.hunks().get(index) else {
                continue;
            };
            // If alignment differs, retain the parent edit rather than hiding unrelated rows.
            if old != hunk.old_lines || new != hunk.new_lines || old.is_empty() || new.is_empty() {
                continue;
            }
            let decision = &nested.rows[&PairId(0)].hunks[child_index];
            if let Some(rows) = &decision.structural
                && let Some(mapped) = translate(rows, change, &left, right, roots[0])
            {
                state.decisions.hunks[index].structural = Some(mapped);
            }
        }
    }
    Ok(())
}

fn shift(range: &Range<usize>, first: usize) -> Range<usize> {
    range.start + first..range.end + first
}

fn translate(
    rows: &[LineComparison],
    change: &crate::RawHunk,
    left: &Embedded,
    right: &Embedded,
    parent: &forge_syntax::syntax::ParsedSource,
) -> Option<Vec<LineComparison>> {
    let (old, new) = (&change.old_lines, &change.new_lines);
    let mut result = rows.to_vec();
    for (row, (child, other, line)) in result.iter_mut().zip(
        old.clone()
            .map(|line| (left, right, line))
            .chain(new.clone().map(|line| (right, left, line))),
    ) {
        let column = *child.columns.get(line)?;
        for span in &mut row.spans {
            *span = shift(span, column);
        }
        for part in row.inline.iter_mut().flatten() {
            let origin = part.old_line.or(row.counterpart)?;
            part.old_column += left.columns.get(origin)?;
            part.old_line = Some(origin + left.first);
            part.column += column;
            let line = parent.source_row(origin + left.first)?;
            let text = line.get(part.old_column..part.old_column + part.text.len())?;
            if text != part.text.as_str() {
                return None;
            }
            part.text = parent.source().view(text)?;
        }
        if let Some(counterpart) = &mut row.counterpart {
            *counterpart += other.first;
        }
        if let Some(unit) = &mut row.structural {
            if unit.old.start < old.start
                || unit.old.end > old.end
                || unit.new.start < new.start
                || unit.new.end > new.end
            {
                return None;
            }
            unit.old = shift(&unit.old, left.first);
            unit.new = shift(&unit.new, right.first);
        }
    }
    Some(result)
}

fn text_rows(
    raw: &crate::RawDiff,
    hunk: &crate::RawHunk,
    units: &[std::sync::Arc<[Unit]>; 2],
) -> Option<Vec<LineComparison>> {
    let original = raw.source().old();
    let revised = raw.source().new_side();
    let policy = IntralinePolicy::default();
    policy
        .validate_counts(hunk.old_lines.len(), hunk.new_lines.len())
        .ok()?;
    if hunk.old_bytes.len() + hunk.new_bytes.len() > policy.input_bytes {
        return None;
    }
    let mut rows = None;
    let mut remaining = IntralinePolicy::default().output_spans;
    for role in [Text::Prose, Text::Heading, Text::Header, Text::Row] {
        let unique = |side: usize, range: &Range<usize>| {
            let first = units[side].partition_point(|unit| unit.bytes.start < range.start);
            let mut items = units[side][first..]
                .iter()
                .take_while(|unit| unit.bytes.start < range.end)
                .filter(|unit| unit.text == Some(role) && unit.bytes.end <= range.end);
            let unit = items.next()?;
            items.next().is_none().then_some(unit.bytes.clone())
        };
        let Some(a) = unique(0, &hunk.old_bytes) else {
            continue;
        };
        let Some(b) = unique(1, &hunk.new_bytes) else {
            continue;
        };
        let old = original.text()[a.clone()].trim_end_matches(['\r', '\n']);
        let new = revised.text()[b.clone()].trim_end_matches(['\r', '\n']);
        if old.contains('\n') || new.contains('\n') {
            if role == Text::Prose
                && a == hunk.old_bytes
                && b == hunk.new_bytes
                && old.split_whitespace().eq(new.split_whitespace())
            {
                let mut rows =
                    vec![LineComparison::default(); hunk.old_lines.len() + hunk.new_lines.len()];
                for row in &mut rows {
                    row.inline = Some(Vec::new());
                }
                for row in &mut rows[hunk.old_lines.len()..] {
                    row.structural = Some(crate::StructuralRow {
                        old: hunk.old_lines.clone(),
                        new: hunk.new_lines.clone(),
                        change: crate::StructuralChange::Preserved,
                    });
                }
                rows[hunk.old_lines.len()].counterpart = Some(hunk.old_lines.start);
                return Some(rows);
            }
            continue;
        }
        if old == new {
            continue;
        }
        if role != Text::Header && !related(old, new) {
            continue;
        }
        let position = |text: &str, start: usize, line: usize, byte: usize| {
            let prefix = &text[start..byte];
            (
                line + prefix.bytes().filter(|&b| b == b'\n').count(),
                prefix.rsplit('\n').next().unwrap_or("").len(),
            )
        };
        let (i, x) = position(
            original.text(),
            hunk.old_bytes.start,
            hunk.old_lines.start,
            a.start,
        );
        let (j, y) = position(
            revised.text(),
            hunk.new_bytes.start,
            hunk.new_lines.start,
            b.start,
        );
        let comparison =
            super::compare_fragments(original, (old, x), (new, y), i, j, &mut remaining)?;
        let rows = rows.get_or_insert_with(|| {
            vec![LineComparison::default(); hunk.old_lines.len() + hunk.new_lines.len()]
        });
        rows[i - hunk.old_lines.start].inline = Some(Vec::new());
        rows[hunk.old_lines.len() + j - hunk.new_lines.start] = comparison;
    }
    rows
}

fn related(old: &str, new: &str) -> bool {
    let words = |c: char| !c.is_alphanumeric();
    let a = old
        .split(words)
        .filter(|w| !w.is_empty())
        .collect::<Vec<_>>();
    let b = new
        .split(words)
        .filter(|w| !w.is_empty())
        .collect::<Vec<_>>();
    let prefix = a.iter().zip(&b).take_while(|(a, b)| a == b).count();
    let suffix = a[prefix..]
        .iter()
        .rev()
        .zip(b[prefix..].iter().rev())
        .take_while(|(a, b)| a == b)
        .count();
    let shared = prefix + suffix;
    shared >= 2 && shared * 4 >= a.len().min(b.len())
}
