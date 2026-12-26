//! Structural reflow of keyed collection entries.
use super::{Change, IntralinePolicy, LineComparison, StructuralRow, compare_fragments};
use forge_syntax::syntax::normalized::{Kind, Unit};
use std::{ops::Range, sync::Arc};

type Partitions = Vec<(Range<usize>, Range<usize>)>;

/// Pair complete fields by key before comparing their values. A single
/// ordered token diff would discard at least one side of an inversion.
pub(super) fn reordered_fields(
    diff: &crate::raw::RawDiff,
    index: usize,
    units: &[Arc<[Unit]>; 2],
) -> Option<(Vec<LineComparison>, Partitions)> {
    let hunk = &diff.hunks()[index];
    if hunk.old_lines.len() != 1 || hunk.new_lines.len() < 4 {
        return None;
    }
    let policy = IntralinePolicy::default();
    let (old, new) = crate::intraline::hunk_lines(diff, index, policy).ok()?;
    policy.validate(&old, &new).ok()?;
    let [first, entries @ .., last] = new.as_slice() else {
        return None;
    };
    let prefix = first.trim_end();
    let suffix = last.trim_start();
    if !prefix.ends_with('{')
        || !suffix.starts_with('}')
        || !old[0].starts_with(prefix)
        || !old[0].ends_with(suffix)
    {
        return None;
    }

    fn fields<'a>(units: &'a [Unit], range: &Range<usize>) -> Option<Vec<&'a Unit>> {
        let start = units.partition_point(|unit| unit.bytes.start < range.start);
        let fields: Vec<_> = units[start..]
            .iter()
            .take_while(|u| u.bytes.start < range.end)
            .filter(|u| u.kind == Kind::Field)
            .collect();
        let owner = fields.first()?.parent?;
        fields
            .iter()
            .all(|u| u.parent == Some(owner) && u.bytes.end <= range.end)
            .then_some(fields)
    }
    let original = fields(&units[0], &hunk.old_bytes)?;
    let revised = fields(&units[1], &hunk.new_bytes)?;
    if original.len() != entries.len() || revised.len() != entries.len() {
        return None;
    }
    let source = diff.source().old();
    let target = diff.source().new_side().text();
    let mut positions = std::collections::HashMap::new();
    let mut previous = hunk.old_bytes.start + prefix.len();
    for (i, field) in original.iter().enumerate() {
        let gap = source.text().get(previous..field.bytes.start)?.trim();
        if gap != if i == 0 { "" } else { "," } {
            return None;
        }
        let key = &source.text()[field.subject.clone()?];
        if positions.insert(key, i).is_some() {
            return None;
        }
        previous = field.bytes.end;
    }
    if !matches!(
        old[0]
            .get(previous - hunk.old_bytes.start..)?
            .strip_suffix(suffix)?
            .trim(),
        "" | ","
    ) {
        return None;
    }
    let mut order = Vec::with_capacity(entries.len());
    for (field, line) in revised.iter().zip(entries) {
        let key = &target[field.subject.clone()?];
        let entry = line.trim();
        if entry.strip_suffix(',').unwrap_or(entry) != &target[field.bytes.clone()] {
            return None;
        }
        order.push(positions.remove(key)?);
    }
    if order.is_sorted() {
        return None;
    }
    let mut rows = preserved_reflow(hunk);
    let mut remaining = policy.output_spans;
    let mut parts = Vec::new();
    let mut end = (0, 0);
    for (i, &from) in order.iter().enumerate() {
        let offset = |unit: &Unit, base| unit.bytes.start - base..unit.bytes.end - base;
        let left = offset(original[from], hunk.old_bytes.start);
        let right = offset(revised[i], hunk.new_bytes.start);
        // Separators follow their slot, while fields follow their identity.
        let slot = offset(original[i], hunk.old_bytes.start);
        parts.push((end.0..slot.start, end.1..right.start));
        end = (slot.end, right.end);
        let row = &mut rows[i + 2];
        let comparison = compare_fragments(
            source,
            (old[0].get(left.clone())?, left.start),
            (
                &target[revised[i].bytes.clone()],
                entries[i].len() - entries[i].trim_start().len(),
            ),
            hunk.old_lines.start,
            hunk.new_lines.start + i + 1,
            &mut remaining,
        )?;
        row.spans = comparison.spans;
        row.inline = comparison.inline;
        row.structural.as_mut()?.change = comparison.structural?.change;
        parts.push((left, right));
    }
    parts.push((end.0..hunk.old_bytes.len(), end.1..hunk.new_bytes.len()));
    Some((rows, parts))
}

pub(super) fn preserved_reflow(hunk: &crate::RawHunk) -> Vec<LineComparison> {
    let mut rows = vec![LineComparison::default(); 1 + hunk.new_lines.len()];
    rows[0].inline = Some(Vec::new());
    rows[1].counterpart = Some(hunk.old_lines.start);
    for row in &mut rows[1..] {
        row.inline = Some(Vec::new());
        row.structural = Some(StructuralRow {
            old: hunk.old_lines.clone(),
            new: hunk.new_lines.clone(),
            change: Change::Preserved,
        });
    }
    rows
}

/// A compact list of unique string-keyed pairs expanded to one pair per row.
/// Require the same container and account for every original key before folding.
pub(super) fn expanded_entries(
    source: &forge_syntax::source::SourceVersion,
    original: &str,
    new: &[&str],
    hunk: &crate::RawHunk,
) -> Option<Vec<LineComparison>> {
    use std::collections::{HashMap, HashSet};
    let [first, entries @ .., last] = new else {
        return None;
    };
    let prefix = first.trim_end();
    let suffix = last.trim_start();
    if !prefix.ends_with('[') || !suffix.starts_with(']') || entries.is_empty() {
        return None;
    }
    fn key(entry: &str) -> Option<&str> {
        let (name, value) = entry.strip_prefix("[\"")?.split_once("\",")?;
        (!name.contains(['"', '\\']) && !value.strip_suffix(']')?.contains(['[', ']']))
            .then_some(name)
    }
    let body = original.strip_prefix(prefix)?.strip_suffix(suffix)?;
    let mut originals = HashMap::new();
    let end_column = prefix.len() + body.trim_end().len();
    let mut rest = body.trim();
    while !rest.is_empty() {
        let end = rest.find(']')? + 1;
        let entry = &rest[..end];
        if originals
            .insert(key(entry)?, (end_column - rest.len(), entry))
            .is_some()
        {
            return None;
        }
        rest = rest[end..].trim_start();
        if !rest.is_empty() {
            rest = rest.strip_prefix(',')?.trim_start();
        }
    }
    let mut seen = HashSet::new();
    let mut remaining = IntralinePolicy::default().output_spans;
    let mut rows = vec![LineComparison::default(); new.len() + 1];
    rows[0].inline = Some(Vec::new());
    rows[1].counterpart = Some(hunk.old_lines.start);
    for (i, line) in new.iter().enumerate() {
        let mut change = Change::Preserved;
        let row = &mut rows[i + 1];
        if i > 0 && i + 1 < new.len() {
            let entry = line.trim().trim_end_matches(',');
            let name = key(entry)?;
            if !seen.insert(name) {
                return None;
            }
            if let Some((column, old)) = originals.remove(name) {
                *row = compare_fragments(
                    source,
                    (old, column),
                    (entry, line.len() - line.trim_start().len()),
                    hunk.old_lines.start,
                    hunk.new_lines.start + i,
                    &mut remaining,
                )?;
                row.counterpart = None;
                change = row.structural.take()?.change;
            } else {
                row.whole_line_change = true;
                change = Change::Added;
            }
        }
        row.inline.get_or_insert_with(Vec::new);
        row.structural = Some(StructuralRow {
            old: hunk.old_lines.clone(),
            new: hunk.new_lines.clone(),
            change,
        });
    }
    originals.is_empty().then_some(rows)
}
