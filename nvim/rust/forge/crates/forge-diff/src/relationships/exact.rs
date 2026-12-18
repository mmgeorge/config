//! Pair complete insertions and deletions before trying individual displaced rows.
use std::{collections::{BTreeMap, HashMap}, ops::Range};

use forge_syntax::source::SourceSide::{New, Old};

use crate::{
    LineComparison, StructuralChange, StructuralRow,
    comparison::{ComparisonError, Relationship, state::{ComparisonContext, ComparisonState}},
};

pub(super) struct Transfer {
    pub(super) old: Block,
    new: Block,
}

pub(super) struct Block {
    hunk: usize,
    lines: Range<usize>,
    pub(super) bytes: Range<usize>,
}

/// Ignore separator lines at either boundary, retaining interior blanks and delimiters.
pub(super) fn candidates(
    context: &ComparisonContext<'_>,
    state: &ComparisonState,
    sources: [&str; 2],
) -> Result<Vec<Transfer>, ComparisonError> {
    let edits = state.raw.hunks();
    if !edits.iter().any(|edit| edit.old_lines.is_empty())
        || !edits.iter().any(|edit| edit.new_lines.is_empty())
    {
        return Ok(Vec::new());
    }
    let mut index = HashMap::new();
    for (hunk, edit) in edits.iter().enumerate() {
        context.check()?;
        let (side, lines, bytes) = match (edit.old_lines.is_empty(), edit.new_lines.is_empty()) {
            (false, true) => (0, &edit.old_lines, &edit.old_bytes),
            (true, false) => (1, &edit.new_lines, &edit.new_bytes),
            _ => continue,
        };
        let source = &sources[side][bytes.clone()];
        let text = source.trim();
        if text.is_empty() { continue; }
        let leading = source.len() - source.trim_start().len();
        let start = bytes.start + leading;
        let line = lines.start + source[..leading].bytes().filter(|&b| b == b'\n').count();
        let block = Block { hunk, lines: line..line + text.lines().count(), bytes: start..start + text.len() };
        let entries = index.entry(text).or_insert([None, None]);
        entries[side] = Some(if entries[side].is_none() { Some(block) } else { None });
    }
    let mut pairs: Vec<_> = index.into_values().filter_map(|[old, new]| {
        Some(Transfer { old: old??, new: new?? })
    }).collect();
    pairs.sort_unstable_by_key(|pair| pair.old.hunk);
    Ok(pairs)
}

/// Commit the entire block together so a closer cannot lose its opener.
pub(super) fn project(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
    pairs: Vec<Transfer>,
) -> Result<(), ComparisonError> {
    if pairs.is_empty() { return Ok(()); }
    let Some([before, after]) = context.roots() else { return Ok(()) };
    let moves: BTreeMap<_, _> = state.relationships.iter().filter_map(|link| {
        let Relationship::Move(a, b) = link else { return None };
        Some((a.bytes.start, b.bytes.start))
    }).collect();
    'pair: for Transfer { old, new } in pairs {
        context.check()?;
        if [old.hunk, new.hunk].iter().any(|&i| state.decisions.hunks[i].structural.is_some())
            || state.decisions.extractions.iter().any(|link| {
                link.original.contains(&old.lines.start) || link.destination.contains(&new.lines.start)
                    || new.lines.contains(&link.call)
            })
        {
            continue;
        }
        let mut linked = false;
        for (_, target) in moves.range(old.bytes.clone()) {
            if !new.bytes.contains(target) { continue 'pair; }
            linked = true;
        }
        let left = &state.raw.hunks()[old.hunk];
        let right = &state.raw.hunks()[new.hunk];
        let origin = super::displaced::owner(&state.affected.units[0], before.source().text(), old.bytes.start);
        let destination = super::displaced::owner(&state.affected.units[1], after.source().text(), new.bytes.start);
        let same_owner = origin.is_some() && origin == destination;
        let mut removed = vec![LineComparison::default(); left.old_lines.len()];
        let mut added = vec![LineComparison::default(); right.new_lines.len()];
        for (i, j) in old.lines.clone().zip(new.lines.clone()) {
            context.check()?;
            let (Some(a), Some(b)) = (before.source_row(i), after.source_row(j)) else { continue 'pair };
            if a.trim_start() != b.trim_start() { continue 'pair; }
            let mut row = LineComparison {
                inline: Some(Vec::new()), counterpart: Some(i), ..Default::default()
            };
            let change = if a == b || (same_owner && before.unindented_code(i).is_some()
                && after.unindented_code(j).is_some()) {
                StructuralChange::Preserved
            } else if let Some(prefix) = b.strip_suffix(a) {
                row.spans.push(0..prefix.len());
                StructuralChange::Insertion
            } else if let Some(prefix) = a.strip_suffix(b) {
                row.inline = Some(vec![crate::InlineRemoval {
                    old_line: Some(i), old_column: 0, column: 0,
                    text: before.source().view(prefix).ok_or(ComparisonError::InvalidRange)?,
                }]);
                StructuralChange::Deletion
            } else {
                continue 'pair;
            };
            row.structural = Some(StructuralRow { old: i..i + 1, new: j..j + 1, change });
            removed[i - left.old_lines.start].inline = Some(Vec::new());
            added[j - right.new_lines.start] = row;
        }
        for (index, rows) in [(old.hunk, removed), (new.hunk, added)] {
            state.decisions.hunks[index].displaced = true;
            state.decisions.hunks[index].structural = Some(rows);
        }
        if !linked {
            state.relationships.push(Relationship::Move(
                context.location(Old, old.bytes), context.location(New, new.bytes),
            ));
        }
    }
    Ok(())
}
