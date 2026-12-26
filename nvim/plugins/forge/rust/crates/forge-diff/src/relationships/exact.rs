//! Pair complete insertions and deletions before trying individual displaced rows.
use std::{
    collections::{BTreeMap, HashMap},
    ops::Range,
};

use forge_syntax::{
    source::SourceSide::{New, Old},
    syntax::normalized::{Kind, Role, Unit},
};

use crate::{
    LineComparison, StructuralChange, StructuralRow,
    comparison::{
        ComparisonError, Relationship,
        state::{ComparisonContext, ComparisonState},
    },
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
    if edits.len() < 2
        || !edits
            .iter()
            .any(|edit| edit.old_lines.is_empty() || edit.new_lines.is_empty())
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
        if text.is_empty() {
            continue;
        }
        let leading = source.len() - source.trim_start().len();
        let start = bytes.start + leading;
        let line = lines.start + source[..leading].bytes().filter(|&b| b == b'\n').count();
        let block = Block {
            hunk,
            lines: line..line + text.lines().count(),
            bytes: start..start + text.len(),
        };
        let entries = index.entry(text).or_insert([None, None]);
        entries[side] = Some(if entries[side].is_none() {
            Some(block)
        } else {
            None
        });
    }
    let mut pairs: Vec<_> = index
        .into_values()
        .filter_map(|[old, new]| {
            Some(Transfer {
                old: old??,
                new: new??,
            })
        })
        .collect();
    // Interleaving can split a deletion across several insertions. Keep
    // complete transfers atomic and index only the remaining sibling rows.
    let mut covered = vec![false; edits.len()];
    for pair in &pairs {
        covered[pair.old.hunk] = true;
        covered[pair.new.hunk] = true;
    }
    let mut siblings = HashMap::new();
    for (hunk, edit) in edits.iter().enumerate() {
        if covered[hunk] {
            continue;
        }
        for (side, lines, bytes) in [
            (0, &edit.old_lines, &edit.old_bytes),
            (1, &edit.new_lines, &edit.new_bytes),
        ] {
            let mut offset = bytes.start;
            for (line, row) in lines
                .clone()
                .zip(sources[side][bytes.clone()].split_inclusive('\n'))
            {
                context.check()?;
                let start = offset + row.len() - row.trim_start().len();
                offset += row.len();
                let text = row.trim();
                if text.is_empty() {
                    continue;
                }
                let Some((parent, unit)) = sibling(state, side, start) else {
                    continue;
                };
                if !matches!(unit.kind, Kind::Call | Kind::Sequence | Kind::Object)
                    || !matches!(text.get(unit.bytes.end - start..), Some("" | ";" | ","))
                {
                    continue;
                }
                let block = Block {
                    hunk,
                    lines: line..line + 1,
                    bytes: start..start + text.len(),
                };
                let entries = siblings
                    .entry((parent, unit.kind, text))
                    .or_insert([None, None]);
                entries[side] = Some(if entries[side].is_none() {
                    Some(block)
                } else {
                    None
                });
            }
        }
    }
    pairs.extend(siblings.into_values().filter_map(|[old, new]| {
        let (old, new) = (old??, new??);
        (old.hunk != new.hunk).then_some(Transfer { old, new })
    }));
    pairs.sort_unstable_by_key(|pair| pair.old.bytes.start);
    Ok(pairs)
}

/// Use the unchanged opening of the direct parent as a shared coordinate.
/// Equal names in different bodies or collections do not establish ownership.
pub(super) fn sibling(
    state: &ComparisonState,
    side: usize,
    start: usize,
) -> Option<(usize, &Unit)> {
    let units = &state.affected.units[side];
    let index = units.partition_point(|unit| unit.bytes.start < start);
    let unit = units.get(index)?;
    if unit.bytes.start != start || unit.bytes.is_empty() {
        return None;
    }
    let parent = units.get(unit.parent?)?;
    match unit.kind {
        Kind::Call if parent.role == Role::Body => {}
        Kind::Object | Kind::Sequence if parent.kind == Kind::Sequence => {}
        Kind::Field if parent.kind == Kind::Object => {}
        _ => return None,
    }
    let opening = parent.bytes.start;
    let anchors = &state.affected.anchors;
    let position = anchors.partition_point(|(old, new)| {
        if side == 0 {
            old.bytes.end <= opening
        } else {
            new.bytes.end <= opening
        }
    });
    let (old, new) = anchors.get(position)?;
    let range = if side == 0 { &old.bytes } else { &new.bytes };
    if !range.contains(&opening) {
        return None;
    }
    Some((old.bytes.start + (opening - range.start), unit))
}

/// Apply the entire block together so a closer cannot lose its opener.
pub(super) fn apply_transfers(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
    pairs: Vec<Transfer>,
) -> Result<(), ComparisonError> {
    if pairs.is_empty() {
        return Ok(());
    }
    let Some([before, after]) = context.roots() else {
        return Ok(());
    };
    let moves: BTreeMap<_, _> = state
        .relationships
        .iter()
        .filter_map(|link| {
            let Relationship::Move(a, b) = link else {
                return None;
            };
            Some((a.bytes.start, b.bytes.start))
        })
        .collect();
    'pair: for Transfer { old, new } in pairs {
        context.check()?;
        if !available(state, &old, true)
            || !available(state, &new, false)
            || state.decisions.extractions.iter().any(|link| {
                link.original.contains(&old.lines.start)
                    || link.destination.contains(&new.lines.start)
                    || new.lines.contains(&link.call)
            })
        {
            continue;
        }
        let mut linked = false;
        for (_, target) in moves.range(old.bytes.clone()) {
            if !new.bytes.contains(target) {
                continue 'pair;
            }
            linked = true;
        }
        let left = &state.raw.hunks()[old.hunk];
        let right = &state.raw.hunks()[new.hunk];
        let origin = super::displaced::owner(
            &state.affected.units[0],
            before.source().text(),
            old.bytes.start,
        );
        let destination = super::displaced::owner(
            &state.affected.units[1],
            after.source().text(),
            new.bytes.start,
        );
        let same_owner = origin.is_some() && origin == destination;
        let mut added = Vec::with_capacity(new.lines.len());
        for (i, j) in old.lines.clone().zip(new.lines.clone()) {
            context.check()?;
            let (Some(a), Some(b)) = (before.source_row(i), after.source_row(j)) else {
                continue 'pair;
            };
            if a.trim_start() != b.trim_start() {
                continue 'pair;
            }
            let mut row = LineComparison {
                inline: Some(Vec::new()),
                counterpart: Some(i),
                ..Default::default()
            };
            let change = if a == b
                || (same_owner
                    && before.unindented_code(i).is_some()
                    && after.unindented_code(j).is_some())
            {
                StructuralChange::Preserved
            } else if let Some(prefix) = b.strip_suffix(a) {
                row.spans.push(0..prefix.len());
                StructuralChange::Insertion
            } else if let Some(prefix) = a.strip_suffix(b) {
                row.inline = Some(vec![crate::InlineRemoval {
                    old_line: Some(i),
                    old_column: 0,
                    column: 0,
                    text: before
                        .source()
                        .view(prefix)
                        .ok_or(ComparisonError::InvalidRange)?,
                }]);
                StructuralChange::Deletion
            } else {
                continue 'pair;
            };
            row.structural = Some(StructuralRow {
                old: i..i + 1,
                new: j..j + 1,
                change,
            });
            added.push(row);
        }
        if added.len() != old.lines.len() || added.len() != new.lines.len() {
            continue;
        }
        let removed = super::displaced::rows(&mut state.decisions.hunks[old.hunk], left);
        for line in old.lines.clone() {
            removed[line - left.old_lines.start].inline = Some(Vec::new());
        }
        let revised = super::displaced::rows(&mut state.decisions.hunks[new.hunk], right);
        for (line, row) in new.lines.clone().zip(added) {
            revised[right.old_lines.len() + line - right.new_lines.start] = row;
        }
        state.decisions.hunks[old.hunk].displaced = true;
        state.decisions.hunks[new.hunk].displaced = true;
        if !linked {
            state.relationships.push(Relationship::Move(
                context.location(Old, old.bytes),
                context.location(New, new.bytes),
            ));
        }
    }
    Ok(())
}

fn available(state: &ComparisonState, block: &Block, old: bool) -> bool {
    let hunk = &state.raw.hunks()[block.hunk];
    let decision = &state.decisions.hunks[block.hunk];
    let start = if old {
        hunk.old_lines.start
    } else {
        hunk.new_lines.start
    };
    let offsets = block.lines.start - start..block.lines.end - start;
    if let Some(rows) = &decision.structural {
        let base = if old { 0 } else { hunk.old_lines.len() };
        return offsets.into_iter().all(|i| {
            rows.get(base + i).is_some_and(|row| {
                row.inline.is_none() && row.structural.is_none() && row.counterpart.is_none()
            })
        });
    }
    decision.replacement.as_ref().is_none_or(|run| {
        run.pairs.iter().all(|pair| {
            let position = if old { pair.old } else { pair.new };
            !offsets.contains(&position)
        })
    })
}
