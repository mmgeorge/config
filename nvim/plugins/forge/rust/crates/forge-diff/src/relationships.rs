//! Resolve displaced units after ordered matching without changing raw actions.
use crate::comparison::{
    ComparisonError, Relationship,
    state::{ComparisonContext, ComparisonState},
};
mod cross_document;
pub(crate) use cross_document::cross_document;
use forge_syntax::{
    profile::Outcome,
    source::SourceSide::{New, Old},
    syntax::{RenameReferences, normalized::Kind},
};
use std::collections::HashMap;

mod blocks;
mod displaced;
mod exact;

pub(crate) fn resolve(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    if context.options.mode == crate::comparison::MatchingMode::Lines {
        return Ok(());
    }
    for (side, i) in [(Old, 0), (New, 1)] {
        for &index in &state.affected.indexes[i] {
            context.check()?;
            let unit = &state.affected.units[i][index];
            if matches!(unit.kind, Kind::Function | Kind::Type)
                && let Some(name) = &unit.subject
                && unit.bytes.start <= name.start
                && unit.bytes.end >= name.end
            {
                state
                    .decisions
                    .declarations
                    .push((side, unit.bytes.clone(), name.clone()));
            }
        }
    }
    if context.roots().is_none() {
        return Ok(());
    }
    let exact = moves(context, state)?;
    extractions(context, state)?;
    blocks::resolve(context, state)?;
    exact::apply_transfers(context, state, exact)?;
    displaced::resolve(context, state)?;
    renames(context, state)
}

fn moves(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<Vec<exact::Transfer>, ComparisonError> {
    let phase = context.budget.profile().measure("relationships.moves");
    let Some([before, after]) = context.roots() else {
        return Ok(Vec::new());
    };
    state.decisions.comments =
        crate::matching::structural::moved_comments(&state.raw, before, after);
    let left = before.source().text();
    let right = after.source().text();
    let mut counts = HashMap::new();
    let exact = exact::candidates(context, state, [left, right])?;
    for pair in &exact {
        for line in left[pair.old.bytes.clone()].lines() {
            context.check()?;
            counts.insert(line.trim(), [0, 0]);
        }
    }
    for (old, new) in &state.displaced {
        counts.insert(left[old.bytes.clone()].trim(), [0, 0]);
        counts.insert(right[new.bytes.clone()].trim(), [0, 0]);
    }
    if !counts.is_empty() {
        // An identical untouched sibling also makes a displaced candidate ambiguous.
        for (i, source) in [left, right].into_iter().enumerate() {
            for line in source.lines() {
                context.check()?;
                if let Some(count) = counts.get_mut(line.trim()) {
                    count[i] += 1;
                }
            }
        }
    }
    let mut end = 0;
    state
        .displaced
        .sort_by_key(|(old, _)| (old.bytes.start, std::cmp::Reverse(old.bytes.end)));
    for (old, new) in state.displaced.drain(..) {
        context.check()?;
        if old.bytes.start < end {
            continue;
        }
        let a = left[old.bytes.clone()].trim();
        let b = right[new.bytes.clone()].trim();
        if counts[a][0] > 1 || counts[b][1] > 1 {
            continue;
        }
        end = old.bytes.end;
        state.relationships.push(Relationship::Move(old, new));
    }
    phase.finish(Outcome::Completed, state.relationships.len(), 0);
    Ok(exact
        .into_iter()
        .filter(|pair| {
            left[pair.old.bytes.clone()].lines().any(|line| {
                let key = line.trim();
                counts[key] == [1, 1] && key.chars().any(char::is_alphabetic)
            })
        })
        .collect())
}

fn renames(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    let phase = context.budget.profile().measure("relationships.renames");
    let Some([before, after]) = context.roots() else {
        return Ok(());
    };
    let owners: Vec<_> = state
        .raw
        .hunks()
        .iter()
        .filter(|h| !h.old_bytes.is_empty())
        .map(|h| h.old_bytes.clone())
        .collect();
    if owners.is_empty() {
        phase.finish(Outcome::Completed, 0, 0);
        return Ok(());
    }
    let references =
        RenameReferences::between(before, after, &owners, context.budget).unwrap_or_default();
    context.check()?;
    for (index, hunk) in state.raw.hunks().iter().enumerate() {
        context.check()?;
        if !hunk.old_lines.is_empty()
            && !hunk.new_lines.is_empty()
            && references.intersects(hunk.old_lines.clone(), hunk.new_lines.clone())
        {
            crate::rename::refine_references(
                &state.raw,
                index,
                &references,
                &mut state.decisions.hunks[index],
            );
        }
    }
    phase.finish(Outcome::Completed, references.declarations().count(), 0);
    Ok(())
}

fn extractions(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    let phase = context
        .budget
        .profile()
        .measure("relationships.extractions");
    let Some([before, after]) = context.roots() else {
        return Ok(());
    };
    context.check()?;
    state.decisions.extractions = crate::extraction::detect(&state.raw, before, after);
    if !state.decisions.extractions.is_empty() {
        let offsets = |text: &str| {
            let mut starts = vec![0];
            starts.extend(text.match_indices('\n').map(|(index, _)| index + 1));
            starts.push(text.len());
            starts
        };
        let old = offsets(before.source().text());
        let new = offsets(after.source().text());
        for item in &state.decisions.extractions {
            context.check()?;
            // The call owns this exclusive edit. Its expanded form must retain
            // all original rows even when the first binding matches lexically.
            let index = state
                .raw
                .hunks()
                .partition_point(|h| h.old_lines.end <= item.original.start);
            for (offset, hunk) in state.raw.hunks()[index..].iter().enumerate() {
                if hunk.old_lines.start >= item.original.end {
                    break;
                }
                if !item.edits.contains(&hunk.id) || hunk.old_lines.is_empty() {
                    continue;
                }
                let decision = &mut state.decisions.hunks[index + offset];
                decision.structural = Some(vec![
                    Default::default();
                    hunk.old_lines.len() + hunk.new_lines.len()
                ]);
                decision.renamed = None;
            }
            let original = old[item.original.start]..old[item.original.end];
            let destination = new[item.destination.start]..new[item.destination.end];
            // Displaced expressions can be found before the enclosing
            // extraction. Publish one explanation for each transferred body.
            state.relationships.retain(|link| {
                !matches!(link, Relationship::Move(a, b)
                if original.contains(&a.bytes.start) && a.bytes.end <= original.end
                    && destination.contains(&b.bytes.start) && b.bytes.end <= destination.end)
            });
            state.relationships.push(Relationship::Extraction(
                context.location(Old, original),
                context.location(New, destination),
                context.location(New, new[item.call]..new[item.call + 1]),
            ));
        }
    }
    phase.finish(Outcome::Completed, state.decisions.extractions.len(), 0);
    Ok(())
}
