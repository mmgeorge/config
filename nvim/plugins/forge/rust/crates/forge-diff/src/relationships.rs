//! Resolve displaced units after ordered matching without changing raw actions.
use crate::comparison::{ComparisonError, Relationship, state::{ComparisonContext, ComparisonState}};
mod cross_document;
pub(crate) use cross_document::cross_document;
use forge_syntax::{profile::Outcome, source::SourceSide::{New, Old}, syntax::{RenameReferences, normalized::Kind}};
use std::collections::{BTreeMap, HashMap};

mod displaced;
mod blocks;
mod exact;

pub(crate) fn resolve(context: &ComparisonContext<'_>, state: &mut ComparisonState) -> Result<(), ComparisonError> {
    if context.options.mode == crate::comparison::MatchingMode::Lines { return Ok(()); }
    for (side, i) in [(Old, 0), (New, 1)] {
        for &index in &state.affected.indexes[i] {
            context.check()?;
            let unit = &state.affected.units[i][index];
            if matches!(unit.kind, Kind::Function | Kind::Type) && let Some(name) = &unit.subject
                && unit.bytes.start <= name.start && unit.bytes.end >= name.end {
                state.decisions.declarations.push((side, unit.bytes.clone(), name.clone()));
            }
        }
    }
    if context.roots().is_none() { return Ok(()); }
    let exact = moves(context, state)?;
    extractions(context, state)?;
    blocks::resolve(context, state)?;
    exact::apply_transfers(context, state, exact)?;
    displaced::resolve(context, state)?;
    renames(context, state)
}

fn moves(context: &ComparisonContext<'_>, state: &mut ComparisonState) -> Result<Vec<exact::Transfer>, ComparisonError> {
    let phase = context.budget.profile().measure("relationships.moves");
    let Some([before, after]) = context.roots() else { return Ok(Vec::new()) };
    state.decisions.comments = crate::matching::structural::moved_comments(&state.raw, before, after);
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
    for candidate in &state.displaced {
        counts.insert(left[candidate.before.bytes.clone()].trim(), [0, 0]);
        counts.insert(right[candidate.after.bytes.clone()].trim(), [0, 0]);
    }
    if !counts.is_empty() {
        // An identical untouched sibling also makes a displaced candidate ambiguous.
        for (i, source) in [left, right].into_iter().enumerate() {
            for line in source.lines() {
                context.check()?;
                if let Some(count) = counts.get_mut(line.trim()) { count[i] += 1; }
            }
        }
    }
    let mut end = 0;
    state.displaced.sort_by_key(|pair| (pair.before.bytes.start, std::cmp::Reverse(pair.before.bytes.end)));
    for pair in state.displaced.drain(..) {
        context.check()?;
        if pair.before.bytes.start < end || pair.score <= 0 { continue; }
        let a = left[pair.before.bytes.clone()].trim();
        let b = right[pair.after.bytes.clone()].trim();
        if counts[a][0] > 1 || counts[b][1] > 1 { continue; }
        end = pair.before.bytes.end;
        state.relationships.push(Relationship::Move(pair.before, pair.after));
    }
    phase.finish(Outcome::Completed, state.relationships.len(), 0);
    Ok(exact.into_iter().filter(|pair| {
        left[pair.old.bytes.clone()].lines().any(|line| {
            let key = line.trim();
            counts[key] == [1, 1] && key.chars().any(char::is_alphabetic)
        })
    }).collect())
}

fn renames(context: &ComparisonContext<'_>, state: &mut ComparisonState) -> Result<(), ComparisonError> {
    let phase = context.budget.profile().measure("relationships.renames");
    let Some([before, after]) = context.roots() else { return Ok(()) };
    let old = before.source().text();
    let new = after.source().text();
    let owners: Vec<_> = state.raw.hunks().iter().filter(|h| !h.old_bytes.is_empty()).map(|h| h.old_bytes.clone()).collect();
    if owners.is_empty() {
        phase.finish(Outcome::Completed, 0, 0);
        return Ok(());
    }
    let references = RenameReferences::between(before, after, &owners, context.budget).unwrap_or_default();
    context.check()?;
    let mut uses = BTreeMap::<usize, [Vec<crate::rename::Usage>; 2]>::new();
    for (index, hunk) in state.raw.hunks().iter().enumerate() {
        context.check()?;
        if !references.intersects(hunk.old_lines.clone(), hunk.new_lines.clone()) { continue; }
        if !hunk.old_lines.is_empty() && !hunk.new_lines.is_empty() {
            crate::rename::refine_references(&state.raw, index, &references, &mut state.decisions.hunks[index]);
        }
        for (i, side, lines, bytes, text) in [(0, Old, &hunk.old_lines, &hunk.old_bytes, old),
            (1, New, &hunk.new_lines, &hunk.new_bytes, new)] {
            let mut start = bytes.start;
            for (line, value) in lines.clone().zip(text[bytes.clone()].split_inclusive('\n')) {
                let references = references.line(side, line);
                if references.is_empty() {
                    start += value.len();
                    continue;
                }
                let shape: std::sync::Arc<str> = crate::rename::key(value, references).into();
                for (ordinal, usage) in references.iter().enumerate() {
                    let range = start + usage.columns.start..start + usage.columns.end;
                    uses.entry(usage.declaration).or_default()[i].push(crate::rename::Usage {
                        location: context.location(side, range),
                        shape: (shape.clone(), ordinal),
                    });
                }
                start += value.len();
            }
        }
    }
    let count = crate::rename::publish(context, state, &references, uses)?;
    phase.finish(Outcome::Completed, count, 0);
    Ok(())
}

fn extractions(context: &ComparisonContext<'_>, state: &mut ComparisonState) -> Result<(), ComparisonError> {
    let phase = context.budget.profile().measure("relationships.extractions");
    let Some([before, after]) = context.roots() else { return Ok(()) };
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
            let index = state.raw.hunks().partition_point(|h| h.old_lines.end <= item.original.start);
            for (offset, hunk) in state.raw.hunks()[index..].iter().enumerate() {
                if hunk.old_lines.start >= item.original.end { break; }
                if !item.edits.contains(&hunk.id) || hunk.old_lines.is_empty() { continue; }
                let decision = &mut state.decisions.hunks[index + offset];
                decision.structural = Some(vec![Default::default(); hunk.old_lines.len() + hunk.new_lines.len()]);
                decision.renamed = None;
            }
            let original = old[item.original.start]..old[item.original.end];
            let destination = new[item.destination.start]..new[item.destination.end];
            // Displaced expressions can be found before the enclosing
            // extraction. Publish one explanation for each transferred body.
            state.relationships.retain(|link| !matches!(link, Relationship::Move(a, b)
                if original.contains(&a.bytes.start) && a.bytes.end <= original.end
                    && destination.contains(&b.bytes.start) && b.bytes.end <= destination.end));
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
