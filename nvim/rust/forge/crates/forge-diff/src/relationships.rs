//! Resolve displaced units after ordered matching without changing raw actions.
use crate::comparison::{ComparisonError, Location, Relationship, state::{ComparisonContext, ComparisonState}};
mod cross_document;
pub(crate) use cross_document::cross_document;
use forge_syntax::{profile::Outcome, source::SourceSide::{New, Old}, syntax::{RenameReferences, normalized::Kind}};
use std::{collections::{BTreeMap, HashMap}, sync::Arc};

mod displaced;
mod blocks;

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
    moves(context, state)?;
    extractions(context, state)?;
    blocks::resolve(context, state)?;
    displaced::resolve(context, state)?;
    renames(context, state)
}

fn moves(context: &ComparisonContext<'_>, state: &mut ComparisonState) -> Result<(), ComparisonError> {
    let phase = context.budget.profile().measure("relationships.moves");
    let Some([before, after]) = context.roots() else { return Ok(()) };
    state.decisions.comments = crate::matching::structural::moved_comments(&state.raw, before, after);
    let left = before.source().text();
    let right = after.source().text();
    let mut counts = HashMap::new();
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
    Ok(())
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
    let mut uses = BTreeMap::<usize, [Vec<Location>; 2]>::new();
    for (index, hunk) in state.raw.hunks().iter().enumerate() {
        context.check()?;
        if !references.intersects(hunk.old_lines.clone(), hunk.new_lines.clone()) { continue; }
        crate::rename::project(&state.raw, index, &references, &mut state.decisions.hunks[index]);
        for (i, side, lines, bytes, text) in [(0, Old, &hunk.old_lines, &hunk.old_bytes, old),
            (1, New, &hunk.new_lines, &hunk.new_bytes, new)] {
            let mut start = bytes.start;
            for (line, value) in lines.clone().zip(text[bytes.clone()].split_inclusive('\n')) {
                for usage in references.line(side, line) {
                    let range = start + usage.columns.start..start + usage.columns.end;
                    uses.entry(usage.declaration).or_default()[i].push(context.location(side, range));
                }
                start += value.len();
            }
        }
    }
    let mut declarations = BTreeMap::new();
    for (side, body, name) in &state.decisions.declarations {
        context.check()?;
        let source = if *side == Old { old } else { new };
        let key = (source[body.start..name.start].trim(), source[name.end..body.end].trim());
        let entry = declarations.entry(key).or_insert([Vec::new(), Vec::new()]);
        entry[usize::from(*side == New)].push(name.clone());
    }
    let mut count = 0;
    for [a, b] in declarations.into_values() {
        let ([first], [second]) = (&a[..], &b[..]) else { continue };
        if old[first.clone()] == new[second.clone()] { continue; }
        let [left, right] = uses.remove(&first.start).unwrap_or_default();
        let links: Arc<[(Location, Location)]> = if left.len() == right.len() {
            left.into_iter().zip(right).collect()
        } else { Arc::from([]) };
        state.relationships.push(Relationship::Rename(context.location(Old, first.clone()),
            context.location(New, second.clone()), links));
        count += 1;
    }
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
            if let Some(hunk) = state.raw.hunks().get(index)
                && hunk.old_lines.contains(&item.original.start)
            {
                let decision = &mut state.decisions.hunks[index];
                decision.structural = Some(vec![Default::default(); hunk.old_lines.len() + hunk.new_lines.len()]);
                decision.renamed = None;
            }
            state.relationships.push(Relationship::Extraction(
                context.location(Old, old[item.original.start]..old[item.original.end]),
                context.location(New, new[item.destination.start]..new[item.destination.end]),
                context.location(New, new[item.call]..new[item.call + 1]),
            ));
        }
    }
    phase.finish(Outcome::Completed, state.decisions.extractions.len(), 0);
    Ok(())
}
