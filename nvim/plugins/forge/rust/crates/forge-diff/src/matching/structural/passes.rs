use super::rules::{Features, Rule};
use crate::comparison::{ComparisonError, MatchKind, affected::children, state::{ComparisonContext, ComparisonState, LineGap}};
use crate::matching::{Candidate, score};
use forge_syntax::{profile::Outcome, source::SourceSide, syntax::normalized::{Kind, Unit}};
use std::collections::HashMap;

pub(crate) fn declarations(context: &ComparisonContext<'_>, state: &mut ComparisonState) -> Result<(), ComparisonError> {
    match_units(context, state, "structural.declarations", |kind| matches!(kind, Kind::Function | Kind::Type))
}

pub(crate) fn statements(context: &ComparisonContext<'_>, state: &mut ComparisonState) -> Result<(), ComparisonError> {
    match_units(context, state, "structural.statements", |kind| matches!(kind, Kind::Binding | Kind::Assignment | Kind::Return | Kind::Control))
}

pub(crate) fn expressions(context: &ComparisonContext<'_>, state: &mut ComparisonState) -> Result<(), ComparisonError> {
    match_units(context, state, "structural.expressions", |kind| matches!(kind, Kind::Field | Kind::Object | Kind::Call))?;
    let Some([before, after]) = context.roots() else { return Ok(()) };
    let measurement = context.budget.profile().measure("structural.reflow");
    let mut matched = 0;
    for (index, decision) in state.decisions.hunks.iter_mut().enumerate() {
        context.check()?;
        if let Some((rows, partitions)) = super::collection::reordered_fields(
            &state.raw, index, &state.affected.units,
        ) {
            decision.structural = Some(rows);
            state.affected.reordered.insert(index, partitions);
        } else {
            decision.structural = super::compare(&state.raw, index, before, after);
        }
        matched += usize::from(decision.structural.is_some());
    }
    measurement.finish(Outcome::Completed, matched, 0);
    Ok(())
}

pub(crate) fn unresolved(context: &ComparisonContext<'_>, state: &mut ComparisonState) -> Result<(), ComparisonError> {
    let measurement = context.budget.profile().measure("structural.unresolved");
    for (index, hunk) in state.raw.hunks().iter().enumerate() {
        context.check()?;
        if hunk.old_lines.is_empty() || hunk.new_lines.is_empty() { continue; }
        let Some(rows) = &state.decisions.hunks[index].structural else { continue };
        // Consecutive rows from a reflowed unit reserve its full original extent.
        let (removed, added) = rows.split_at(hunk.old_lines.len());
        let mut previous = (0, 0);
        for j in 0..=added.len() {
            let (end, next) = if let Some(row) = added.get(j) {
                if let Some(unit) = &row.structural {
                    (unit.old.start - hunk.old_lines.start, unit.old.end - hunk.old_lines.start)
                } else if let Some(i) = row.counterpart.and_then(|line| line.checked_sub(hunk.old_lines.start)) {
                    (i, i + 1)
                } else { continue }
            } else { (removed.len(), removed.len()) };
            if end > previous.0 && j > previous.1 && end <= removed.len() {
                state.unresolved.push(LineGap {
                    hunk: index, old: previous.0..end, new: previous.1..j, pairs: Vec::new(),
                });
            }
            previous = (previous.0.max(next), j + 1);
        }
    }
    measurement.finish(Outcome::Completed, state.unresolved.len(), 0);
    Ok(())
}

fn match_units(context: &ComparisonContext<'_>, state: &mut ComparisonState, label: &'static str,
    eligible: impl Fn(Kind) -> bool) -> Result<(), ComparisonError> {
    let measurement = context.budget.profile().measure(label);
    let mut candidates = Vec::new();
    let source = state.raw.source();
    let sources = [source.old().text(), source.new_side().text()];
    let mut index = HashMap::new();
    for (side, text) in sources.into_iter().enumerate() {
        let units = &state.affected.units[side];
        for &position in &state.affected.indexes[side] {
            context.check()?;
            let unit = &units[position];
            if !eligible(unit.kind) { continue; }
            let Some(name) = identity(text, unit) else { continue };
            let owner = owner(text, units, unit);
            let entry = index.entry((owner, unit.kind, name)).or_insert([None, None]);
            entry[side] = Some(if entry[side].is_none() { Some(position) } else { None });
        }
    }
    for ((_, kind, name), entries) in index {
        let [Some(Some(a)), Some(Some(b))] = entries else { continue };
        let left = &state.affected.units[0][a];
        let right = &state.affected.units[1][b];
        let before = context.location(SourceSide::Old, left.bytes.clone());
        let after = context.location(SourceSide::New, right.bytes.clone());
        let inputs = Features {
            kind, same_owner: left.role == right.role, names: [name, name],
            bodies: [&sources[0][left.bytes.clone()], &sources[1][right.bytes.clone()]],
        };
        let Some(weight) = score(&inputs, &[
            &Rule::DeclarationIdentity, &Rule::EnclosingScope, &Rule::AssignmentTarget, &Rule::FieldIdentity,
            &Rule::CallIdentity, &Rule::CallbackIdentity, &Rule::RecordKey, &Rule::SignatureSimilarity, &Rule::BodySimilarity,
        ]) else { continue };
        if weight <= 0 { continue; }
        let old_gap = state.affected.gaps.partition_point(|(old, _)| old.bytes.end <= before.bytes.start);
        let new_gap = state.affected.gaps.partition_point(|(_, new)| new.bytes.end <= after.bytes.start);
        let moved = old_gap != new_gap && state.affected.gaps.get(old_gap).is_some_and(|(old, _)| old.bytes.end >= before.bytes.end)
            && state.affected.gaps.get(new_gap).is_some_and(|(_, new)| new.bytes.end >= after.bytes.end);
        candidates.push((Candidate { before, after, score: weight }, moved));
    }
    candidates.sort_by_key(|(pair, _)| (pair.before.bytes.start, std::cmp::Reverse(pair.before.bytes.end)));
    let mut end = (0, 0);
    let mut visited = 0;
    for (pair, moved) in candidates {
        context.check()?;
        visited += 1;
        if moved || pair.before.bytes.start >= end.0 && pair.after.bytes.start < end.1 {
            state.displaced.push(pair);
        } else {
            if pair.before.bytes.start >= end.0 {
                end = (pair.before.bytes.end, pair.after.bytes.end);
            }
            if matches!(label, "structural.declarations") {
                visited += usize::from(children(&state.affected, &pair.before).next().is_some());
            }
            state.claim(pair.before, pair.after, MatchKind::Structure);
        }
    }
    measurement.finish(Outcome::Completed, visited, 0);
    Ok(())
}

fn identity<'a>(text: &'a str, unit: &Unit) -> Option<&'a str> {
    if unit.kind == Kind::Object {
        return crate::line_matching::record_field(&text[unit.bytes.clone()]).map(|(_, value)| value);
    }
    if matches!(unit.kind, Kind::Return | Kind::Control) { return Some(""); }
    unit.subject.as_ref().map(|range| &text[range.clone()])
}

fn owner<'a>(text: &'a str, units: &[Unit], unit: &Unit) -> Option<&'a str> {
    let mut parent = unit.parent;
    while let Some(index) = parent {
        let candidate = &units[index];
        if let Some(key) = identity(text, candidate).filter(|key| !key.is_empty()) {
            return Some(key);
        }
        parent = candidate.parent;
    }
    None
}
