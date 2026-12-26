use crate::comparison::{
    ComparisonError,
    affected::AffectedRegions,
    state::{ComparisonContext, ComparisonState, LineGap},
};
use forge_syntax::{
    profile::Outcome,
    source::SourceSide,
    syntax::normalized::{Kind, Unit},
};
use std::{collections::HashMap, ops::Range};

pub(crate) fn declarations(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    match_units(context, state, "structural.declarations", |kind| {
        matches!(kind, Kind::Function | Kind::Type)
    })
}

pub(crate) fn statements(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    match_units(context, state, "structural.statements", |kind| {
        matches!(
            kind,
            Kind::Binding | Kind::Assignment | Kind::Return | Kind::Control
        )
    })
}

pub(crate) fn expressions(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    match_units(context, state, "structural.expressions", |kind| {
        matches!(kind, Kind::Field | Kind::Object | Kind::Call)
    })?;
    let Some([before, after]) = context.roots() else {
        return Ok(());
    };
    let measurement = context.budget.profile().measure("structural.reflow");
    let mut matched = 0;
    for (index, decision) in state.decisions.hunks.iter_mut().enumerate() {
        context.check()?;
        if let Some((rows, partitions)) =
            super::collection::reordered_fields(&state.raw, index, &state.affected.units)
        {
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

pub(crate) fn unresolved(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    let measurement = context.budget.profile().measure("structural.unresolved");
    for (index, hunk) in state.raw.hunks().iter().enumerate() {
        context.check()?;
        if hunk.old_lines.is_empty() || hunk.new_lines.is_empty() {
            continue;
        }
        let Some(rows) = &state.decisions.hunks[index].structural else {
            continue;
        };
        // Consecutive rows from a reflowed unit reserve its full original extent.
        let (removed, added) = rows.split_at(hunk.old_lines.len());
        let mut previous = (0, 0);
        for j in 0..=added.len() {
            let (end, next) = if let Some(row) = added.get(j) {
                if let Some(unit) = &row.structural {
                    (
                        unit.old.start - hunk.old_lines.start,
                        unit.old.end - hunk.old_lines.start,
                    )
                } else if let Some(i) = row
                    .counterpart
                    .and_then(|line| line.checked_sub(hunk.old_lines.start))
                {
                    (i, i + 1)
                } else {
                    continue;
                }
            } else {
                (removed.len(), removed.len())
            };
            if end > previous.0 && j > previous.1 && end <= removed.len() {
                state.unresolved.push(LineGap {
                    hunk: index,
                    old: previous.0..end,
                    new: previous.1..j,
                    pairs: Vec::new(),
                });
            }
            previous = (previous.0.max(next), j + 1);
        }
    }
    measurement.finish(Outcome::Completed, state.unresolved.len(), 0);
    Ok(())
}

fn match_units(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
    label: &'static str,
    eligible: impl Fn(Kind) -> bool,
) -> Result<(), ComparisonError> {
    let measurement = context.budget.profile().measure(label);
    let source = state.raw.source();
    let sources = [source.old().text(), source.new_side().text()];
    let mut index = HashMap::new();
    for (side, text) in sources.into_iter().enumerate() {
        let units = &state.affected.units[side];
        for &position in &state.affected.indexes[side] {
            context.check()?;
            let unit = &units[position];
            if !eligible(unit.kind) {
                continue;
            }
            let Some(name) = identity(text, unit) else {
                continue;
            };
            let owner = owner(text, units, unit);
            let entry = index
                .entry((owner, unit.kind, name))
                .or_insert([None, None]);
            entry[side] = Some(if entry[side].is_none() {
                Some(position)
            } else {
                None
            });
        }
    }
    let mut pairs = Vec::new();
    for entries in index.into_values() {
        let [Some(Some(a)), Some(Some(b))] = entries else {
            continue;
        };
        let left = &state.affected.units[0][a];
        let right = &state.affected.units[1][b];
        if left.role != right.role {
            continue;
        }
        let moved = crosses_gap(&state.affected, &left.bytes, &right.bytes);
        pairs.push((left.bytes.clone(), right.bytes.clone(), moved));
    }
    pairs.sort_by_key(|(old, _, _)| (old.start, std::cmp::Reverse(old.end)));
    let count = pairs.len();
    let mut end = (0, 0);
    for (old, new, moved) in pairs {
        context.check()?;
        if moved || old.start >= end.0 && new.start < end.1 {
            state.displaced.push((
                context.location(SourceSide::Old, old),
                context.location(SourceSide::New, new),
            ));
            continue;
        }
        if old.start >= end.0 {
            end = (old.end, new.end);
        }
        if !old.is_empty() && !new.is_empty() {
            state.paired_units.push((old, new));
        }
    }
    measurement.finish(Outcome::Completed, count, 0);
    Ok(())
}

/// Check that each side fits inside one changed range and the ranges differ.
fn crosses_gap(affected: &AffectedRegions, old: &Range<usize>, new: &Range<usize>) -> bool {
    let gaps = &affected.gaps;
    let from = gaps.partition_point(|(gap, _)| gap.bytes.end <= old.start);
    let to = gaps.partition_point(|(_, gap)| gap.bytes.end <= new.start);
    from != to
        && gaps
            .get(from)
            .is_some_and(|(gap, _)| gap.bytes.end >= old.end)
        && gaps
            .get(to)
            .is_some_and(|(_, gap)| gap.bytes.end >= new.end)
}

fn identity<'a>(text: &'a str, unit: &Unit) -> Option<&'a str> {
    if unit.kind == Kind::Object {
        return crate::line_matching::record_field(&text[unit.bytes.clone()])
            .map(|(_, value)| value);
    }
    if matches!(unit.kind, Kind::Return | Kind::Control) {
        return Some("");
    }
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
