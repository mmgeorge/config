use super::{ComparisonError, Location, state::ComparisonContext};
use crate::raw::RawDiff;
use forge_syntax::{
    profile::Outcome,
    source::SourceSide,
    syntax::normalized::{Kind, Role, Unit},
};
use std::{
    collections::{BTreeSet, HashMap},
    ops::Range,
    sync::Arc,
};

#[derive(Default)]
pub(crate) struct AffectedRegions {
    pub(crate) gaps: Vec<(Location, Location)>,
    pub(crate) anchors: Vec<(Location, Location)>,
    pub(crate) units: [Arc<[Unit]>; 2],
    pub(crate) indexes: [Vec<usize>; 2],
    /// Hunk-relative partitions in revised order. The original slices may
    /// cross when unique sibling fields trade places during reflow.
    pub(crate) reordered: HashMap<usize, Vec<(Range<usize>, Range<usize>)>>,
}

impl AffectedRegions {
    /// Count the affected units on both sides.
    fn selected(&self) -> usize {
        self.indexes.iter().map(Vec::len).sum()
    }
}

pub(crate) fn identify(
    context: &ComparisonContext<'_>,
    raw: &RawDiff,
) -> Result<AffectedRegions, ComparisonError> {
    let measurement = context.budget.profile().measure("comparison.affected");
    let mut work = AffectedRegions::default();
    let left = raw.source().old().text();
    let right = raw.source().new_side().text();
    let mut previous = (0, 0);
    let mut changed = 0;
    for edit in raw.hunks() {
        context.check()?;
        let a = left
            .get(edit.old_bytes.clone())
            .ok_or(ComparisonError::InvalidRange)?;
        let b = right
            .get(edit.new_bytes.clone())
            .ok_or(ComparisonError::InvalidRange)?;
        let prefix = forge_syntax::source::common_prefix_bytes(a, b);
        let suffix = forge_syntax::source::common_suffix_bytes(&a[prefix..], &b[prefix..]);
        let old = context.location(
            SourceSide::Old,
            edit.old_bytes.start + prefix..edit.old_bytes.end - suffix,
        );
        let new = context.location(
            SourceSide::New,
            edit.new_bytes.start + prefix..edit.new_bytes.end - suffix,
        );
        if old.bytes.start > previous.0 {
            work.anchors.push((
                context.location(SourceSide::Old, previous.0..old.bytes.start),
                context.location(SourceSide::New, previous.1..new.bytes.start),
            ));
        }
        previous = (old.bytes.end, new.bytes.end);
        changed += old.bytes.len() + new.bytes.len();
        work.gaps.push((old, new));
    }
    if previous.0 < left.len() {
        work.anchors.push((
            context.location(SourceSide::Old, previous.0..left.len()),
            context.location(SourceSide::New, previous.1..right.len()),
        ));
    }
    if !work.gaps.is_empty() && context.options.mode == super::MatchingMode::Automatic {
        let scan = context.budget.profile().measure("affected.paths");
        let mut skipped = 0;
        let mut pruned = 0;
        for i in 0..2 {
            let Some(root) = context.syntax[i] else {
                continue;
            };
            let Ok(units) = root.units(context.budget) else {
                context.check()?;
                continue;
            };
            let gap = |index: usize| {
                if i == 0 {
                    &work.gaps[index].0.bytes
                } else {
                    &work.gaps[index].1.bytes
                }
            };
            let mut index = 0;
            let mut start = 0;
            while let Some(unit) = units.get(index) {
                context.check()?;
                while start < work.gaps.len() && gap(start).end <= unit.bytes.start {
                    start += 1;
                }
                if start == work.gaps.len() {
                    skipped += units.len() - index;
                    // No later subtree can contain an edit.
                    pruned += 1;
                    break;
                }
                // Empty edits on a shared boundary cannot dirty the internals
                // of both adjacent declarations. Their parent owns the gap.
                if intersects(&unit.bytes, gap(start)) {
                    work.indexes[i].push(index);
                    index += 1;
                } else {
                    pruned += 1;
                    skipped += unit.subtree_end - index;
                    index = unit.subtree_end.max(index + 1);
                }
            }
            work.units[i] = units;
        }
        let direct = work.selected();
        scan.finish(Outcome::Completed, direct, changed);
        context
            .budget
            .profile()
            .measure("affected.pruned_ranges")
            .finish(Outcome::Completed, pruned, 0);
        let expansion = context.budget.profile().measure("affected.dependencies");
        expand(context, &mut work, [left, right])?;
        let reopened = work.selected() - direct;
        expansion.finish(Outcome::Completed, reopened, 0);
        context
            .budget
            .profile()
            .measure("affected.skipped_units")
            .finish(Outcome::Completed, skipped - reopened, 0);
    }
    measurement.finish(Outcome::Completed, work.selected(), changed);
    Ok(work)
}

/// A changed binding can invalidate references in an otherwise equal subtree.
/// Spelling nominates candidates only. The relationship pass verifies bindings.
fn expand(
    context: &ComparisonContext<'_>,
    work: &mut AffectedRegions,
    sources: [&str; 2],
) -> Result<(), ComparisonError> {
    let mut additions = [BTreeSet::new(), BTreeSet::new()];
    for side in 0..2 {
        let units = &work.units[side];
        // Whole-file additions and deletions have no retained local siblings.
        if work.indexes[side].len() == units.len() {
            continue;
        }
        let text = sources[side];
        let mut names = HashMap::<&str, Vec<Range<usize>>>::new();
        let mut scopes = Vec::new();
        for &index in &work.indexes[side] {
            context.check()?;
            let unit = &units[index];
            let (scope, name) = if unit.kind == Kind::Identifier
                && matches!(unit.role, Role::Name | Role::Parameter)
            {
                let Some(parent) = unit.parent else { continue };
                let declaration = &units[parent];
                if !matches!(
                    declaration.kind,
                    Kind::Binding | Kind::Type | Kind::Function
                ) && declaration.role != Role::Parameter
                {
                    continue;
                }
                let scope = if unit.role == Role::Parameter {
                    enclosing_scope(units, index)
                } else {
                    enclosing_scope(units, parent)
                };
                (scope, &text[unit.bytes.clone()])
            } else if matches!(unit.kind, Kind::Binding | Kind::Type | Kind::Function) {
                // Appending to a name leaves a zero-width edit at its edge
                // on the shorter side. Its enclosing declaration is dirty
                // even though neither adjacent leaf contains that point.
                let Some(subject) = &unit.subject else {
                    continue;
                };
                let gap = |pair: &(Location, Location)| {
                    if side == 0 {
                        pair.0.bytes.start
                    } else {
                        pair.1.bytes.start
                    }
                };
                let first = work.gaps.partition_point(|pair| gap(pair) < subject.start);
                let Some(pair) = work.gaps.get(first) else {
                    continue;
                };
                let bytes = if side == 0 {
                    &pair.0.bytes
                } else {
                    &pair.1.bytes
                };
                if !bytes.is_empty() || bytes.start > subject.end {
                    continue;
                }
                (enclosing_scope(units, index), &text[subject.clone()])
            } else {
                continue;
            };
            include_scope(names.entry(name).or_default(), scope.clone());
            include_scope(&mut scopes, scope);
        }
        if scopes.is_empty() {
            continue;
        }
        let lookup = context.budget.profile().measure("affected.reference_index");
        let mut examined = 0;
        let mut bytes = 0;
        let mut shadowed_until = HashMap::<&str, usize>::new();
        for scope in scopes {
            for index in scope {
                context.check()?;
                let unit = &units[index];
                if unit.kind != Kind::Identifier || unit.role == Role::Key {
                    continue;
                }
                examined += 1;
                bytes += unit.bytes.len();
                let spelling = &text[unit.bytes.clone()];
                let Some(owners) = names.get(spelling) else {
                    continue;
                };
                let owner = owners.partition_point(|range| range.end <= index);
                let Some(owner) = owners.get(owner).filter(|range| range.contains(&index)) else {
                    continue;
                };
                if work.indexes[side].binary_search(&index).is_ok() {
                    continue;
                }
                // An unchanged parameter shadows an outer binding throughout
                // its function. A peer in the same scope remains a competitor.
                if unit.role == Role::Parameter
                    || (unit.role == Role::Name
                        && unit
                            .parent
                            .is_some_and(|parent| units[parent].role == Role::Parameter))
                {
                    let local = enclosing_scope(units, index);
                    if local.start >= owner.start && local.end <= owner.end && &local != owner {
                        let end = shadowed_until.entry(spelling).or_default();
                        *end = (*end).max(local.end);
                    }
                }
                if shadowed_until.get(spelling).is_some_and(|&end| index < end) {
                    continue;
                }
                add_path(units, index, &mut additions[side]);
                // Reopen the matching endpoint even when the binding was
                // introduced or removed on only one side of an unchanged use.
                if let Some(other) = opposite_identifier(work, side, &unit.bytes) {
                    add_path(&work.units[1 - side], other, &mut additions[1 - side]);
                }
            }
        }
        lookup.finish(Outcome::Completed, examined, bytes);
    }
    for (indexes, extra) in work.indexes.iter_mut().zip(additions) {
        if !extra.is_empty() {
            indexes.extend(extra);
            indexes.sort_unstable();
            indexes.dedup();
        }
    }
    Ok(())
}

fn enclosing_scope(units: &[Unit], declaration: usize) -> Range<usize> {
    let mut parent = units[declaration].parent;
    while let Some(index) = parent {
        let unit = &units[index];
        if unit.role == Role::Body || matches!(unit.kind, Kind::Function | Kind::Type) {
            return index..unit.subtree_end;
        }
        parent = unit.parent;
    }
    0..units.len()
}

/// Preorder scopes nest or are disjoint. A later module declaration can
/// subsume an earlier local dependency, so merge overlapping suffixes.
fn include_scope(scopes: &mut Vec<Range<usize>>, scope: Range<usize>) {
    if scopes
        .last()
        .is_some_and(|last| last.start <= scope.start && scope.end <= last.end)
    {
        return;
    }
    while scopes.last().is_some_and(|last| last.start >= scope.start) {
        scopes.pop();
    }
    scopes.push(scope);
}

fn add_path(units: &[Unit], mut index: usize, selected: &mut BTreeSet<usize>) {
    while selected.insert(index) {
        let Some(parent) = units[index].parent else {
            break;
        };
        index = parent;
    }
}

fn opposite_identifier(work: &AffectedRegions, side: usize, bytes: &Range<usize>) -> Option<usize> {
    let start = work
        .anchors
        .partition_point(|(old, new)| (if side == 0 { old } else { new }).bytes.end <= bytes.start);
    let (old, new) = work.anchors.get(start)?;
    let (from, to) = if side == 0 { (old, new) } else { (new, old) };
    if from.bytes.start > bytes.start || bytes.end > from.bytes.end {
        return None;
    }
    let offset = to.bytes.start + (bytes.start - from.bytes.start);
    let units = &work.units[1 - side];
    let first = units.partition_point(|unit| unit.bytes.start < offset);
    (first..units.len())
        .take_while(|&i| units[i].bytes.start == offset)
        .find(|&i| units[i].kind == Kind::Identifier && units[i].bytes.len() == bytes.len())
}

fn intersects(bytes: &Range<usize>, gap: &Range<usize>) -> bool {
    if gap.is_empty() {
        bytes.start < gap.start && gap.start < bytes.end
    } else {
        bytes.start < gap.end && gap.start < bytes.end
    }
}
