//! Recover displaced syntax after complete moves and extractions have claimed their ranges.
use crate::comparison::{
    ComparisonError, Relationship,
    state::{ComparisonContext, ComparisonState},
};
use forge_syntax::{
    profile::Outcome,
    source::SourceSide::{New, Old},
    syntax::normalized::{Kind, Role, Unit},
};
use std::{
    collections::{BTreeMap, HashMap},
    ops::Range,
};

struct Fragment<'a> {
    bytes: Range<usize>,
    owner: &'a str,
    kind: Kind,
}

#[derive(PartialEq, Eq)]
struct Call<'a> {
    caller: Option<&'a str>,
    arguments: &'a str,
}

#[derive(Default)]
struct Index<'a> {
    owners: HashMap<&'a str, Option<Kind>>,
    containers: HashMap<&'a str, &'a str>,
    calls: HashMap<&'a str, Option<Call<'a>>>,
    unique: HashMap<(Kind, &'a str), Option<Fragment<'a>>>,
}

/// Keep exact fragments only when the enclosing declarations explain the displacement.
pub(in crate::comparison::pipeline) fn resolve(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    let Some([before, after]) = context.roots() else {
        return Ok(());
    };
    if before.has_errors()
        || after.has_errors()
        || state.affected.units.iter().any(|u| u.is_empty())
        || !state
            .raw
            .hunks()
            .iter()
            .any(|h| h.old_lines.len() > 1 || h.new_lines.len() > 1)
    {
        return Ok(());
    }
    let phase = context
        .budget
        .profile()
        .measure("structural.retained_fragments");
    let left = index(context, &state.affected.units[0], before.source().text())?;
    let right = index(context, &state.affected.units[1], after.source().text())?;
    let mut pairs = Vec::new();
    let mut returns = HashMap::<_, Vec<_>>::new();
    for (key, entry) in &left.unique {
        context.check()?;
        let (Some(a), Some(Some(b))) = (entry, right.unique.get(key)) else {
            continue;
        };
        let hunks = state.raw.hunks();
        let i = hunks.partition_point(|h| h.old_bytes.end <= a.bytes.start);
        let j = hunks.partition_point(|h| h.new_bytes.end <= b.bytes.start);
        if !hunks
            .get(i)
            .is_some_and(|h| h.old_bytes.contains(&a.bytes.start))
            || !hunks
                .get(j)
                .is_some_and(|h| h.new_bytes.contains(&b.bytes.start))
        {
            continue;
        }
        if a.owner == b.owner
            && matches!(a.kind, Kind::Return | Kind::Comment)
            && left.owners.get(a.owner) == Some(&Some(Kind::Function))
            && right.owners.get(b.owner) == Some(&Some(Kind::Function))
        {
            if a.kind == Kind::Return {
                returns
                    .entry(a.owner)
                    .or_default()
                    .push((a.bytes.clone(), b.bytes.clone()));
            } else if left.containers.get(a.owner) != right.containers.get(b.owner) {
                pairs.push((a.bytes.clone(), b.bytes.clone()));
            }
        } else if a.owner != b.owner && displaced(&left, &right, a, b, i != j) {
            pairs.push((a.bytes.clone(), b.bytes.clone()));
        }
    }
    // Reindentation alone does not displace a return. Require an actual
    // inversion in the sequence of uniquely identifiable return statements.
    for mut group in returns.into_values() {
        group.sort_unstable_by_key(|(a, _)| a.start);
        let mut maximum = 0;
        let mut earlier = Vec::new();
        for (_, b) in &group {
            earlier.push(maximum);
            maximum = maximum.max(b.start);
        }
        let mut minimum = usize::MAX;
        for ((a, b), previous) in group.into_iter().zip(earlier).rev() {
            let inverted = previous > b.start || minimum < b.start;
            minimum = minimum.min(b.start);
            if inverted {
                pairs.push((a, b));
            }
        }
    }
    // A surviving return can contain a surviving call. Keep the outermost
    // pair and never claim either endpoint of a previously resolved transfer.
    pairs.sort_unstable_by_key(|(a, b)| (a.start, std::cmp::Reverse(a.end), b.start));
    // A previous pass may already have matched the initializer. Promote it
    // only if its offset is identical inside both complete statements.
    let mut nested = BTreeMap::new();
    for (index, link) in state.relationships.iter().enumerate() {
        if let Relationship::Move(a, b) = link {
            nested.insert(a.bytes.start, (index, a.bytes.clone(), b.bytes.clone()));
        }
    }
    let mut occupied = [BTreeMap::new(), BTreeMap::new()];
    for link in &state.relationships {
        context.check()?;
        let (x, y) = match link {
            Relationship::Move(x, y) => (x, y),
            Relationship::Extraction(x, y, call) => {
                occupied[1].insert(call.bytes.start, call.bytes.end);
                (x, y)
            }
            Relationship::Rename(..) => continue,
        };
        occupied[0].insert(x.bytes.start, x.bytes.end);
        occupied[1].insert(y.bytes.start, y.bytes.end);
    }
    let mut count = 0;
    for (a, b) in pairs {
        context.check()?;
        let prior = occupied
            .iter()
            .zip([&a, &b])
            .map(|(ranges, r)| {
                ranges
                    .range(..r.end)
                    .next_back()
                    .filter(|(_, end)| **end > r.start)
                    .map(|(&start, _)| start)
            })
            .collect::<Vec<_>>();
        let replace = match prior.as_slice() {
            [None, None] => None,
            [Some(from), Some(to)] => {
                let Some((index, x, y)) = nested.get(from) else {
                    continue;
                };
                if x.start < a.start
                    || y.start < b.start
                    || y.start != *to
                    || x.end > a.end
                    || y.end > b.end
                    || x.start - a.start != y.start - b.start
                    || x.len() != y.len()
                    || occupied[0]
                        .range(..x.start)
                        .next_back()
                        .is_some_and(|(_, &end)| end > a.start)
                    || occupied[1]
                        .range(..y.start)
                        .next_back()
                        .is_some_and(|(_, &end)| end > b.start)
                {
                    continue;
                }
                occupied[0].remove(from);
                occupied[1].remove(to);
                Some(*index)
            }
            _ => continue,
        };
        occupied[0].insert(a.start, a.end);
        occupied[1].insert(b.start, b.end);
        let link = Relationship::Move(context.location(Old, a), context.location(New, b));
        if let Some(index) = replace {
            state.relationships[index] = link;
        } else {
            state.relationships.push(link);
        }
        count += 1;
    }
    phase.finish(Outcome::Completed, count, 0);
    Ok(())
}

/// Distinguish a helper inlined into its sole caller, a new extraction,
/// and an implementation whose caller changed targets without changing arguments.
fn displaced(
    left: &Index<'_>,
    right: &Index<'_>,
    a: &Fragment<'_>,
    b: &Fragment<'_>,
    across_hunks: bool,
) -> bool {
    let (Some(Some(old)), Some(Some(new))) = (left.owners.get(a.owner), right.owners.get(b.owner))
    else {
        return false;
    };
    if old != new {
        return false;
    }
    if *old == Kind::Type {
        return a.kind == Kind::Field
            && left.owners.get(b.owner) == Some(&Some(Kind::Type))
            && right.owners.get(a.owner) == Some(&Some(Kind::Type));
    }
    let old_call = left.calls.get(a.owner).and_then(Option::as_ref);
    let new_call = right.calls.get(b.owner).and_then(Option::as_ref);
    if a.kind != Kind::Comment
        && !right.owners.contains_key(a.owner)
        && old_call.is_some_and(|call| call.caller == Some(b.owner))
        && left.owners.get(b.owner) == Some(&Some(Kind::Function))
    {
        return true;
    }
    if a.kind == Kind::Binding
        && !left.owners.contains_key(b.owner)
        && new_call.is_some_and(|call| call.caller == Some(a.owner))
        && right.owners.get(a.owner) == Some(&Some(Kind::Function))
    {
        return true;
    }
    across_hunks && old_call.is_some() && old_call == new_call && !left.owners.contains_key(b.owner)
}

/// Count stable competitors as well as edited ones so an untouched copy cancels a transfer.
fn index<'a>(
    context: &ComparisonContext<'_>,
    units: &[Unit],
    text: &'a str,
) -> Result<Index<'a>, ComparisonError> {
    let mut result = Index::default();
    let mut scopes = Vec::new();
    for (i, unit) in units.iter().enumerate() {
        context.check()?;
        while let Some(&(end, _, _)) = scopes.last() {
            if end > i {
                break;
            }
            scopes.pop();
        }
        let parent = scopes.last().and_then(|&(_, _, name)| name);
        let word = unit.subject.as_ref().and_then(|r| text.get(r.clone()));
        if matches!(unit.kind, Kind::Function | Kind::Type) {
            scopes.push((unit.subtree_end, unit.kind, word));
            if let Some(name) = word {
                if let Some(container) = parent {
                    result.containers.insert(name, container);
                }
                result
                    .owners
                    .entry(name)
                    .and_modify(|v| *v = None)
                    .or_insert(Some(unit.kind));
            }
            continue;
        }
        if unit.kind == Kind::Call
            && let Some(target) = word
            && let Some(end) = unit.subject.as_ref().map(|r| r.end)
            && let Some(arguments) = text.get(end..unit.bytes.end)
        {
            result
                .calls
                .entry(target)
                .and_modify(|v| *v = None)
                .or_insert(Some(Call {
                    caller: parent,
                    arguments,
                }));
        }
        let mut bytes = unit.bytes.clone();
        let (kind, owner) = match unit.kind {
            Kind::Comment => {
                let Some(next) = units
                    .get(unit.subtree_end)
                    .filter(|u| u.kind == Kind::Function)
                else {
                    continue;
                };
                let Some(name) = next.subject.as_ref().and_then(|r| text.get(r.clone())) else {
                    continue;
                };
                (Kind::Comment, name)
            }
            _ => {
                let Some(owner) = parent else { continue };
                let kind = if unit.role == Role::Target
                    && unit.parent.is_some_and(|p| units[p].kind == Kind::Call)
                {
                    Kind::Call
                } else if unit.kind == Kind::Binding
                    || (unit.role == Role::Name
                        && scopes.last().is_some_and(|&(_, k, _)| k == Kind::Type))
                {
                    let start = text[..bytes.start].rfind('\n').map_or(0, |n| n + 1);
                    let row = text[start..].split('\n').next().unwrap_or_default();
                    bytes =
                        start + row.len() - row.trim_start().len()..start + row.trim_end().len();
                    if unit.kind == Kind::Binding {
                        Kind::Binding
                    } else {
                        Kind::Field
                    }
                } else if unit.kind == Kind::Return
                    || (unit.kind == Kind::Expression
                        && !matches!(unit.role, Role::Body | Role::Parameter)
                        && unit.subtree_end > i + 1)
                {
                    unit.kind
                } else {
                    continue;
                };
                (kind, owner)
            }
        };
        let Some(value) = text
            .get(bytes.clone())
            .filter(|s| !s.is_empty() && !s.contains('\n'))
        else {
            continue;
        };
        result
            .unique
            .entry((kind, value))
            .and_modify(|v| *v = None)
            .or_insert(Some(Fragment { bytes, owner, kind }));
    }
    Ok(result)
}
