//! Recover complete statements inside a wrapper, or a block header whose
//! closing delimiter lies outside the edit. Use normalized ownership only.
use super::{
    ComparisonContext, ComparisonError, ComparisonState, DiffUnit, IntralinePolicy, LineComparison,
    ParsedSource, hunk_lines, moved_line,
};
use forge_syntax::{
    source::SourceSide,
    syntax::normalized::{Kind, Role, Unit},
};
use std::collections::HashMap;

/// A new simple callee may reuse its entire argument list. This is textual
/// correspondence only. A different receiver or any argument edit opts out.
pub(super) fn unchanged_arguments(left: &DiffUnit<'_>, right: &DiffUnit<'_>) -> bool {
    fn arguments<'a>(
        unit: &'a DiffUnit<'_>,
    ) -> Option<impl Iterator<Item = (Option<Kind>, &'a str)>> {
        let [callee] = unit.initializer_call.as_deref()? else {
            return None;
        };
        let mut tokens = unit.tokens.iter().filter(|token| token.in_initializer_call);
        let name = tokens.next()?;
        if name.kind.is_some() || name.text != *callee || tokens.next()?.text != "(" {
            return None;
        }
        Some(tokens.map(|token| (token.kind, token.text)))
    }
    if left.subject != right.subject || left.lines.len() != 1 || right.lines.len() != 1 {
        return false;
    }
    let (Some(a), Some(b)) = (arguments(left), arguments(right)) else {
        return false;
    };
    a.eq(b)
}

pub(super) fn resolve(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
    [before, after]: [&ParsedSource; 2],
) -> Result<(), ComparisonError> {
    if before.has_errors()
        || after.has_errors()
        || state.affected.units.iter().any(|units| units.is_empty())
    {
        return Ok(());
    }
    let policy = IntralinePolicy::default();
    for (index, decision) in state.decisions.hunks.iter_mut().enumerate() {
        context.check()?;
        let hunk = &state.raw.hunks()[index];
        if decision.structural.is_some() || hunk.old_lines.is_empty() || hunk.new_lines.is_empty() {
            continue;
        }
        let Ok((old, new)) = hunk_lines(&state.raw, index, policy) else {
            continue;
        };
        if old.len() != hunk.old_lines.len()
            || new.len() != hunk.new_lines.len()
            || policy.validate(&old, &new).is_err()
        {
            continue;
        }
        let mut pairs = HashMap::new();
        for (side, source, bytes, lines) in [
            (0, before, &hunk.old_bytes, &old),
            (1, after, &hunk.new_bytes, &new),
        ] {
            let units = &state.affected.units[side];
            let mut start = bytes.start;
            for (offset, line) in lines.iter().enumerate() {
                let text = line.trim();
                let first = start + line.len() - line.trim_start().len();
                start += line.len();
                if source.source().bytes().get(start) == Some(&b'\r') {
                    start += 1;
                }
                start += 1;
                if text.is_empty() {
                    continue;
                }
                let pos = units.partition_point(|u| u.bytes.start < first);
                let Some((relative, unit)) = units[pos..]
                    .iter()
                    .take_while(|u| u.bytes.start == first)
                    .enumerate()
                    .find(|(_, u)| {
                        matches!(u.kind, Kind::Assignment | Kind::Binding | Kind::Return)
                    })
                else {
                    continue;
                };
                let Some(key) = identity(source, units, pos + relative, text) else {
                    continue;
                };
                let Some(owner) = enclosing_subject(source, units, unit) else {
                    continue;
                };
                let entry = pairs.entry((owner, unit.kind, key)).or_insert([None, None]);
                entry[side] = Some(if entry[side].is_some() {
                    None
                } else {
                    Some(offset)
                });
            }
        }
        let mut matches: Vec<_> = pairs
            .into_iter()
            .filter_map(|((_, kind, _), [a, b])| Some((a??, b??, kind)))
            .collect();
        matches.sort_by_key(|pair| pair.0);
        if matches.is_empty() || matches.windows(2).any(|w| w[0].1 >= w[1].1) {
            continue;
        }
        let mut rows = vec![LineComparison::default(); old.len() + new.len()];
        let mut remaining = policy.output_spans;
        let mut matched = false;
        for (a, b, kind) in matches {
            let i = hunk.old_lines.start + a;
            let j = hunk.new_lines.start + b;
            if kind == Kind::Assignment {
                let Some((x, _)) = old[a]
                    .find('{')
                    .and_then(|col| before.delimiter_partner(i, col))
                else {
                    continue;
                };
                let Some((y, _)) = new[b]
                    .find('{')
                    .and_then(|col| after.delimiter_partner(j, col))
                else {
                    continue;
                };
                if x < hunk.old_lines.end
                    || y < hunk.new_lines.end
                    || state.raw.opposite_line(x, SourceSide::Old) != y
                    || before.source_row(x) != after.source_row(y)
                    || !(old[a].starts_with(new[b]) || new[b].starts_with(old[a]))
                {
                    continue;
                }
            }
            let Some(row) = moved_line(before.source(), old[a], new[b], i, j, &mut remaining)
            else {
                continue;
            };
            rows[a].inline = Some(Vec::new());
            rows[old.len() + b] = row;
            matched = true;
        }
        if matched {
            decision.structural = Some(rows);
        }
    }
    Ok(())
}

fn enclosing_subject<'a>(source: &'a ParsedSource, units: &[Unit], unit: &Unit) -> Option<&'a str> {
    let mut parent = unit.parent;
    while let Some(index) = parent {
        let owner = units.get(index)?;
        if matches!(owner.kind, Kind::Function | Kind::Type | Kind::Control) {
            return source.source().text().get(owner.subject.clone()?);
        }
        parent = owner.parent;
    }
    None
}

fn identity<'a>(
    source: &'a ParsedSource,
    units: &[Unit],
    index: usize,
    text: &'a str,
) -> Option<(&'a str, &'a str)> {
    let unit = units.get(index)?;
    let subject = || source.source().text().get(unit.subject.clone()?);
    match unit.kind {
        Kind::Binding if unit.bytes.len() == text.len() => {
            let declared = subject()?;
            // A result list may gain another binding. Require the same first
            // name and the same complete initializer in the same scope.
            if unit.subject.as_ref()?.start == unit.bytes.start
                && let Some(value) = units
                    .get(index + 1..unit.subtree_end)?
                    .iter()
                    .find(|child| child.parent == Some(index) && child.role == Role::Value)
            {
                let first = declared.split(',').next()?.trim();
                if !first.is_empty() && first.chars().all(|c| c.is_alphanumeric() || c == '_') {
                    return Some((first, source.source().text().get(value.bytes.clone())?));
                }
            }
            // Some declaration nodes include the initializer in their subject.
            // Only shorten a complete single-name declarator at its assignment.
            let (name, value) = declared.split_once('=')?;
            let name = name.trim_end();
            if name.is_empty()
                || !name.chars().all(|c| c.is_alphanumeric() || c == '_')
                || value.trim().is_empty()
                || value.starts_with('=')
            {
                return None;
            }
            let start = unit.subject.as_ref()?.start.checked_sub(unit.bytes.start)?;
            Some((text.get(..start.checked_add(name.len())?)?, ""))
        }
        Kind::Return if unit.bytes.len() == text.len() => {
            let (head, _) = text.split_once(',')?;
            head.chars()
                .all(|c| c.is_alphanumeric() || c == '_' || c.is_whitespace())
                .then_some((head, ""))
        }
        Kind::Assignment if unit.bytes.len() > text.len() => {
            let target = subject()?;
            let (head, _) = text.split_once('{')?;
            head.starts_with(target).then_some((head, ""))
        }
        _ => None,
    }
}
