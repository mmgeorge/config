//! Reconcile unique reordered subjects without imposing a monotone ordering.
use std::collections::HashMap;

use crate::comparison::{
    ComparisonError, Relationship,
    state::{ComparisonContext, ComparisonState, HunkDecision},
};
use crate::intraline::{IntralinePolicy, IntralineResult, LineComparison};
use crate::matching::structural::moved_line;
use forge_syntax::syntax::normalized::{Kind, Unit};
use forge_syntax::{
    profile::Outcome,
    source::SourceSide::{New, Old},
};

#[derive(Clone, Copy)]
struct Row<'a> {
    hunk: usize,
    index: usize,
    line: usize,
    start: usize,
    text: &'a str,
}

#[derive(Hash, PartialEq, Eq)]
enum Key<'a> {
    Record(usize, &'a str, &'a str),
    Invocation(usize, usize, &'a str, &'a str),
    Field(&'a str),
    Binding(&'a str),
    Expression(&'a str),
}

/// Recover the nearest stable collection/declaration owner without visiting its children.
pub(super) fn owner<'a>(units: &[Unit], source: &'a str, byte: usize) -> Option<&'a str> {
    let mut at = units
        .partition_point(|unit| unit.bytes.start <= byte)
        .checked_sub(1);
    while let Some(index) = at {
        let unit = &units[index];
        if unit.bytes.start < byte && unit.bytes.end > byte {
            if unit.kind == Kind::Sequence {
                let text = &source[unit.bytes.clone()];
                if let Some((key, _)) = text
                    .strip_prefix('[')
                    .and_then(|s| s.trim_start().strip_prefix('"'))
                    .and_then(|s| s.split_once('"'))
                {
                    return Some(key);
                }
            }
            if let Some(subject) = &unit.subject
                && matches!(
                    unit.kind,
                    Kind::Binding | Kind::Function | Kind::Type | Kind::Field
                )
            {
                return Some(&source[subject.clone()]);
            }
        }
        at = unit.parent;
    }
    None
}

fn key(line: &str, hunk: usize) -> Option<Key<'_>> {
    let text = line.trim();
    if let Some((field, id)) = crate::line_matching::record_field(text) {
        return Some(Key::Record(hunk, field, id));
    }
    let identifier =
        |name: &str| !name.is_empty() && name.chars().all(|c| c.is_alphanumeric() || c == '_');
    if let Some((name, value)) = text.split_once(':')
        && identifier(name)
        && value.trim_start().starts_with('{')
        && value.trim_end_matches(',').ends_with('}')
    {
        return Some(Key::Field(name));
    }
    for prefix in ["const ", "let ", "var ", "local "] {
        if let Some(tail) = text.strip_prefix(prefix)
            && let Some((name, _)) = tail.split_once('=')
            && identifier(name.trim())
        {
            return Some(Key::Binding(name.trim()));
        }
    }
    if text.starts_with("|| ")
        || text.starts_with("&& ")
        || text.contains(" += ")
        || text.strip_suffix(',').is_some_and(identifier)
    {
        return Some(Key::Expression(text));
    }
    None
}

pub(super) fn resolve(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    let timer = context
        .budget
        .profile()
        .measure("relationships.displaced_rows");
    let mut index = HashMap::new();
    let mut proposals = Vec::new();
    for (i, h) in state.raw.hunks().iter().enumerate() {
        for (side, source, lines, bytes, base) in [
            (0, state.raw.source().old(), &h.old_lines, &h.old_bytes, 0),
            (
                1,
                state.raw.source().new_side(),
                &h.new_lines,
                &h.new_bytes,
                h.old_lines.len(),
            ),
        ] {
            let mut start = bytes.start;
            for (offset, line) in source.text()[bytes.clone()]
                .split_inclusive('\n')
                .enumerate()
            {
                context.check()?;
                let text = line.trim_end_matches(['\r', '\n']);
                let row = Row {
                    hunk: i,
                    index: base + offset,
                    line: lines.start + offset,
                    start,
                    text,
                };
                start += line.len();
                let Some(key) = key(text, i).or_else(|| invocation(state, side, row)) else {
                    continue;
                };
                let scope = owner(
                    &state.affected.units[side],
                    source.text(),
                    row.start + text.len() - text.trim_start().len(),
                );
                let entry = index.entry((scope, key)).or_insert([None, None]);
                entry[side] = Some(if entry[side].is_none() {
                    Some(row)
                } else {
                    None
                });
            }
        }
    }
    for ((scope, key), [left, right]) in index {
        let (Some(Some(a)), Some(Some(b))) = (left, right) else {
            continue;
        };
        // A displaced comment is compared at its destination, but its source
        // remains visible alongside the owner to preserve the documented unit.
        if b.line > 0 && state.decisions.comments.contains_key(&(b.line - 1)) {
            continue;
        }
        if state.decisions.extractions.iter().any(|link| {
            link.original.contains(&a.line)
                || link.destination.contains(&b.line)
                || link.call == b.line
        }) {
            continue;
        }
        let old = &state.decisions.hunks[a.hunk];
        let new = &state.decisions.hunks[b.hunk];
        let incoming = new.structural.as_ref().map(|rows| &rows[b.index]);
        if incoming.is_some_and(|r| {
            r.inline.is_some()
                || r.structural
                    .as_ref()
                    .is_some_and(|s| s.new.len() > 1 || s.old.len() > 1)
        }) || old
            .structural
            .as_ref()
            .is_some_and(|rows| rows[a.index].inline.is_some())
        {
            continue;
        }
        if a.hunk == b.hunk {
            let h = &state.raw.hunks()[a.hunk];
            let a_index = a.index;
            let b_index = b.index - h.old_lines.len();
            if old.structural.is_none()
                && old.replacement.as_ref().is_some_and(|run| {
                    run.pairs
                        .iter()
                        .any(|pair| pair.old == a_index || pair.new == b_index)
                })
            {
                continue;
            }
            if !matches!(
                key,
                Key::Record(..) | Key::Invocation(..) | Key::Field(_) | Key::Expression(_)
            ) && a_index == b_index
            {
                continue;
            }
        } else {
            // Ordered declaration boundaries can separate a reordered binding
            // from its edited initializer. Require a unique name under the
            // same known owner before crossing a raw boundary with changed text.
            if !matches!(key, Key::Field(_) | Key::Expression(_))
                && a.text.trim() != b.text.trim()
                && !(matches!(key, Key::Binding(_)) && scope.is_some())
            {
                continue;
            }
            let b_index = b.index - state.raw.hunks()[b.hunk].old_lines.len();
            if old.structural.is_none()
                && old
                    .replacement
                    .as_ref()
                    .is_some_and(|run| run.pairs.iter().any(|pair| pair.old == a.index))
                || new.structural.is_none()
                    && new
                        .replacement
                        .as_ref()
                        .is_some_and(|run| run.pairs.iter().any(|pair| pair.new == b_index))
            {
                continue;
            }
        }
        if let Some(row) = moved_line(
            state.raw.source().old(),
            a.text,
            b.text,
            a.line,
            b.line,
            &mut IntralinePolicy::default().output_spans,
        ) {
            proposals.push((a, b, row));
        }
    }
    proposals.sort_by_key(|(_, b, _)| b.line);
    let count = proposals.len();
    for (a, b, row) in proposals {
        let old = &state.raw.hunks()[a.hunk];
        let new = &state.raw.hunks()[b.hunk];
        let before = rows(&mut state.decisions.hunks[a.hunk], old);
        before[a.index] = LineComparison {
            inline: Some(Vec::new()),
            ..Default::default()
        };
        rows(&mut state.decisions.hunks[b.hunk], new)[b.index] = row;
        if a.hunk != b.hunk {
            state.decisions.hunks[a.hunk].displaced = true;
            state.decisions.hunks[b.hunk].displaced = true;
            let left = context.location(Old, a.start..a.start + a.text.len());
            let right = context.location(New, b.start..b.start + b.text.len());
            if !state.relationships.iter().any(|r| {
                matches!(r, Relationship::Move(x, y)
                if left.bytes.contains(&x.bytes.start) && right.bytes.contains(&y.bytes.start))
            }) {
                state.relationships.push(Relationship::Move(left, right));
            }
        }
    }
    timer.finish(Outcome::Completed, count, 0);
    Ok(())
}

pub(super) fn rows<'a>(
    decision: &'a mut HunkDecision,
    hunk: &crate::RawHunk,
) -> &'a mut [LineComparison] {
    let offset = hunk.old_lines.len();
    decision.structural.get_or_insert_with(|| {
        let mut rows = vec![LineComparison::default(); offset + hunk.new_lines.len()];
        if let Some(run) = &decision.replacement
            && let IntralineResult::Emphasis { new, .. } = &run.emphasis
        {
            for pair in &run.pairs {
                rows[pair.old].inline = Some(Vec::new());
                rows[offset + pair.new] = LineComparison {
                    counterpart: Some(hunk.old_lines.start + pair.old),
                    inline: Some(run.removal[pair.new].clone()),
                    spans: new[pair.new].clone(),
                    ..Default::default()
                };
            }
        }
        rows
    })
}

/// Once exact siblings have moved away, a changed invocation can still
/// retain its receiver and all arguments. Pair it only within the same edit.
fn invocation<'a>(state: &ComparisonState, side: usize, row: Row<'a>) -> Option<Key<'a>> {
    let decision = &state.decisions.hunks[row.hunk];
    if !decision.displaced {
        return None;
    }
    let comparison = decision.structural.as_ref()?.get(row.index)?;
    if comparison.inline.is_some() || comparison.structural.is_some() {
        return None;
    }
    let text = row.text.trim();
    let start = row.start + row.text.len() - row.text.trim_start().len();
    let (parent, unit) = super::exact::sibling(state, side, start)?;
    if unit.kind != Kind::Call || !matches!(text.get(unit.bytes.end - start..), Some("" | ";")) {
        return None;
    }
    let target = unit.subject.as_ref()?;
    if target.start != start {
        return None;
    }
    let (target, arguments) = text.split_at_checked(target.len())?;
    let (receiver, method) = target.rsplit_once('.')?;
    if receiver.is_empty()
        || method.is_empty()
        || !method.chars().all(|c| c.is_alphanumeric() || c == '_')
    {
        return None;
    }
    Some(Key::Invocation(row.hunk, parent, receiver, arguments))
}
