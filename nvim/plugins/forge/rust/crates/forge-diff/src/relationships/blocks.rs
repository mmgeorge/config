//! Expand a unique moved block header in both directions within its syntax boundaries.
use crate::{
    comparison::{
        ComparisonError, Relationship,
        state::{ComparisonContext, ComparisonState},
    },
    intraline::{IntralinePolicy, LineComparison},
    matching::structural::moved_line,
};
use forge_syntax::{
    profile::Outcome,
    source::SourceSide::{New, Old},
    syntax::normalized::Kind,
};
use std::collections::{HashMap, HashSet};

mod callback;
mod guards;

#[derive(Clone, Copy)]
struct Endpoint {
    hunk: usize,
    line: usize,
    byte: usize,
    close: usize,
}

pub(super) fn resolve(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    let Some([before, after]) = context.roots() else {
        return Ok(());
    };
    let timer = context.budget.profile().measure("relationships.blocks");
    let mut headers = HashMap::new();
    let mut bodies = HashMap::new();
    let mut scanned = HashSet::new();
    let mut fields = HashMap::new();
    for (index, edit) in state.raw.hunks().iter().enumerate() {
        for (side, source, lines, bytes) in [
            (0, before, &edit.old_lines, &edit.old_bytes),
            (1, after, &edit.new_lines, &edit.new_bytes),
        ] {
            let mut byte = bytes.start;
            for line in lines.clone() {
                context.check()?;
                let Some(text) = source.source_row(line) else {
                    break;
                };
                let start = byte;
                byte += text.len() + 1;
                if source.source().bytes().get(byte - 1) == Some(&b'\r') {
                    byte += 1;
                }
                let header = text.trim();
                if !header.ends_with('{') || header.starts_with("if ") {
                    continue;
                }
                let field = if header.contains('(') {
                    None
                } else {
                    let first = start + text.len() - text.trim_start().len();
                    let Some((parent, unit)) = super::exact::sibling(state, side, first) else {
                        continue;
                    };
                    if unit.kind != Kind::Field {
                        continue;
                    }
                    let (Some(owner), Some(name)) = (unit.parent, &unit.subject) else {
                        continue;
                    };
                    // An untouched duplicate under this same object also vetoes
                    // the key. Visit direct siblings only once per object.
                    let text = source.source().text();
                    let units = &state.affected.units[side];
                    if scanned.insert((side, owner)) {
                        let mut child = owner + 1;
                        while child < units[owner].subtree_end {
                            context.check()?;
                            let item = &units[child];
                            if item.kind == Kind::Field
                                && let Some(key) = &item.subject
                            {
                                fields
                                    .entry((side, owner, &text[key.clone()]))
                                    .and_modify(|unique| *unique = false)
                                    .or_insert(true);
                            }
                            child = item.subtree_end;
                        }
                    }
                    if fields.get(&(side, owner, &text[name.clone()])) != Some(&true) {
                        continue;
                    }
                    Some(parent)
                };
                let Some((close, _)) = source.delimiter_partner(line, text.rfind('{').unwrap())
                else {
                    continue;
                };
                if close <= line || !lines.contains(&close) {
                    continue;
                }
                let conversion = callback::identity(source, line, close, side == 0).filter(|_| {
                    if side == 0 {
                        line > lines.start
                    } else {
                        close + 1 < lines.end
                    }
                });
                let endpoint = Endpoint {
                    hunk: index,
                    line,
                    close,
                    byte: start,
                };
                for key in std::iter::once((header, "")).chain(conversion) {
                    let entry = headers.entry((field, key)).or_insert([None, None]);
                    entry[side] = Some(if entry[side].is_some() {
                        None
                    } else {
                        Some(endpoint)
                    });
                }
                // A shared prologue alone is weak evidence. Require matching
                // documentation and owner, then verify the entire body below.
                let units = &state.affected.units[side];
                let first = units.partition_point(|unit| unit.bytes.start < start);
                if line > lines.start
                    && let Some(comment) = source.comment_body(line - 1)
                    && !comment.is_empty()
                    && let Some(unit) = units[first..]
                        .iter()
                        .take_while(|u| u.bytes.start < byte)
                        .find(|u| u.kind == Kind::Function)
                {
                    let text = source.source().text();
                    let owner = unit.parent.map(|i| {
                        text[units[i].bytes.clone()]
                            .lines()
                            .next()
                            .unwrap_or_default()
                            .trim()
                    });
                    let documentation = &source.source_row(line - 1).unwrap()[comment];
                    let entry = bodies.entry((owner, documentation)).or_insert([None, None]);
                    entry[side] = Some(if entry[side].is_some() {
                        None
                    } else {
                        Some(endpoint)
                    });
                }
            }
        }
    }
    let mut pairs: Vec<_> = headers
        .into_values()
        .filter_map(|[a, b]| Some((a??, b??)))
        .collect();
    let claimed: HashSet<_> = pairs
        .iter()
        .flat_map(|(a, b)| [(Old, a.line), (New, b.line)])
        .collect();
    pairs.extend(bodies.into_values().filter_map(|[a, b]| {
        let (a, b) = (a??, b??);
        (!claimed.contains(&(Old, a.line)) && !claimed.contains(&(New, b.line))).then_some((a, b))
    }));
    pairs.sort_by_key(|(a, b)| (a.line, b.line));
    let mut count = 0;
    let mut end = 0;
    for (a, b) in pairs {
        context.check()?;
        if a.line < end
            || a.hunk == b.hunk
            || state
                .decisions
                .extractions
                .iter()
                .any(|link| link.original.contains(&a.line) || link.destination.contains(&b.line))
        {
            continue;
        }
        let left = &state.raw.hunks()[a.hunk];
        let right = &state.raw.hunks()[b.hunk];
        let old: Vec<_> = (a.line..=a.close)
            .map(|i| before.source_row(i).unwrap().trim())
            .collect();
        let new: Vec<_> = (b.line..=b.close)
            .map(|i| after.source_row(i).unwrap().trim())
            .collect();
        let mut matches = align(&old, &new, a, b);
        let converted = callback::converted(before, after, a, b);
        if converted {
            matches.retain(|&(i, j)| i != a.line && i != a.close && j != b.line && j != b.close);
            matches.extend([
                (a.line, b.line),
                (a.close, b.close),
                (a.line - 1, b.close + 1),
            ]);
        } else if old[0] != new[0] {
            if !retained_body(&old, &new) {
                continue;
            }
            matches.retain(|&(i, j)| i != a.line && j != b.line);
            matches.push((a.line, b.line));
        }
        let guards = guards::match_expanded(&old, &new, a.line, b.line);
        if !guards.is_empty() {
            let original: std::collections::HashSet<_> =
                guards.iter().map(|guard| guard.original).collect();
            let expanded: std::collections::HashSet<_> = guards
                .iter()
                .flat_map(|guard| guard.lines.clone())
                .collect();
            matches.retain(|(i, j)| !original.contains(i) && !expanded.contains(j));
        }
        if !matches.iter().any(|&(i, j)| {
            i > a.line
                && i < a.close
                && before.source_row(i).map(str::trim) == after.source_row(j).map(str::trim)
                && before
                    .source_row(i)
                    .is_some_and(|s| s.chars().any(char::is_alphanumeric))
        }) {
            continue;
        }
        let mut first = (a.line, b.line);
        while !converted && first.0 > left.old_lines.start && first.1 > right.new_lines.start {
            let prev = before.source_row(first.0 - 1).map(str::trim);
            if prev != after.source_row(first.1 - 1).map(str::trim) || prev == Some("") {
                break;
            }
            first = (first.0 - 1, first.1 - 1);
            matches.push(first);
        }
        if first.0 > left.old_lines.start
            && b.close + 1 < right.new_lines.end
            && before.source_row(first.0 - 1) == Some("")
            && after.source_row(b.close + 1) == Some("")
        {
            matches.push((first.0 - 1, b.close + 1));
        }
        let mut remaining = IntralinePolicy::default().output_spans;
        for (i, j) in matches {
            context.check()?;
            let original = before.source_row(i).unwrap();
            let current = after.source_row(j).unwrap();
            let Some(mut row) =
                moved_line(before.source(), original, current, i, j, &mut remaining)
            else {
                continue;
            };
            if converted && i != a.close && original.trim() != current.trim() {
                callback::emphasize(&mut row, before.source(), original, current, i, i < a.line);
            }
            let x = i - left.old_lines.start;
            let y = right.old_lines.len() + j - right.new_lines.start;
            if super::displaced::rows(&mut state.decisions.hunks[a.hunk], left)[x]
                .inline
                .is_some()
                || super::displaced::rows(&mut state.decisions.hunks[b.hunk], right)[y]
                    .inline
                    .is_some()
            {
                continue;
            }
            super::displaced::rows(&mut state.decisions.hunks[a.hunk], left)[x] = LineComparison {
                inline: Some(Vec::new()),
                ..Default::default()
            };
            super::displaced::rows(&mut state.decisions.hunks[b.hunk], right)[y] = row;
        }
        for guard in guards {
            let x = guard.original - left.old_lines.start;
            let y = right.old_lines.len() + guard.lines.start - right.new_lines.start;
            if super::displaced::rows(&mut state.decisions.hunks[a.hunk], left)[x]
                .inline
                .is_some()
                || super::displaced::rows(&mut state.decisions.hunks[b.hunk], right)[y..y + 3]
                    .iter()
                    .any(|r| r.inline.is_some())
            {
                continue;
            }
            let Some(rows) = guard.compare(before, after, &mut remaining) else {
                continue;
            };
            super::displaced::rows(&mut state.decisions.hunks[a.hunk], left)[x].inline =
                Some(Vec::new());
            for (slot, row) in super::displaced::rows(&mut state.decisions.hunks[b.hunk], right)
                [y..y + 3]
                .iter_mut()
                .zip(rows)
            {
                *slot = row;
            }
        }
        // Adjacent deletion and creation partitions can share a terminal
        // delimiter. Keep the new boundary neutral without claiming the
        // original again, which now belongs to the displaced block.
        if a.close + 1 == left.old_lines.end
            && left.new_lines.is_empty()
            && let Some(next) = state.raw.hunks().get(a.hunk + 1)
            && next.old_lines.is_empty()
            && next.old_lines.start == left.old_lines.end
            && next.new_lines.start == left.new_lines.end
            && let Some(last) = next.new_lines.clone().last()
            && before.source_row(a.close) == after.source_row(last)
            && after
                .source_row(last)
                .is_some_and(forge_syntax::syntax::delimiters_only)
            && after
                .delimiter_owner(last)
                .is_some_and(|owner| next.new_lines.contains(&owner.start.0))
        {
            let rows = super::displaced::rows(&mut state.decisions.hunks[a.hunk + 1], next);
            rows[last - next.new_lines.start].structural = Some(crate::StructuralRow {
                old: next.old_lines.clone(),
                new: last..last + 1,
                change: crate::StructuralChange::Preserved,
            });
        }
        state.decisions.hunks[a.hunk].displaced = true;
        state.decisions.hunks[b.hunk].displaced = true;
        state.relationships.push(Relationship::Move(
            context.location(Old, a.byte..block_end(before, a)),
            context.location(New, b.byte..block_end(after, b)),
        ));
        end = a.close + 1;
        count += 1;
    }
    timer.finish(Outcome::Completed, count, 0);
    Ok(())
}

/// Allow an unchanged body or a literal parameterized in the new signature.
/// Preserve punctuation, call names, statement order and every other token.
fn retained_body(old: &[&str], new: &[&str]) -> bool {
    let separator = |c: char| !c.is_alphanumeric() && c != '_';
    if old.len() != new.len() {
        return false;
    }
    let mut parameter = None;
    for (&left, &right) in old[1..].iter().zip(&new[1..]) {
        if left == right {
            continue;
        }
        if left.matches(separator).ne(right.matches(separator)) {
            return false;
        }
        for (a, b) in left.split(separator).zip(right.split(separator)) {
            if a == b {
                continue;
            }
            if a.is_empty()
                || !a.bytes().all(|c| c.is_ascii_digit())
                || !b.starts_with(char::is_alphabetic)
                || !new[0].split(separator).any(|word| word == b)
                || old[0].split(separator).any(|word| word == b)
                || parameter.is_some_and(|pair| pair != (a, b))
            {
                return false;
            }
            parameter = Some((a, b));
        }
    }
    true
}

fn align(old: &[&str], new: &[&str], a: Endpoint, b: Endpoint) -> Vec<(usize, usize)> {
    let mut input = imara_diff::InternedInput::default();
    input.update_before(old.iter().copied());
    input.update_after(new.iter().copied());
    let diff = imara_diff::Diff::compute(imara_diff::Algorithm::Histogram, &input);
    let mut matches = Vec::new();
    let mut position = (0, 0);
    for edit in diff.hunks() {
        for (i, j) in
            (position.0..edit.before.start as usize).zip(position.1..edit.after.start as usize)
        {
            matches.push((a.line + i, b.line + j));
        }
        let left = edit.before.start as usize..edit.before.end as usize;
        let right = edit.after.start as usize..edit.after.end as usize;
        position = (left.end, right.end);
        if left.len() == 1
            && !right.is_empty()
            && !old[left.start].is_empty()
            && new[right.start].starts_with(old[left.start])
        {
            matches.push((a.line + left.start, b.line + right.start));
        } else if left.len() == 1
            && right.len() == 1
            && left.start > 0
            && right.start > 0
            && old[left.start - 1] == new[right.start - 1]
            && old.get(left.end) == new.get(right.end)
        {
            matches.push((a.line + left.start, b.line + right.start));
        } else if IntralinePolicy::default()
            .validate(&old[left.clone()], &new[right.clone()])
            .is_ok()
        {
            for pair in crate::line_matching::align_lines(&old[left.clone()], &new[right.clone()]) {
                matches.push((
                    a.line + left.start + pair.old,
                    b.line + right.start + pair.new,
                ));
            }
        }
    }
    matches.extend((a.line + position.0..=a.close).zip(b.line + position.1..=b.close));
    matches
}

fn block_end(source: &forge_syntax::syntax::ParsedSource, endpoint: Endpoint) -> usize {
    let text = &source.source().text()[endpoint.byte..];
    endpoint.byte
        + text
            .split_inclusive('\n')
            .take(endpoint.close - endpoint.line + 1)
            .map(str::len)
            .sum::<usize>()
}
