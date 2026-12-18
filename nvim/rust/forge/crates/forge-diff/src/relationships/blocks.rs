//! Expand a unique moved block header in both directions within its syntax boundaries.
use crate::{
    comparison::{ComparisonError, Relationship, state::{ComparisonContext, ComparisonState}},
    intraline::{IntralinePolicy, LineComparison},
    matching::structural::moved_line,
};
use forge_syntax::{profile::Outcome, source::SourceSide::{Old, New}};
use std::collections::HashMap;

mod guards;
mod callback;

#[derive(Clone, Copy)]
struct Endpoint {
    hunk: usize,
    line: usize,
    byte: usize,
    close: usize,
}

pub(super) fn resolve(context: &ComparisonContext<'_>, state: &mut ComparisonState) -> Result<(), ComparisonError> {
    let Some([before, after]) = context.roots() else { return Ok(()) };
    let timer = context.budget.profile().measure("relationships.blocks");
    let mut headers = HashMap::new();
    for (index, edit) in state.raw.hunks().iter().enumerate() {
        for (side, source, lines, bytes) in [
            (0, before, &edit.old_lines, &edit.old_bytes),
            (1, after, &edit.new_lines, &edit.new_bytes),
        ] {
            let mut byte = bytes.start;
            for line in lines.clone() {
                context.check()?;
                let Some(text) = source.source_row(line) else { break };
                let start = byte;
                byte += text.len() + 1;
                if source.source().bytes().get(byte - 1) == Some(&b'\r') { byte += 1; }
                let header = text.trim();
                if !header.ends_with('{') || !header.contains('(') || header.starts_with("if ") { continue; }
                let Some((close, _)) = source.delimiter_partner(line, text.rfind('{').unwrap()) else { continue };
                if close <= line || !lines.contains(&close) { continue; }
                let conversion = callback::identity(source, line, close, side == 0)
                    .filter(|_| if side == 0 { line > lines.start } else { close + 1 < lines.end });
                for key in std::iter::once((header, "")).chain(conversion) {
                    let entry = headers.entry(key).or_insert([None, None]);
                    entry[side] = Some(if entry[side].is_some() { None }
                        else { Some(Endpoint { hunk: index, line, close, byte: start }) });
                }
            }
        }
    }
    let mut pairs: Vec<_> = headers.into_values().filter_map(|[a, b]| Some((a??, b??))).collect();
    pairs.sort_by_key(|(a, b)| (a.line, b.line));
    let mut count = 0;
    let mut end = 0;
    for (a, b) in pairs {
        context.check()?;
        if a.line < end || a.hunk == b.hunk
            || state.decisions.extractions.iter().any(|link| link.original.contains(&a.line)
                || link.destination.contains(&b.line)) { continue; }
        let left = &state.raw.hunks()[a.hunk];
        let right = &state.raw.hunks()[b.hunk];
        let old: Vec<_> = (a.line..=a.close).map(|i| before.source_row(i).unwrap().trim()).collect();
        let new: Vec<_> = (b.line..=b.close).map(|i| after.source_row(i).unwrap().trim()).collect();
        let mut matches = align(&old, &new, a, b);
        let converted = callback::converted(before, after, a, b);
        if converted {
            matches.retain(|&(i, j)| i != a.line && i != a.close && j != b.line && j != b.close);
            matches.extend([(a.line, b.line), (a.close, b.close), (a.line - 1, b.close + 1)]);
        }
        let guards = guards::match_expanded(&old, &new, a.line, b.line);
        if !guards.is_empty() {
            let original: std::collections::HashSet<_> = guards.iter().map(|guard| guard.original).collect();
            let expanded: std::collections::HashSet<_> = guards.iter().flat_map(|guard| guard.lines.clone()).collect();
            matches.retain(|(i, j)| !original.contains(i) && !expanded.contains(j));
        }
        if !matches.iter().any(|&(i, j)| i > a.line && i < a.close && before.source_row(i).map(str::trim) == after.source_row(j).map(str::trim)
            && before.source_row(i).is_some_and(|s| s.chars().any(char::is_alphanumeric))) { continue; }
        let mut first = (a.line, b.line);
        while !converted && first.0 > left.old_lines.start && first.1 > right.new_lines.start {
            let prev = before.source_row(first.0 - 1).map(str::trim);
            if prev != after.source_row(first.1 - 1).map(str::trim) || prev == Some("") { break; }
            first = (first.0 - 1, first.1 - 1);
            matches.push(first);
        }
        if first.0 > left.old_lines.start && b.close + 1 < right.new_lines.end &&
            before.source_row(first.0 - 1) == Some("") && after.source_row(b.close + 1) == Some("") {
            matches.push((first.0 - 1, b.close + 1));
        }
        let mut remaining = IntralinePolicy::default().output_spans;
        for (i, j) in matches {
            context.check()?;
            let original = before.source_row(i).unwrap();
            let current = after.source_row(j).unwrap();
            let Some(mut row) = moved_line(before.source(), original, current, i, j, &mut remaining) else { continue };
            if converted && i != a.close && original.trim() != current.trim() {
                callback::emphasize(&mut row, before.source(), original, current, i, i < a.line);
            }
            let x = i - left.old_lines.start;
            let y = right.old_lines.len() + j - right.new_lines.start;
            if super::displaced::rows(&mut state.decisions.hunks[a.hunk], left)[x].inline.is_some()
                || super::displaced::rows(&mut state.decisions.hunks[b.hunk], right)[y].inline.is_some() { continue; }
            super::displaced::rows(&mut state.decisions.hunks[a.hunk], left)[x] =
                LineComparison { inline: Some(Vec::new()), ..Default::default() };
            super::displaced::rows(&mut state.decisions.hunks[b.hunk], right)[y] = row;
        }
        for guard in guards {
            let x = guard.original - left.old_lines.start;
            let y = right.old_lines.len() + guard.lines.start - right.new_lines.start;
            if super::displaced::rows(&mut state.decisions.hunks[a.hunk], left)[x].inline.is_some()
                || super::displaced::rows(&mut state.decisions.hunks[b.hunk], right)[y..y + 3].iter().any(|r| r.inline.is_some()) { continue; }
            let Some(rows) = guard.compare(before, after, &mut remaining) else { continue };
            super::displaced::rows(&mut state.decisions.hunks[a.hunk], left)[x].inline = Some(Vec::new());
            for (slot, row) in super::displaced::rows(&mut state.decisions.hunks[b.hunk], right)[y..y + 3].iter_mut().zip(rows) {
                *slot = row;
            }
        }
        // Adjacent deletion and creation partitions can share a terminal
        // delimiter. Keep the new boundary neutral without claiming the
        // original again, which now belongs to the displaced block.
        if a.close + 1 == left.old_lines.end && left.new_lines.is_empty()
            && let Some(next) = state.raw.hunks().get(a.hunk + 1)
            && next.old_lines.is_empty() && next.old_lines.start == left.old_lines.end
            && next.new_lines.start == left.new_lines.end
            && let Some(last) = next.new_lines.clone().last()
            && before.source_row(a.close) == after.source_row(last)
            && after.source_row(last).is_some_and(forge_syntax::syntax::delimiters_only)
            && after.delimiter_owner(last).is_some_and(|owner| next.new_lines.contains(&owner.start.0))
        {
            let rows = super::displaced::rows(&mut state.decisions.hunks[a.hunk + 1], next);
            rows[last - next.new_lines.start].structural = Some(crate::StructuralRow {
                old: next.old_lines.clone(), new: last..last + 1, change: crate::StructuralChange::Preserved,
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

fn align(old: &[&str], new: &[&str], a: Endpoint, b: Endpoint) -> Vec<(usize, usize)> {
    let mut input = imara_diff::InternedInput::default();
    input.update_before(old.iter().copied());
    input.update_after(new.iter().copied());
    let diff = imara_diff::Diff::compute(imara_diff::Algorithm::Histogram, &input);
    let mut matches = Vec::new();
    let mut position = (0, 0);
    for edit in diff.hunks() {
        for (i, j) in (position.0..edit.before.start as usize).zip(position.1..edit.after.start as usize) {
            matches.push((a.line + i, b.line + j));
        }
        let left = edit.before.start as usize..edit.before.end as usize;
        let right = edit.after.start as usize..edit.after.end as usize;
        position = (left.end, right.end);
        if left.len() == 1 && !right.is_empty() && !old[left.start].is_empty()
            && new[right.start].starts_with(old[left.start]) {
            matches.push((a.line + left.start, b.line + right.start));
        } else if left.len() == 1 && right.len() == 1 && left.start > 0 && right.start > 0
            && old[left.start - 1] == new[right.start - 1] && old.get(left.end) == new.get(right.end) {
            matches.push((a.line + left.start, b.line + right.start));
        } else if IntralinePolicy::default().validate(&old[left.clone()], &new[right.clone()]).is_ok() {
            for pair in crate::line_matching::align_lines(&old[left.clone()], &new[right.clone()]) {
                matches.push((a.line + left.start + pair.old, b.line + right.start + pair.new));
            }
        }
    }
    matches.extend((a.line + position.0..=a.close).zip(b.line + position.1..=b.close));
    matches
}

fn block_end(source: &forge_syntax::syntax::ParsedSource, endpoint: Endpoint) -> usize {
    let text = &source.source().text()[endpoint.byte..];
    endpoint.byte + text.split_inclusive('\n').take(endpoint.close - endpoint.line + 1)
        .map(str::len).sum::<usize>()
}
