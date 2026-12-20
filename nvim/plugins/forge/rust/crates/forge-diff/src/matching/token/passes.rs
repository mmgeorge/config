use crate::comparison::{ComparisonError, MatchKind, Span, state::{ComparisonContext, ComparisonState}};
use crate::intraline::{IntralinePolicy, IntralineResult, LineComparison, emphasized_pairs, hunk_lines};
use crate::line_matching::LinePair;
use forge_syntax::{profile::Outcome, source::SourceSide::{Old, New}};
use std::ops::Range;
use super::reflow::{refine_row, introduced_receiver, wrapped_assignment, quoted_phrase};
use crate::structural::Change;


pub(crate) fn tokenize(context: &ComparisonContext<'_>, state: &mut ComparisonState) -> Result<(), ComparisonError> {
    let phase = context.budget.profile().measure("token.tokenize");
    let mut items = 0;
    let mut bytes = 0;
    for (index, decision) in state.decisions.hunks.iter_mut().enumerate() {
        context.check()?;
        let policy = IntralinePolicy::default();
        let Some(replacement) = &mut decision.replacement else { continue };
        let Ok((old, new)) = hunk_lines(&state.raw, index, policy) else { continue };
        if policy.validate(&old, &new).is_err() { continue; }
        items += replacement.pairs.len();
        let hunk = &state.raw.hunks()[index];
        bytes += hunk.old_bytes.len() + hunk.new_bytes.len();
        *replacement = emphasized_pairs(policy, Some(state.raw.source().old()), &old, &new, std::mem::take(&mut replacement.pairs));
        if let IntralineResult::Emphasis { old: before, new: after } = &mut replacement.emphasis {
            for pair in &replacement.pairs {
                let parts = &mut replacement.removal[pair.new];
                if let Some(range) = quoted_phrase(state.raw.source().old(), old[pair.old], new[pair.new],
                    parts, &mut after[pair.new])
                {
                    before[pair.old].clear();
                    before[pair.old].push(range);
                } else if parts.len() == 2 && after[pair.new].is_empty()
                    && let Some([source, _]) = context.roots()
                    && super::reflow::boundaries(source, hunk.old_lines.start + pair.old,
                        old[pair.old], new[pair.new], parts, &mut after[pair.new]).is_some()
                {
                    before[pair.old] = parts.iter().map(|part| {
                        part.old_column..part.old_column + part.text.len()
                    }).collect();
                }
            }
        }
    }
    phase.finish(Outcome::Completed, items, bytes);
    Ok(())
}

pub(crate) fn align(context: &ComparisonContext<'_>, state: &mut ComparisonState) -> Result<(), ComparisonError> {
    let phase = context.budget.profile().measure("token.align");
    let mut claims = Vec::new();
    let mut gaps = state.unresolved.drain(..).peekable();
    for (index, decision) in state.decisions.hunks.iter_mut().enumerate() {
        context.check()?;
        let hunk = &state.raw.hunks()[index];
        let Some(replacement) = &decision.replacement else { continue };
        if replacement.pairs.is_empty() && decision.structural.is_none() { continue; }
        let [old, new] = [(state.raw.source().old().text(), &hunk.old_bytes),
            (state.raw.source().new_side().text(), &hunk.new_bytes)].map(|(source, bytes)| {
                let mut start = bytes.start;
                source[bytes.clone()].split_inclusive('\n').map(|line| {
                    let pos = start;
                    start += line.len();
                    pos..pos + line.trim_end_matches(['\r', '\n']).len()
                }).collect::<Vec<_>>()
            });
        if let Some(rows) = &mut decision.structural {
            let (removed, added) = rows.split_at_mut(old.len());
            for row in &*added {
                if let Some(unit) = &row.structural {
                    if !unit.old.is_empty() && !unit.new.is_empty()
                        && let Some(a) = unit.old.start.checked_sub(hunk.old_lines.start)
                        && let Some(b) = unit.new.start.checked_sub(hunk.new_lines.start)
                        && a + unit.old.len() <= old.len() && b + unit.new.len() <= new.len() {
                        claims.push((old[a].start..old[a + unit.old.len() - 1].end,
                            new[b].start..new[b + unit.new.len() - 1].end, MatchKind::Structure));
                    }
                }
            }
            while gaps.peek().is_some_and(|gap| gap.hunk == index) {
                let gap = gaps.next().expect("checked gap index");
                let a: Vec<_> = old[gap.old.clone()].iter().map(|range| &state.raw.source().old().text()[range.clone()]).collect();
                let b: Vec<_> = new[gap.new.clone()].iter().map(|range| &state.raw.source().new_side().text()[range.clone()]).collect();
                let mut result = emphasized_pairs(Default::default(), Some(state.raw.source().old()), &a, &b, gap.pairs);
                if let IntralineResult::Emphasis { new: mut spans, .. } = result.emphasis {
                    for pair in result.pairs {
                        let left = pair.old + gap.old.start;
                        let right = pair.new + gap.new.start;
                        if removed[left].inline.is_some() || removed[left].structural.is_some() { continue; }
                        removed[left].inline = Some(Vec::new());
                        added[right] = LineComparison {
                            counterpart: Some(hunk.old_lines.start + left),
                            inline: Some(std::mem::take(&mut result.removal[pair.new])),
                            spans: std::mem::take(&mut spans[pair.new]), ..Default::default()
                        };
                        claims.push((old[left].clone(), new[right].clone(), MatchKind::Line));
                    }
                }
            }
            let revised = state.raw.source().new_side().text();
            // A declaration boundary may separate a new initializer from
            // the first expression that uses it. Follow contiguous insertions
            // only, stopping at a retained region or a competing replacement.
            let mut start = hunk.new_bytes.start;
            for previous in state.raw.hunks()[..index].iter().rev() {
                if !previous.old_bytes.is_empty() || previous.new_bytes.end != start { break; }
                start = previous.new_bytes.start;
            }
            for (position, row) in added.iter_mut().enumerate() {
                let line = &revised[new[position].clone()];
                if let Some(original) = row.counterpart.and_then(|n| n.checked_sub(hunk.old_lines.start))
                    .and_then(|n| old.get(n))
                    && let Some(removed) = &mut row.inline
                {
                    let source = state.raw.source().old();
                    let previous = &source.text()[original.clone()];
                    quoted_phrase(source, previous, line, removed, &mut row.spans);
                    if let Some([before, _]) = context.roots()
                        && let Some(number) = row.counterpart
                        && row.structural.as_ref().is_some_and(|unit| unit.old.len() == 1 && unit.new.len() == 1)
                    {
                        super::reflow::boundaries(before, number, previous, line, removed, &mut row.spans);
                    }
                }
                refine_row(row, line, |old, new_name| {
                    introduced_receiver(&state.affected.units[1], &state.affected.indexes[1], revised,
                        start..new[position].start, old, new_name)
                });
                if let Some(unit) = &mut row.structural
                    && unit.old.len() == 1 && unit.new.len() == 3
                    && let Some(a) = unit.old.start.checked_sub(hunk.old_lines.start)
                    && let Some(b) = unit.new.start.checked_sub(hunk.new_lines.start)
                    && let Some(original) = old.get(a)
                    && let Some(lines) = new.get(b..b + 3)
                    && wrapped_assignment(&state.raw.source().old().text()[original.clone()], revised, lines)
                {
                    unit.change = Change::Preserved;
                    row.whole_line_change = false;
                    row.spans.clear();
                }
            }
        } else {
            for LinePair { old: a, new: b } in &replacement.pairs {
                claims.push((old[*a].clone(), new[*b].clone(), MatchKind::Line));
            }
        }
    }
    drop(gaps);
    let count = claims.len();
    for (a, b, kind) in claims {
        state.claim(context.location(Old, a), context.location(New, b), kind);
    }
    phase.finish(Outcome::Completed, count, 0);
    Ok(())
}

pub(crate) fn refine(context: &ComparisonContext<'_>, state: &mut ComparisonState) -> Result<(), ComparisonError> {
    let phase = context.budget.profile().measure("token.refine");
    let mut tokens = Vec::new();
    let left = state.raw.source().old().text();
    let right = state.raw.source().new_side().text();
    let mut paired_syntax = vec![false; state.raw.hunks().len()];
    let hunks = state.raw.hunks();
    for item in &state.matches {
        if item.kind != MatchKind::Structure { continue; }
        let a = &state.locations[item.before.start].bytes;
        let b = &state.locations[item.after.start].bytes;
        let first = hunks.partition_point(|h| h.old_bytes.end <= a.start);
        let last = hunks.partition_point(|h| h.old_bytes.start < a.end);
        for index in first..last {
            let new = &hunks[index].new_bytes;
            if b.start < new.end && b.end > new.start { paired_syntax[index] = true; }
        }
    }
    let mut previous = (0, 0);
    for (index, hunk) in state.raw.hunks().iter().enumerate() {
        context.check()?;
        let old = &left[hunk.old_bytes.clone()];
        let new = &right[hunk.new_bytes.clone()];
        let before = hunk.old_bytes.start;
        let after = hunk.new_bytes.start;
        let decision = &state.decisions.hunks[index];
        let paired = paired_syntax[index] || decision.structural.is_some()
            || decision.replacement.as_ref().is_some_and(|r| !r.pairs.is_empty());
        let mut emit = |previous: &mut (usize, usize), a: Range<usize>, b: Range<usize>| -> Result<(), ComparisonError> {
            let first = before + a.start;
            let second = after + b.start;
            if first > previous.0 || second > previous.1 {
                let old_gap = previous.0..first;
                let new_gap = previous.1..second;
                if left[old_gap.clone()] != right[new_gap.clone()] {
                    return Err(ComparisonError::InvalidRange);
                }
                state.spans.push(Span::Retained(context.location(Old, old_gap), context.location(New, new_gap)));
            }
            *previous = (before + a.end, after + b.end);
            if a.is_empty() && b.is_empty() { return Ok(()); }
            let old = context.location(Old, shifted(&a, before));
            let new = context.location(New, shifted(&b, after));
            if paired && !a.is_empty() && !b.is_empty() {
                tokens.push((old.clone(), new.clone()));
            }
            if !a.is_empty() {
                let point = context.pair.side(New).map(|_| context.location(New, second..second));
                state.spans.push(Span::Removed(old, point));
            }
            if !b.is_empty() { state.spans.push(Span::Added(new)); }
            Ok(())
        };
        if !paired || old.is_empty() || new.is_empty() || old.len() + new.len() > IntralinePolicy::default().input_bytes {
            let (a, b) = &state.affected.gaps[index];
            let old_range = a.bytes.start - before..a.bytes.end - before;
            let new_range = b.bytes.start - after..b.bytes.end - after;
            emit(&mut previous, old_range, new_range)?;
        } else if let Some(parts) = state.affected.reordered.get(&index) {
            // Flush context before crossing original positions. Every slice
            // consumes a disjoint part of each input, including separators.
            emit(&mut previous, 0..0, 0..0)?;
            for (a, b) in parts {
                previous = (before + a.start, after + b.start);
                crate::intraline::token_edits(&old[a.clone()], &new[b.clone()], |x, y| {
                    emit(&mut previous, shifted(&x, a.start), shifted(&y, b.start))
                })?;
                emit(&mut previous, a.end..a.end, b.end..b.end)?;
            }
        } else {
            crate::intraline::token_edits(old, new, |a, b| emit(&mut previous, a, b))?;
        }
    }
    if previous.0 < left.len() || previous.1 < right.len() {
        state.spans.push(Span::Retained(context.location(Old, previous.0..left.len()),
            context.location(New, previous.1..right.len())));
    }
    for (a, b) in tokens { state.claim(a, b, MatchKind::Token); }
    phase.finish(Outcome::Completed, state.spans.len(), 0);
    Ok(())
}

fn shifted(range: &Range<usize>, base: usize) -> Range<usize> {
    base + range.start..base + range.end
}
