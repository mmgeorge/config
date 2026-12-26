//! Presentation links between exact source edits. Never synthesize replacement bytes.
use crate::intraline::{InlineRemoval, IntralinePolicy, LineComparison};
use crate::raw::{RawDiff, RawHunkId};
use crate::structural::{Change, StructuralRow};
use forge_syntax::source::{SourceCoordinate, SourceSide};
use forge_syntax::syntax::{
    DiffToken, DiffUnit, ExtractionCandidate, ParsedSource, normalized::Kind,
};
use imara_diff::{Algorithm, Diff, InternedInput};
use std::collections::{BTreeMap, HashMap, HashSet};
use std::ops::Range;

#[derive(Clone)]
pub struct Extraction {
    /// First deleted comment line, or the original statement if no comment moved.
    pub source_start: usize,
    pub original: Range<usize>,
    pub call: usize,
    /// First documentation line, or the signature when there is no comment.
    pub heading: usize,
    pub destination: Range<usize>,
    /// Start of the extracted function's identifier.
    pub destination_name: SourceCoordinate,
    pub edits: Vec<RawHunkId>,
    pub replacement: LineComparison,
    pub moved: BTreeMap<usize, LineComparison>,
}

pub(crate) fn detect(
    diff: &RawDiff,
    before: &ParsedSource,
    after: &ParsedSource,
) -> Vec<Extraction> {
    if before.source_identity() != diff.source().old().identity()
        || after.source_identity() != diff.source().new_side().identity()
        || diff.source().display_only()
        || before.language() != after.language()
    {
        return Vec::new();
    }
    let mut links = exact_transfers(diff, before, after);
    if !diff
        .hunks()
        .iter()
        .any(|h| h.old_lines.len() > 1 && h.new_lines.len() <= 1)
    {
        return links;
    }
    let candidates = before.extraction_candidates(after);
    let mut counts = HashMap::new();
    for candidate in &candidates {
        *counts.entry(candidate.destination.lines.start).or_insert(0) += 1;
    }
    links.extend(
        candidates
            .into_iter()
            .filter(|c| counts[&c.destination.lines.start] == 1)
            .filter_map(|c| align(diff, before, after, c)),
    );
    links
}

/// Link a fresh helper whose complete computation survives substitution. Validate
/// all helpers sharing an insertion before collapsing any of their calls.
fn exact_transfers(diff: &RawDiff, before: &ParsedSource, after: &ParsedSource) -> Vec<Extraction> {
    let hunks = diff.hunks();
    if !hunks
        .iter()
        .any(|h| h.old_lines.len() == 1 && h.new_lines.len() == 1)
    {
        return Vec::new();
    }
    let mut helpers = Vec::new();
    let mut names = HashMap::new();
    for hunk in hunks {
        if !hunk.old_lines.is_empty() || hunk.new_lines.len() < 3 {
            continue;
        }
        let Some(mut units) = after.diff_units(hunk.new_bytes.clone()) else {
            continue;
        };
        // Only allow comments attached to the newly declared helper.
        let comments = units
            .iter()
            .take_while(|unit| unit.kind == Kind::Comment)
            .count();
        if comments > 0 {
            let Some(helper) = units.get(comments) else {
                continue;
            };
            if !helper.leading_comments.contains(&units[0].lines.start) {
                continue;
            }
            units.drain(..comments);
        }
        if units.is_empty()
            || units.iter().any(|unit| {
                unit.kind != Kind::Function || unit.subject.is_empty() || unit.lines.len() < 3
            })
        {
            continue;
        }
        for unit in &units {
            names.insert(unit.subject, (0usize, None));
        }
        helpers.push((hunk, units));
    }
    if helpers.is_empty() {
        return Vec::new();
    }

    let separator = |c: char| c != '_' && c != '$' && !c.is_alphanumeric();
    for (index, hunk) in hunks.iter().enumerate() {
        if hunk.old_lines.len() != 1 || hunk.new_lines.len() != 1 {
            continue;
        }
        for word in after.source().text()[hunk.new_bytes.clone()].split(separator) {
            if let Some((_, site)) = names.get_mut(word) {
                *site = Some(index);
            }
        }
    }
    names.retain(|_, (_, site)| site.is_some());
    if names.is_empty() {
        return Vec::new();
    }

    // A pre-existing spelling, another use or a shadowing declaration makes
    // this exact transfer ambiguous. Count once across all candidate names.
    for word in before.source().text().split(separator) {
        names.remove(word);
    }
    if names.is_empty() {
        return Vec::new();
    }
    for word in after.source().text().split(separator) {
        if let Some((count, _)) = names.get_mut(word) {
            *count += 1;
        }
    }

    let mut links = Vec::new();
    for (insertion, units) in helpers {
        let mut offsets = vec![insertion.new_bytes.start];
        offsets.extend(
            after.source().text()[insertion.new_bytes.clone()]
                .match_indices('\n')
                .map(|(i, _)| insertion.new_bytes.start + i + 1),
        );
        let mut group = Vec::new();
        for helper in &units {
            let Some(&(2, Some(index))) = names.get(helper.subject) else {
                break;
            };
            let Some(start) = offsets.get(helper.lines.start + 1 - insertion.new_lines.start)
            else {
                break;
            };
            let Some(end) = offsets.get(helper.lines.end - 1 - insertion.new_lines.start) else {
                break;
            };
            let body = *start..*end;
            let Some(mut link) = exact_transfer(diff, before, after, index, helper, body) else {
                break;
            };
            link.heading = helper.leading_comments.start.max(insertion.new_lines.start);
            group.push(link);
        }
        if group.len() != units.len() {
            continue;
        }
        group.sort_by_key(|link| link.original.start);
        if group
            .windows(2)
            .any(|pair| pair[0].original.end > pair[1].original.start)
        {
            continue;
        }
        // Only exclusive raw edits can follow a collapsed call into staging.
        // A shared insertion remains independently selectable.
        if let [link] = group.as_mut_slice() {
            link.edits.push(insertion.id);
        }
        links.extend(group);
    }
    links
}

fn exact_transfer(
    diff: &RawDiff,
    before: &ParsedSource,
    after: &ParsedSource,
    index: usize,
    helper: &DiffUnit<'_>,
    body: Range<usize>,
) -> Option<Extraction> {
    let hunks = diff.hunks();
    let site = &hunks[index];
    let statements = after.diff_units(body)?;
    let (result, bindings) = statements.split_last()?;
    if result.lines.len() != 1 {
        return None;
    }
    let old = before.source_row(site.old_lines.start)?;
    let call = site.new_lines.start;
    let new = after.source_row(call)?;
    let previous = before.diff_units(site.old_bytes.clone())?;
    let [prior] = previous.as_slice() else {
        return None;
    };
    let units = after.diff_units(site.new_bytes.clone())?;
    let [invocation] = units.as_slice() else {
        return None;
    };
    let name = helper.tokens.iter().find(|t| t.text == helper.subject)?;
    let mut edits = vec![site.id];
    let mut moved = BTreeMap::new();
    let mut original = site.old_lines.clone();
    let mut replacement = LineComparison {
        counterpart: Some(site.old_lines.start),
        inline: Some(Vec::new()),
        ..Default::default()
    };
    let mut remaining = IntralinePolicy::default().output_spans;
    if bindings.is_empty()
        && result.kind == Kind::Return
        && invocation.initializer_call.is_none()
        && let Some(inputs) = after.extraction_inputs(helper, invocation)
    {
        let [open, expression @ .., close] = prior.tokens.as_slice() else {
            return None;
        };
        if open.text != "{"
            || close.text != "}"
            || expression.len() < 2
            || !same_computation(expression, result.tokens.get(1..)?, &inputs)
        {
            return None;
        }
        replacement
            .spans
            .push(invocation.tokens.first()?.columns.start..new.trim_end().len());
        moved.insert(
            result.lines.start,
            crate::matching::structural::moved_line(
                before.source(),
                old,
                after.source_row(result.lines.start)?,
                original.start,
                result.lines.start,
                &mut remaining,
            )?,
        );
    } else if bindings.is_empty() {
        if result.kind != Kind::Return
            || prior.kind != invocation.kind
            || prior.subject != invocation.subject
        {
            return None;
        }
        // A returned subexpression may be enclosed in a delimiter pair at
        // its old site. Keep the surrounding expression and its siblings.
        let line = result.lines.start;
        let returned = after.source_row(line)?;
        if result.tokens.len() <= 2 {
            return None;
        }
        let start = result.tokens.get(1)?.columns.start;
        let expression = returned.get(start..)?.trim_end();
        let position = old.find(expression)?;
        let range = position..position + expression.len();
        let (kind, extent) = before.enclosing_expression(original.start, range.clone())?;
        if extent != range
            || after
                .enclosing_expression(line, start..start + expression.len())?
                .0
                != kind
        {
            return None;
        }
        let mut replaced = range;
        if let Some(left) = position.checked_sub(1)
            && before.delimiter_partner(original.start, left)
                == Some((original.start, replaced.end))
        {
            replaced = left..replaced.end + 1;
        }
        let (prefix, suffix) = (&old[..replaced.start], &old[replaced.end..]);
        let target = new.strip_prefix(prefix)?.strip_suffix(suffix)?;
        let span = prefix.len()..prefix.len() + target.len();
        let mut operands = invocation
            .tokens
            .iter()
            .filter(|t| span.contains(&t.columns.start));
        if after.enclosing_expression(call, span.clone())?.1 != span
            || operands.find(|t| t.kind.is_none())?.text != helper.subject
            || operands.next().is_none()
        {
            return None;
        }
        replacement.spans.push(span);
        moved.insert(
            line,
            LineComparison {
                counterpart: Some(original.start),
                spans: vec![result.tokens.first()?.columns.clone()],
                inline: Some(Vec::new()),
                ..Default::default()
            },
        );
    } else {
        // An extracted chain ends at the surviving binding. Every preceding
        // binding must be a contiguous, exclusively deleted source statement.
        if prior.kind != Kind::Binding
            || invocation.kind != Kind::Binding
            || prior.subject != invocation.subject
            || invocation.initializer_call.as_deref()? != [helper.subject]
            || bindings
                .iter()
                .any(|unit| unit.kind != Kind::Binding || unit.lines.len() != 1)
        {
            return None;
        }
        let tail = result.kind != Kind::Return && after.is_tail_expression(result);
        if !tail
            && (result.kind != Kind::Return
                || bindings.last()?.subject != invocation.subject
                || result.tokens.get(1)?.text != invocation.subject
                || result.tokens.len() != 2)
        {
            return None;
        }
        original.start = original
            .end
            .checked_sub(bindings.len() + usize::from(tail))?;
        let mut cursor = index;
        let mut boundary = site.old_lines.start;
        while boundary > original.start {
            cursor = cursor.checked_sub(1)?;
            let deletion = &hunks[cursor];
            if !deletion.new_lines.is_empty()
                || deletion.new_lines.start != call
                || deletion.old_lines.end != boundary
                || deletion.old_lines.start < original.start
            {
                return None;
            }
            edits.push(deletion.id);
            boundary = deletion.old_lines.start;
        }
        let first = hunks.get(cursor)?.old_bytes.start;
        let sources = before.diff_units(first..site.old_bytes.end)?;
        if sources.len() != original.len() {
            return None;
        }
        let mut inputs = after.extraction_inputs(helper, invocation)?;
        for ((source, prior), binding) in original.clone().zip(&sources).zip(bindings) {
            let line = binding.lines.start;
            if prior.kind != Kind::Binding
                || prior.subject.is_empty()
                || binding.subject.is_empty()
                || inputs.insert(binding.subject, prior.subject).is_some()
                || !same_computation(&prior.tokens, &binding.tokens, &inputs)
            {
                return None;
            }
            moved.insert(
                line,
                crate::matching::structural::moved_line(
                    before.source(),
                    before.source_row(source)?,
                    after.source_row(line)?,
                    source,
                    line,
                    &mut remaining,
                )?,
            );
        }
        let column = invocation
            .tokens
            .iter()
            .find(|t| t.in_initializer_call)?
            .columns
            .start;
        if old.get(..column)? != new.get(..column)? {
            return None;
        }
        if tail {
            let start = prior
                .tokens
                .partition_point(|token| token.columns.start < column);
            let value = prior.tokens.get(start..)?;
            let value = if value.last()?.text == ";" {
                &value[..value.len() - 1]
            } else {
                value
            };
            if !same_computation(value, &result.tokens, &inputs) {
                return None;
            }
            let line = result.lines.start;
            let mut row = crate::matching::structural::moved_line(
                before.source(),
                old.get(column..)?,
                after.source_row(line)?,
                site.old_lines.start,
                line,
                &mut remaining,
            )?;
            for removal in row.inline.iter_mut().flatten() {
                removal.old_column += column;
            }
            moved.insert(line, row);
        }
        replacement.spans.push(column..new.trim_end().len());
        replacement.inline = Some(vec![InlineRemoval {
            column,
            old_line: Some(site.old_lines.start),
            old_column: column,
            text: "<inline>".into(),
        }]);
    }
    Some(Extraction {
        source_start: original.start,
        original,
        call,
        heading: helper.lines.start,
        destination: helper.lines.clone(),
        destination_name: SourceCoordinate {
            side: SourceSide::New,
            line: name.row,
            byte_column: name.columns.start,
        },
        edits,
        replacement,
        moved,
    })
}

fn same_computation(
    old: &[DiffToken<'_>],
    new: &[DiffToken<'_>],
    inputs: &HashMap<&str, &str>,
) -> bool {
    old.len() == new.len()
        && old.iter().zip(new).enumerate().all(|(index, (a, b))| {
            let member = index != 0 && matches!(new[index - 1].text, "." | "?." | "::");
            let name = if !member && b.kind.is_none() {
                inputs.get(b.text).copied().unwrap_or(b.text)
            } else {
                b.text
            };
            a.kind == b.kind && a.text == name
        })
}

fn align(
    diff: &RawDiff,
    before: &ParsedSource,
    after: &ParsedSource,
    candidate: ExtractionCandidate<'_>,
) -> Option<Extraction> {
    let ExtractionCandidate {
        original,
        call,
        expression,
        original_column,
        destination,
        destination_name,
        arguments,
    } = candidate;
    let find = |line| {
        diff.hunks()
            .get(diff.hunks().partition_point(|h| h.new_lines.end <= line))
    };
    let invocation = find(call)?;
    let site = if invocation.old_lines.is_empty() {
        let index = diff
            .hunks()
            .partition_point(|h| h.old_lines.end <= original.lines.start);
        let deletion = diff.hunks().get(index)?;
        if !deletion.new_lines.is_empty()
            || deletion.new_lines.start != call + 2
            || invocation.old_lines.start + 1 != deletion.old_lines.start
            || after.source_row(call + 1) != Some("")
        {
            return None;
        }
        deletion
    } else {
        invocation
    };
    let helper = find(destination.lines.start)?;
    // The link must never pull another declaration into a write. Allow only
    // whitespace or documentation preceding the helper in its insertion.
    let mut edits = vec![site.id, helper.id];
    if invocation.id != site.id {
        edits.push(invocation.id);
    }
    let mut source_start = original.lines.start;
    let comments = &original.leading_comments;
    if !comments.is_empty() {
        if site.old_lines.start == comments.start {
            source_start = comments.start;
        } else if let Some(deletion) = diff.hunks().get(
            diff.hunks()
                .partition_point(|h| h.old_lines.end <= comments.start),
        ) && deletion.old_lines == *comments
            && deletion.new_lines.is_empty()
            && deletion.new_lines.start == call
        {
            // Statement anchors can put a deleted comment in a separate raw edit.
            // Only link it when staging the whole edit cannot include unrelated work.
            source_start = comments.start;
            edits.push(deletion.id);
        }
    }
    if site.old_lines != original.lines && site.old_lines != (source_start..original.lines.end)
        || invocation.new_lines != (call..call + 1)
        || !helper.old_lines.is_empty()
        || helper.new_lines.start > destination.lines.start
        || helper.new_lines.end < destination.lines.end
        || !after.only_comments(helper.new_lines.start..destination.lines.start)
        || !(destination.lines.end..helper.new_lines.end)
            .all(|i| after.source_row(i).is_some_and(|s| s.trim().is_empty()))
    {
        return None;
    }

    // Compare the removed interior against the new body. Ignore punctuation
    // and control keywords as evidence. Normalize only argument identifiers.
    let meaningful = |t: &DiffToken<'_>| {
        t.text.chars().any(char::is_alphanumeric)
            && !matches!(
                t.text,
                "if" | "else"
                    | "return"
                    | "const"
                    | "let"
                    | "var"
                    | "for"
                    | "throw"
                    | "new"
                    | "this"
                    | "true"
                    | "false"
                    | "of"
                    | "in"
            )
    };
    let interior = |lines: &Range<usize>| lines.start + 1..lines.end.saturating_sub(1);
    let left = original
        .tokens
        .iter()
        .filter(|t| interior(&original.lines).contains(&t.row))
        .collect::<Vec<_>>();
    let right = destination
        .tokens
        .iter()
        .filter(|t| interior(&destination.lines).contains(&t.row))
        .collect::<Vec<_>>();
    let mut input = InternedInput::default();
    input.update_before(left.iter().map(|t| (t.kind, t.text)));
    input.update_after(right.iter().map(|t| {
        let name = if t.kind.is_none() {
            arguments.get(t.text).copied().unwrap_or(t.text)
        } else {
            t.text
        };
        (t.kind, name)
    }));
    let alignment = Diff::compute(Algorithm::Histogram, &input);
    let mut votes = BTreeMap::<usize, BTreeMap<usize, Vec<Range<usize>>>>::new();
    let mut evidence = HashSet::new();
    let mut pairs = Vec::new();
    let mut matched = 0;
    let retained = left
        .iter()
        .enumerate()
        .filter(|(i, _)| !alignment.is_removed(*i as u32));
    let proposed = right
        .iter()
        .enumerate()
        .filter(|(i, _)| !alignment.is_added(*i as u32));
    for ((i, a), (j, b)) in retained.zip(proposed) {
        pairs.push((i, j));
        if !meaningful(a) {
            continue;
        }
        matched += 1;
        votes
            .entry(b.row)
            .or_default()
            .entry(a.row)
            .or_default()
            .push(a.columns.clone());
    }
    // Two consecutive content leaves can witness a move only when the
    // entire enclosing node matched, including its operators and delimiters.
    for run in pairs.chunk_by(|&(i, j), &(x, y)| {
        x == i + 1 && y == j + 1 && left[i].row == left[x].row && right[j].row == right[y].row
    }) {
        let &(first, start) = run.first()?;
        let &(last, end) = run.last()?;
        let old = left[first].row;
        let new = right[start].row;
        let mut previous = None;
        for &(i, j) in run {
            if !meaningful(left[i]) {
                continue;
            }
            let Some((a, b)) = previous.replace((i, j)) else {
                continue;
            };
            if left[a].text == left[i].text {
                continue;
            }
            if let Some((kind, source)) =
                before.enclosing_expression(old, left[a].columns.start..left[i].columns.end)
                && let Some((other, target)) =
                    after.enclosing_expression(new, right[b].columns.start..right[j].columns.end)
                && kind == other
                && left[first].columns.start <= source.start
                && left[last].columns.end >= source.end
                && right[start].columns.start <= target.start
                && right[end].columns.end >= target.end
            {
                evidence.insert((old, new));
                break;
            }
        }
    }
    // Require a majority of the removed content and independent anchors
    // on two original lines. Shared names alone do not prove extraction.
    if matched * 2 <= left.iter().filter(|t| meaningful(t)).count()
        || !evidence
            .iter()
            .any(|(i, j)| evidence.iter().any(|(x, y)| x != i && y != j))
    {
        return None;
    }
    let mut moved = BTreeMap::new();
    let mut used = HashSet::new();
    let mut remaining = IntralinePolicy::default().output_spans;
    let heading = destination
        .leading_comments
        .start
        .max(helper.new_lines.start);
    if source_start < original.lines.start {
        crate::matching::structural::compare_comments(
            before,
            after,
            source_start..original.lines.start,
            heading..destination.lines.start,
            &mut remaining,
            &mut moved,
        );
    }
    let mut fragments = HashMap::<usize, usize>::new();
    for choices in votes.values() {
        for old in choices.keys() {
            *fragments.entry(*old).or_default() += 1;
        }
    }
    for (line, choices) in votes {
        let (old, anchors) = choices
            .into_iter()
            .max_by_key(|(_, anchors)| anchors.len())?;
        let source = before.source_row(old)?;
        let new_text = after.source_row(line)?;
        let trimmed = new_text.trim_start();
        let mut original = source.trim_start();
        let mut old_column = source.len() - original.len();
        let mut target = new_text;
        if fragments[&old] > 1 {
            // A statement may split into a guard and a throw, or an object
            // into many properties. Compare only the matching fragment.
            let prefix = trimmed.trim_end_matches(['{', ',']).trim_end();
            if original.starts_with("return {")
                && trimmed.ends_with(',')
                && let Some(opener) = line.checked_sub(1)
                && let Some(head) = after.source_row(opener)
                && head.trim_end().ends_with("({")
                && let Some((closing, _)) = after.delimiter_partner(opener, head.rfind('{')?)
                && closing > line
                && closing < destination.lines.end
                && !used.contains(&old)
            {
                let opening = crate::matching::structural::moved_line(
                    before.source(),
                    source[..source.find('{')?].trim_end(),
                    &head[..head.rfind('{')?],
                    old,
                    opener,
                    &mut remaining,
                )?;
                moved.insert(opener, opening);
                used.insert(old);
            }
            if !prefix.is_empty() && trimmed != prefix {
                target = new_text.get(..new_text.len() - trimmed.len() + prefix.len())?;
            }
            if let Some(offset) = original.find(prefix)
                && !prefix.is_empty()
            {
                old_column += offset;
                original = prefix;
            } else if anchors.len() >= 2 {
                let start = anchors.first()?.start;
                old_column = start;
                let end = anchors.last()?.end;
                original = &source[start..end];
            } else {
                continue;
            }
        }
        if anchors.len() < 2 && !trimmed.starts_with(original) {
            continue;
        }
        let mut comparison = crate::matching::structural::moved_line(
            before.source(),
            original,
            target,
            old,
            line,
            &mut remaining,
        )?;
        comparison.counterpart = used.insert(old).then_some(old);
        for removal in comparison.inline.iter_mut().flatten() {
            removal.old_column += old_column;
        }
        moved.insert(line, comparison);
    }
    align_closing_delimiters(
        before,
        after,
        original.lines.clone(),
        destination.lines.clone(),
        &mut moved,
    );
    // A callback lowered into a loop keeps its block closer. The old call's
    // extra closing parenthesis belongs at the end of the new loop.
    if let Some(last) = original.lines.end.checked_sub(1)
        && let Some(old_text) = before.source_row(last)
        && old_text.trim_start().starts_with("})")
        && let Some(first) = moved
            .range(destination.lines.clone())
            .next()
            .map(|(&line, _)| line)
        && let Some(opener) = first.checked_sub(1)
        && let Some(head) = after.source_row(opener)
        && head.trim_start().starts_with("for (")
        && let Some((end, _)) = after.delimiter_partner(opener, head.rfind('{')?)
        && end < destination.lines.end
        && let Some(new_text) = after.source_row(end)
    {
        moved.insert(
            end,
            crate::matching::structural::moved_line(
                before.source(),
                old_text,
                new_text,
                last,
                end,
                &mut remaining,
            )?,
        );
    }
    // The raw insertion fills interior blanks. Keep that background only
    // where both neighbors still display as additions after alignment.
    let mut previous = destination.lines.start;
    for line in destination.lines.clone().skip(1) {
        if after.source_row(line)?.trim().is_empty() {
            continue;
        }
        if line > previous + 1 && (moved.contains_key(&previous) || moved.contains_key(&line)) {
            for blank in previous + 1..line {
                moved.entry(blank).or_default();
            }
        }
        previous = line;
    }
    let replacement = LineComparison {
        counterpart: Some(original.lines.start),
        spans: vec![expression.clone()],
        inline: Some(vec![InlineRemoval {
            column: expression.start,
            old_line: Some(original.lines.start),
            old_column: original_column,
            text: "<inline>".into(),
        }]),
        ..Default::default()
    };
    Some(Extraction {
        source_start,
        original: original.lines,
        call,
        heading,
        destination: destination.lines,
        destination_name,
        edits,
        replacement,
        moved,
    })
}

// A newly inserted helper owns its outer braces. Nested blocks instead
// follow their matched opening rows, even when they end on a separate page.
fn align_closing_delimiters(
    before: &ParsedSource,
    after: &ParsedSource,
    original: Range<usize>,
    destination: Range<usize>,
    moved: &mut BTreeMap<usize, LineComparison>,
) {
    let mut closings = HashMap::new();
    for line in original {
        if let Some(owner) = before.delimiter_owner(line)
            && owner.end.0 == line
            && let Some(text) = before.source_row(line)
        {
            closings.insert((owner.start.0, text.trim()), line);
        }
    }
    for line in destination {
        let Some(owner) = after.delimiter_owner(line) else {
            continue;
        };
        if owner.end.0 != line {
            continue;
        }
        let Some(opening) = moved.get(&owner.start.0) else {
            continue;
        };
        // The original return expression supplies the object fields. The
        // enclosing call is new and owns its closing parenthesis.
        if opening
            .counterpart
            .and_then(|row| before.source_row(row))
            .is_some_and(|text| text.trim_start().starts_with("return {"))
            && after
                .source_row(owner.start.0)
                .is_some_and(|text| text.trim_end().ends_with("({"))
        {
            continue;
        }
        let counterpart = opening
            .counterpart
            .and_then(|start| closings.remove(&(start, after.source_row(line)?.trim())));
        let comparison = if let Some(old) = counterpart {
            LineComparison {
                counterpart: Some(old),
                inline: Some(Vec::new()),
                structural: Some(StructuralRow {
                    old: old..old + 1,
                    new: line..line + 1,
                    change: Change::Preserved,
                }),
                ..Default::default()
            }
        } else {
            LineComparison::default()
        };
        moved.insert(line, comparison);
    }
}
