//! Presentation links between exact source edits. Never synthesize replacement bytes.
use crate::intraline::{InlineRemoval, IntralinePolicy, LineComparison};
use crate::raw::{RawDiff, RawHunkId};
use crate::structural::{Change, StructuralRow};
use forge_syntax::source::SourceCoordinate;
use forge_syntax::syntax::{DiffToken, ExtractionCandidate, ParsedSource};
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
        || !diff
            .hunks()
            .iter()
            .any(|h| h.old_lines.len() > 1 && h.new_lines.len() <= 1)
    {
        return Vec::new();
    }
    let candidates = before.extraction_candidates(after);
    let mut counts = HashMap::new();
    for candidate in &candidates {
        *counts.entry(candidate.destination.lines.start).or_insert(0) += 1;
    }
    candidates
        .into_iter()
        .filter(|c| counts[&c.destination.lines.start] == 1)
        .filter_map(|c| align(diff, before, after, c))
        .collect()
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
        let index = diff.hunks().partition_point(|h| h.old_lines.end <= original.lines.start);
        let deletion = diff.hunks().get(index)?;
        if !deletion.new_lines.is_empty() || deletion.new_lines.start != call + 2
            || invocation.old_lines.start + 1 != deletion.old_lines.start
            || after.source_row(call + 1) != Some("") { return None; }
        deletion
    } else { invocation };
    let helper = find(destination.lines.start)?;
    // The link must never pull another declaration into a write. Allow only
    // whitespace or documentation preceding the helper in its insertion.
    let mut edits = vec![site.id, helper.id];
    if invocation.id != site.id { edits.push(invocation.id); }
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
                && closing > line && closing < destination.lines.end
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
        let mut comparison =
            crate::matching::structural::moved_line(before.source(), original, target, old, line, &mut remaining)?;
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
        && let Some(first) = moved.range(destination.lines.clone()).next().map(|(&line, _)| line)
        && let Some(opener) = first.checked_sub(1)
        && let Some(head) = after.source_row(opener)
        && head.trim_start().starts_with("for (")
        && let Some((end, _)) = after.delimiter_partner(opener, head.rfind('{')?)
        && end < destination.lines.end
        && let Some(new_text) = after.source_row(end)
    {
        moved.insert(end, crate::matching::structural::moved_line(before.source(), old_text, new_text, last, end, &mut remaining)?);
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
        if opening.counterpart.and_then(|row| before.source_row(row))
            .is_some_and(|text| text.trim_start().starts_with("return {"))
            && after.source_row(owner.start.0).is_some_and(|text| text.trim_end().ends_with("({"))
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
