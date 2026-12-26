//! Interpret affected syntax without depending on visibility or a view.
use crate::comparison::{
    ComparisonError,
    state::{ComparisonContext, ComparisonState},
};
use crate::intraline::{InlineRemoval, IntralinePolicy, LineComparison, hunk_lines};
use crate::raw::RawDiff;
use crate::structural::{Change, StructuralRow};
use forge_syntax::syntax::{DiffToken, DiffUnit, ParsedSource};
use imara_diff::{Algorithm, Diff, InternedInput};
use std::ops::Range;

mod collection;
mod embedded;
pub(crate) mod passes;
mod statement;

pub(crate) fn run(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
) -> Result<(), ComparisonError> {
    if let Some(roots) = context.roots() {
        passes::declarations(context, state)?;
        passes::statements(context, state)?;
        passes::expressions(context, state)?;
        embedded::resolve(context, state)?;
        statement::resolve(context, state, roots)?;
    }
    passes::unresolved(context, state)
}

/// Return comparisons in raw removal-then-addition order. An absent result
/// delegates the complete hunk to the ordinary line matcher.
pub(crate) fn compare(
    diff: &RawDiff,
    index: usize,
    before: &ParsedSource,
    after: &ParsedSource,
) -> Option<Vec<LineComparison>> {
    if before.language() != after.language()
        || before.source_identity() != diff.source().old().identity()
        || after.source_identity() != diff.source().new_side().identity()
    {
        return None;
    }
    let policy = IntralinePolicy::default();
    let (old, new) = hunk_lines(diff, index, policy).ok()?;
    policy.validate(&old, &new).ok()?;
    let hunk = &diff.hunks()[index];
    if let [original] = old.as_slice()
        && let Some(rows) = collection::expanded_entries(diff.source().old(), original, &new, hunk)
    {
        return Some(rows);
    }
    if let Some(rows) = reflowed_signatures(diff, index, before, after, &old, &new) {
        return Some(rows);
    }
    if let Some(rows) = reindented_comment(before, after, hunk, &old, &new) {
        return Some(rows);
    }
    let mut remaining = policy.output_spans;
    // An unchanged closing block identifies the condition even if the edit
    // includes a deleted binding and neither condition shares a subject.
    if let (Some(a), Some(b)) = (old.last(), new.last())
        && a.trim_start().starts_with("if (")
        && b.trim_start().starts_with("if (")
        && a.trim_end().ends_with('{')
        && b.trim_end().ends_with('{')
        && let Some((left, _)) = before.delimiter_partner(hunk.old_lines.end - 1, a.rfind('{')?)
        && let Some((right, _)) = after.delimiter_partner(hunk.new_lines.end - 1, b.rfind('{')?)
        && left >= hunk.old_lines.end
        && right >= hunk.new_lines.end
        && diff.opposite_line(left, forge_syntax::source::SourceSide::Old) == right
        && before.source_row(left) == after.source_row(right)
    {
        let mut rows = vec![LineComparison::default(); old.len() + new.len()];
        rows[old.len() - 1].inline = Some(Vec::new());
        let old_line = hunk.old_lines.end - 1;
        let new_line = hunk.new_lines.end - 1;
        let row = rows.last_mut()?;
        // Keep the first predicate's comparison operator and operand when a
        // second predicate happens to end in the same expression.
        let condition = |text: &str| text.find('(').map(|index| index + 1);
        let first = condition(a)?;
        let second = condition(b)?;
        let name_len = |text: &str| {
            text.find(|c: char| !c.is_alphanumeric() && c != '_')
                .unwrap_or(text.len())
        };
        let old_end = first + name_len(&a[first..]);
        let new_end = second + name_len(&b[second..]);
        if old_end > first
            && new_end > second
            && let Some(cut) = b.find(" || ").or_else(|| b.find(" && "))
            && let (Some(left), Some(right)) = (a.rfind(')'), b.rfind(')'))
            && a.get(old_end..left)
                .is_some_and(|suffix| !suffix.is_empty() && Some(suffix) == b.get(new_end..cut))
            && right > cut
            && a[left..] == b[right..]
        {
            *row = moved_line(
                diff.source().old(),
                &a[..left],
                &b[..cut],
                old_line,
                new_line,
                &mut remaining,
            )?;
            row.spans.push(cut..right);
            if let Some(unit) = &mut row.structural {
                unit.change = if row.inline.as_ref().is_some_and(|parts| !parts.is_empty()) {
                    Change::Substitution
                } else {
                    Change::Insertion
                };
            }
        } else {
            *row = moved_line(
                diff.source().old(),
                a,
                b,
                old_line,
                new_line,
                &mut remaining,
            )?;
        }
        return Some(rows);
    }
    if old.len() == 1
        && new.len() == 1
        && let Some(comparison) = comment_line(
            before,
            after,
            hunk.old_lines.start,
            hunk.new_lines.start,
            &mut remaining,
        )
    {
        return Some(vec![
            LineComparison {
                inline: Some(Vec::new()),
                ..Default::default()
            },
            comparison,
        ]);
    }
    let left = before.diff_units(hunk.old_bytes.clone())?;
    let right = after.diff_units(hunk.new_bytes.clone())?;
    // A complete expression can wrap at operators without providing a named
    // subject. Require identical syntax leaves, including literal contents.
    if let ([a], [b]) = (left.as_slice(), right.as_slice())
        && a.kind == b.kind
        && a.subject.is_empty()
        && b.subject.is_empty()
        && a.lines == hunk.old_lines
        && b.lines == hunk.new_lines
        && old.len() == 1
        && new.len() > 1
        && !a.tokens.is_empty()
        && a.tokens
            .iter()
            .map(|t| (t.kind, t.text))
            .eq(b.tokens.iter().map(|t| (t.kind, t.text)))
    {
        return Some(collection::preserved_reflow(hunk));
    }
    let mut rows = vec![LineComparison::default(); old.len() + new.len()];
    let (removed, added) = rows.split_at_mut(old.len());
    let mut next = 0;
    let mut matched = false;
    for a in &left {
        if a.subject.is_empty() {
            continue;
        }
        let same = |b: &DiffUnit<'_>| a.kind == b.kind && a.subject == b.subject;
        if left.iter().filter(|b| same(b)).count() != 1 {
            continue;
        }
        let renamed = !right.iter().any(same) && a.callback.is_some();
        let same_call = |b: &DiffUnit<'_>| a.kind == b.kind && a.callback == b.callback;
        if renamed && left.iter().filter(|b| same_call(b)).count() != 1 {
            continue;
        }
        let mut candidates = right
            .iter()
            .enumerate()
            .filter(|(_, b)| if renamed { same_call(b) } else { same(b) });
        let Some((position, b)) = candidates.next() else {
            continue;
        };
        if renamed
            && ((a.lines.len() == 1) == (b.lines.len() == 1)
                || left
                    .iter()
                    .any(|other| other.kind == b.kind && other.subject == b.subject))
        {
            continue;
        }
        if candidates.next().is_some() || position < next {
            continue;
        }
        // Flattened leaf alignment can transfer an inner list's closing brace
        // to the end of an outer call. Keep the two owners distinct by using
        // the opener-aware line matcher when the unit's closing row changes.
        let last_old = a.lines.end - 1;
        let last_new = b.lines.end - 1;
        if before.source_row(last_old)?.trim() != after.source_row(last_new)?.trim()
            && before.closing_list_anchor(last_old).is_some()
            && after.closing_list_anchor(last_new).is_some()
        {
            continue;
        }
        let range = b.lines.start - hunk.new_lines.start..b.lines.end - hunk.new_lines.start;
        let output = added.get_mut(range)?;
        let old_rows = removed
            .get_mut(a.lines.start - hunk.old_lines.start..a.lines.end - hunk.old_lines.start)?;
        let mut available = remaining;
        if compare_rows(before, after, a, b, old_rows, output, &mut available) != Some(true) {
            old_rows.fill_with(LineComparison::default);
            output.fill_with(LineComparison::default);
            continue;
        }
        remaining = available;
        next = position + 1;
        for row in old_rows.iter_mut().filter(|row| row.structural.is_none()) {
            row.inline = Some(Vec::new());
        }
        output[0].counterpart = old_rows
            .iter()
            .position(|row| row.inline.is_some())
            .map(|offset| a.lines.start + offset);
        matched = true;
        if !a.leading_comments.is_empty()
            && !b.leading_comments.is_empty()
            && a.leading_comments.start >= hunk.old_lines.start
            && b.leading_comments.start >= hunk.new_lines.start
        {
            for (left, right) in a.leading_comments.clone().zip(b.leading_comments.clone()) {
                let comparison =
                    comment_line(before, after, left, right, &mut remaining).or_else(|| {
                        moved_line(
                            before.source(),
                            before.source_row(left)?,
                            after.source_row(right)?,
                            left,
                            right,
                            &mut remaining,
                        )
                    })?;
                removed[left - hunk.old_lines.start].inline = Some(Vec::new());
                added[right - hunk.new_lines.start] = comparison;
            }
        }
    }
    if !matched {
        // An expression can survive a changed first operand. Require a
        // unique syntax match against the entire opposite gap. This creates
        // a line correspondence only, never a declaration rename.
        let (a, b) = match (left.as_slice(), right.as_slice()) {
            ([a], candidates) => (a, expression_partner(a, candidates)?),
            (candidates, [b]) => (expression_partner(b, candidates)?, b),
            _ => return None,
        };
        let (i, j) = (a.lines.start, b.lines.start);
        removed[i - hunk.old_lines.start].inline = Some(Vec::new());
        added[j - hunk.new_lines.start] = moved_line(
            before.source(),
            before.source_row(i)?,
            after.source_row(j)?,
            i,
            j,
            &mut remaining,
        )?;
    }
    Some(rows)
}

fn expression_partner<'a>(
    unit: &DiffUnit<'_>,
    candidates: &'a [DiffUnit<'a>],
) -> Option<&'a DiffUnit<'a>> {
    use forge_syntax::syntax::normalized::Kind;
    if unit.lines.len() != 1 || !matches!(unit.kind, Kind::Expression | Kind::Call) {
        return None;
    }
    let mut matches = candidates.iter().filter(|other| {
        if other.kind != unit.kind || other.lines.len() != 1 {
            return false;
        }
        let (a, b) = if unit.tokens.len() <= other.tokens.len() {
            (&unit.tokens, &other.tokens)
        } else {
            (&other.tokens, &unit.tokens)
        };
        let same = |(x, y): (&DiffToken<'_>, &DiffToken<'_>)| x.kind == y.kind && x.text == y.text;
        let Some(i) = a.iter().zip(b).position(|pair| !same(pair)) else {
            return false;
        };
        if a[i].kind.is_some() || b[i].kind.is_some() {
            return false;
        }
        if unit.kind == Kind::Expression {
            return a.len() == b.len()
                && a[i + 1..].iter().zip(&b[i + 1..]).all(same)
                && a.iter()
                    .enumerate()
                    .any(|(j, t)| j != i && matches!(t.kind, None | Some(Kind::Literal)));
        }
        // Preserve the receiver, existing arguments and subsequent chain.
        // The additional argument list must end at the same closing token.
        if i == 0
            || a[i - 1].text != "."
            || !a[..i].iter().any(|t| t.kind.is_none())
            || a.get(i + 1).is_none_or(|t| t.text != "(")
        {
            return false;
        }
        let args = i + 2;
        let Some(end) = a[args..]
            .iter()
            .position(|t| t.text == ")")
            .map(|n| n + args)
        else {
            return false;
        };
        let next = end + b.len() - a.len();
        end > args
            && next > end
            && b[end].text == ","
            && a[i + 1..end].iter().zip(&b[i + 1..end]).all(same)
            && a[end..].iter().zip(&b[next..]).all(same)
    });
    let result = matches.next()?;
    matches.next().is_none().then_some(result)
}

fn reindented_comment(
    before: &ParsedSource,
    after: &ParsedSource,
    hunk: &crate::raw::RawHunk,
    old: &[&str],
    new: &[&str],
) -> Option<Vec<LineComparison>> {
    let (left, old_indent) = before.block_comment_layout(hunk.old_lines.start)?;
    let (right, new_indent) = after.block_comment_layout(hunk.new_lines.start)?;
    if old_indent == new_indent
        || left.len() != right.len()
        || old.len() != new.len()
        || hunk.old_lines.end > left.end
        || hunk.new_lines.end > right.end
        || hunk.old_lines.start - left.start != hunk.new_lines.start - right.start
    {
        return None;
    }

    let mut rows = vec![LineComparison::default(); old.len() + new.len()];
    for (offset, (original, current)) in old.iter().zip(new).enumerate() {
        if original.strip_prefix(old_indent)? != current.strip_prefix(new_indent)? {
            return None;
        }
        let old_line = hunk.old_lines.start + offset;
        let new_line = hunk.new_lines.start + offset;
        let comparison = LineComparison {
            inline: Some(Vec::new()),
            structural: Some(StructuralRow {
                old: old_line..old_line + 1,
                new: new_line..new_line + 1,
                change: Change::Preserved,
            }),
            ..Default::default()
        };
        rows[offset] = LineComparison {
            counterpart: Some(new_line),
            ..comparison.clone()
        };
        rows[old.len() + offset] = LineComparison {
            counterpart: Some(old_line),
            ..comparison
        };
    }
    Some(rows)
}

fn reflowed_signatures(
    diff: &RawDiff,
    index: usize,
    before: &ParsedSource,
    after: &ParsedSource,
    old: &[&str],
    new: &[&str],
) -> Option<Vec<LineComparison>> {
    let hunk = &diff.hunks()[index];
    fn signatures(source: &ParsedSource, lines: Range<usize>, end: usize) -> Vec<DiffUnit<'_>> {
        lines
            .filter_map(|row| source.signature_unit(row, end))
            .collect::<Vec<_>>()
    }
    let left = signatures(before, hunk.old_lines.clone(), hunk.old_bytes.end);
    if left.is_empty() {
        return None;
    }
    let right = signatures(after, hunk.new_lines.clone(), hunk.new_bytes.end);
    let mut matched = Vec::new();
    for a in &left {
        let same = |unit: &DiffUnit<'_>| unit.kind == a.kind && unit.subject == a.subject;
        if left.iter().filter(|unit| same(unit)).count() != 1 {
            continue;
        }
        let mut partners = right.iter().filter(|unit| same(unit));
        let Some(b) = partners.next() else { continue };
        if partners.next().is_some() || (a.lines.len() == 1) == (b.lines.len() == 1) {
            continue;
        }
        matched.push((a, b));
    }
    if matched.is_empty() {
        return None;
    }
    let mut output = vec![LineComparison::default(); old.len() + new.len()];
    let (removed, added) = output.split_at_mut(old.len());
    let mut remaining = IntralinePolicy::default().output_spans;
    // Partition both sources before matching. No row in a claimed signature
    // is eligible for a second match in an adjacent gap.
    for pair in matched.into_iter().map(Some).chain([None]) {
        let (end_old, end_new) = pair.map_or((old.len(), new.len()), |(a, b)| {
            (
                a.lines.start - hunk.old_lines.start,
                b.lines.start - hunk.new_lines.start,
            )
        });
        let Some((a, b)) = pair else { break };
        let consumed = (end_old + a.lines.len(), end_new + b.lines.len());
        let left = &mut removed[end_old..consumed.0];
        let right = &mut added[end_new..consumed.1];
        compare_rows(before, after, a, b, left, right, &mut remaining)?;
        for row in left.iter_mut().filter(|row| row.structural.is_none()) {
            row.inline = Some(Vec::new());
        }
        right[0].counterpart = Some(a.lines.start);
    }
    Some(output)
}

/// Compare comments at a moved owner's destination. Both original edits remain
/// independently addressable while the owner itself is visible at both sites.
pub(crate) fn moved_comments(
    diff: &RawDiff,
    before: &ParsedSource,
    after: &ParsedSource,
) -> std::collections::BTreeMap<usize, LineComparison> {
    let mut output = std::collections::BTreeMap::new();
    if before.language() != after.language()
        || before.source_identity() != diff.source().old().identity()
        || after.source_identity() != diff.source().new_side().identity()
        || diff.hunks().len() < 2
    {
        return output;
    }
    let Ok(pairs) = before.comment_pairs(after) else {
        return output;
    };
    for pair in pairs {
        let old = diff
            .hunks()
            .partition_point(|h| h.old_lines.end <= pair.old.start);
        let new = diff
            .hunks()
            .partition_point(|h| h.new_lines.end <= pair.new.start);
        if old != new
            && diff.hunks().get(old).is_some_and(|h| {
                h.old_lines.contains(&pair.old.start) && h.old_lines.contains(&pair.old.end)
            })
            && diff.hunks().get(new).is_some_and(|h| {
                h.new_lines.contains(&pair.new.start) && h.new_lines.contains(&pair.new.end)
            })
        {
            let mut remaining = IntralinePolicy::default().output_spans;
            compare_comments(
                before,
                after,
                pair.old,
                pair.new,
                &mut remaining,
                &mut output,
            );
        }
    }
    output
}

/// Compare corresponding comment lines independently of the owning code.
pub(crate) fn compare_comments(
    before: &ParsedSource,
    after: &ParsedSource,
    old: Range<usize>,
    new: Range<usize>,
    remaining: &mut usize,
    output: &mut std::collections::BTreeMap<usize, LineComparison>,
) {
    for (left, right) in old.zip(new) {
        let Some(original) = before.source_row(left) else {
            continue;
        };
        let Some(current) = after.source_row(right) else {
            continue;
        };
        let Some(mut comparison) = comment_line(before, after, left, right, remaining)
            .or_else(|| moved_line(before.source(), original, current, left, right, remaining))
        else {
            continue;
        };
        group_comment_phrases(before.source(), original, current, &mut comparison);
        output.insert(right, comparison);
    }
}

/// Whitespace between substitutions belongs to the edited phrase. A word
/// shifted to the other end of that phrase is not an independent anchor.
fn group_comment_phrases(
    source: &forge_syntax::source::SourceVersion,
    old: &str,
    new: &str,
    comparison: &mut LineComparison,
) {
    let Some(parts) = &mut comparison.inline else {
        return;
    };
    let spans = &mut comparison.spans;
    if parts.len() < 2
        || spans.is_empty()
        || parts.len() < spans.len()
        || !parts
            .iter()
            .zip(&*spans)
            .all(|(part, span)| part.column == span.start)
    {
        return;
    }
    for i in (1..parts.len()).rev() {
        if i > spans.len() {
            return;
        }
        let left_end = parts[i - 1].old_column + parts[i - 1].text.len();
        let right_end = spans[i - 1].end;
        let Some(a) = old.get(left_end..parts[i].old_column) else {
            continue;
        };
        let Some(b) = new.get(right_end..parts[i].column) else {
            continue;
        };
        if a != b {
            continue;
        }
        let shifted = i == spans.len()
            && b.split_whitespace().count() == 1
            && parts[i].text.starts_with(char::is_whitespace)
            && new[spans[i - 1].clone()].contains(char::is_whitespace);
        if !shifted && !a.trim().is_empty() {
            continue;
        }
        let last = parts.remove(i);
        let phrase = &old[parts[i - 1].old_column..last.old_column + last.text.len()];
        parts[i - 1].text = source
            .view(phrase)
            .expect("comment belongs to the original snapshot");
        let end = if shifted {
            last.column
        } else {
            spans.remove(i).end
        };
        spans[i - 1].end = end;
    }
}

fn comment_line(
    before: &ParsedSource,
    after: &ParsedSource,
    left: usize,
    right: usize,
    remaining: &mut usize,
) -> Option<LineComparison> {
    let old = before.comment_body(left)?;
    let new = after.comment_body(right)?;
    compare_fragments(
        before.source(),
        (before.source_row(left)?.get(old.clone())?, old.start),
        (after.source_row(right)?.get(new.clone())?, new.start),
        left,
        right,
        remaining,
    )
}

/// Compare moved content in the new line's indentation and byte coordinates.
pub(crate) fn moved_line(
    source: &forge_syntax::source::SourceVersion,
    original: &str,
    current: &str,
    old: usize,
    line: usize,
    remaining: &mut usize,
) -> Option<LineComparison> {
    let trimmed = current.trim_start();
    let old_indent = original.len() - original.trim_start().len();
    let original = original.trim_start();
    let indent = current.len() - trimmed.len();
    compare_fragments(
        source,
        (original, old_indent),
        (trimmed, indent),
        old,
        line,
        remaining,
    )
}

fn compare_fragments(
    source: &forge_syntax::source::SourceVersion,
    (original, old_indent): (&str, usize),
    (trimmed, indent): (&str, usize),
    old: usize,
    line: usize,
    remaining: &mut usize,
) -> Option<LineComparison> {
    IntralinePolicy::default()
        .validate(&[original], &[trimmed])
        .ok()?;
    let mut spans = Vec::new();
    let mut removed = Vec::new();
    crate::intraline::compare_tokens(
        original,
        trimmed,
        remaining,
        &mut Vec::new(),
        &mut spans,
        Some(source),
        Some(&mut removed),
    )
    .ok()?;
    super::token::quoted_phrase(source, original, trimmed, &mut removed, &mut spans);
    for part in &mut removed {
        part.column += indent;
        part.old_line = Some(old);
        part.old_column += old_indent;
    }
    for range in &mut spans {
        range.start += indent;
        range.end += indent;
    }
    let change = match (removed.is_empty(), spans.is_empty()) {
        (true, true) => Change::Preserved,
        (true, false) => Change::Insertion,
        (false, true) => Change::Deletion,
        (false, false) => Change::Substitution,
    };
    Some(LineComparison {
        counterpart: Some(old),
        spans,
        inline: Some(removed),
        structural: Some(StructuralRow {
            old: old..old + 1,
            new: line..line + 1,
            change,
        }),
        ..Default::default()
    })
}

fn mark_delimiters(
    source: &ParsedSource,
    unit: &DiffUnit<'_>,
    rows: &mut [LineComparison],
    changed: impl Fn(u32) -> bool,
) {
    for (line, row) in unit.lines.clone().zip(rows) {
        let Some(owner) = source.delimiter_owner(line) else {
            continue;
        };
        if !unit.lines.contains(&owner.start.0) || !unit.lines.contains(&owner.end.0) {
            continue;
        }
        let mut changed_content = false;
        let mut retained_content = false;
        let mut opener_changed = false;
        let mut delimiter_changed = false;
        for (index, token) in unit.tokens.iter().enumerate() {
            if token.row > owner.end.0 {
                break;
            }
            if !owner.contains(&(token.row, token.columns.start)) {
                continue;
            }
            if forge_syntax::syntax::delimiters_only(token.text) {
                opener_changed |=
                    (token.row, token.columns.start) == owner.start && changed(index as u32);
                delimiter_changed |= token.row == line && changed(index as u32);
            } else if changed(index as u32) {
                changed_content = true;
            } else {
                retained_content = true;
            }
        }
        // A shared identifier inside a replacement does not preserve the old
        // block when its boundaries and body changed.
        row.whole_line_change =
            changed_content && delimiter_changed && (!retained_content || opener_changed);
    }
}

/// Keep a field's value and separator together when an object expands across lines.
/// In particular, changing a named field to shorthand removes its whole initializer,
/// even if a neighboring field starts with the same expression.
fn field_owners<'a>(tokens: &[DiffToken<'a>]) -> Vec<Option<&'a str>> {
    let mut owners = Vec::with_capacity(tokens.len());
    let mut stack = Vec::new();
    let mut field = None;
    for (index, token) in tokens.iter().enumerate() {
        if token.kind.is_none()
            && stack.last().is_some_and(|&(opener, _)| opener == "{")
            && index > 0
            && matches!(tokens[index - 1].text, "{" | ",")
            && tokens
                .get(index + 1)
                .is_some_and(|next| matches!(next.text, ":" | "," | "}"))
        {
            field = Some(token.text);
        }
        match token.text {
            "(" | "{" | "[" => {
                stack.push((token.text, field));
                owners.push(field);
                field = None;
            }
            "}" | ")" | "]" => {
                field = stack.pop().and_then(|(_, parent)| parent);
                owners.push(field);
            }
            "," => {
                owners.push(field);
                field = None;
            }
            _ => owners.push(field),
        }
    }
    owners
}

fn compare_rows<'source>(
    before: &ParsedSource,
    after: &ParsedSource,
    a: &DiffUnit<'source>,
    b: &DiffUnit<'source>,
    old_rows: &mut [LineComparison],
    rows: &mut [LineComparison],
    remaining: &mut usize,
) -> Option<bool> {
    let reflow = (a.lines.len() == 1) != (b.lines.len() == 1);
    let mut input = InternedInput::default();
    // Distinct calls normally isolate their operands. When a simple target
    // alone changes, the complete argument list can remain neutral.
    let same_call = a.initializer_call.is_none()
        || b.initializer_call.is_none()
        || a.initializer_call == b.initializer_call
        || statement::unchanged_arguments(a, b);
    let key = |token: &DiffToken<'source>, different_call: bool| {
        (
            token.kind,
            token.text,
            !same_call && token.in_initializer_call && different_call,
            if reflow {
                token.punctuation_owner
            } else {
                None
            },
        )
    };
    // A newly added wrapper may name formerly positional arguments. Preserve
    // those operands by restricting owner keys to existing object reflows.
    let fields = reflow
        && a.tokens.iter().any(|token| token.text == "{")
        && b.tokens.iter().any(|token| token.text == "{")
        && a.tokens
            .iter()
            .chain(&b.tokens)
            .any(|token| token.text == ":");
    let old_fields = fields.then(|| field_owners(&a.tokens));
    let new_fields = fields.then(|| field_owners(&b.tokens));
    input.update_before(a.tokens.iter().enumerate().map(|(index, token)| {
        (
            key(token, false),
            old_fields.as_ref().and_then(|keys| keys[index]),
        )
    }));
    input.update_after(b.tokens.iter().enumerate().map(|(index, token)| {
        (
            key(token, !same_call),
            new_fields.as_ref().and_then(|keys| keys[index]),
        )
    }));
    let diff = Diff::compute(Algorithm::Histogram, &input);
    mark_delimiters(before, a, old_rows, |index| diff.is_removed(index));
    mark_delimiters(after, b, rows, |index| diff.is_added(index));
    // A single source line can distribute its edits across the opposite
    // statement. Keep distinct initializer calls and two multiline bodies split.
    if (a.lines.len() > 1 || b.lines.len() > 1)
        && (!reflow || !same_call)
        && diff.hunks().any(|edit| {
            !edit.before.is_empty()
                && !edit.after.is_empty()
                && a.tokens[edit.before.start as usize..edit.before.end as usize]
                    .iter()
                    .chain(&b.tokens[edit.after.start as usize..edit.after.end as usize])
                    .any(|token| !forge_syntax::syntax::delimiters_only(token.text))
        })
    {
        for (side, change) in [(old_rows, Change::Removed), (rows, Change::Added)] {
            for row in side {
                row.structural = Some(StructuralRow {
                    old: a.lines.clone(),
                    new: b.lines.clone(),
                    change,
                });
            }
        }
        return Some(true);
    }
    let mut old_counts = vec![0; old_rows.len()];
    for token in &a.tokens {
        old_counts[token.row - a.lines.start] += 1;
    }
    let mut changed = false;
    let mut preserved = vec![false; rows.len()];
    let mut previous = 0;
    let mut mark = |tokens: &[DiffToken<'_>]| {
        for token in tokens {
            preserved[token.row - b.lines.start] = true;
        }
    };
    for edit in diff.hunks() {
        changed = true;
        let start = edit.after.start as usize;
        let end = edit.after.end as usize;
        mark(&b.tokens[previous..start]);
        previous = end;
        let deleted = &a.tokens[edit.before.start as usize..edit.before.end as usize];
        // A trailing separator introduced solely by multiline formatting does
        // not change the retained field's value.
        if fields
            && deleted.is_empty()
            && end == start + 1
            && b.tokens[start].text == ","
            && b.tokens.get(end).is_some_and(|next| next.text == "}")
            && new_fields
                .as_ref()
                .is_some_and(|keys| keys[start].is_some())
        {
            continue;
        }
        if fields
            && start == end
            && deleted.len() == 1
            && deleted[0].text == ","
            && a.tokens
                .get(edit.before.end as usize)
                .is_some_and(|next| next.text == "}")
            && old_fields
                .as_ref()
                .is_some_and(|keys| keys[edit.before.start as usize].is_some())
        {
            continue;
        }
        let inserted = &b.tokens[start..end];
        fn extent<'a>(source: &'a ParsedSource, tokens: &[DiffToken<'_>]) -> Option<&'a str> {
            let first = tokens.first()?;
            let last = tokens.last()?;
            if first.row != last.row {
                return None;
            }
            source
                .source_row(first.row)?
                .get(first.columns.start..last.columns.end)
        }
        if let (Some(old), Some(new)) = (deleted.first(), inserted.first())
            && let (Some(original), Some(revised)) =
                (extent(before, deleted), extent(after, inserted))
            && let Some(parts) = super::token::literal::quotation(original, revised)
        {
            let row = &mut rows[new.row - b.lines.start];
            *remaining = remaining.checked_sub(parts.len())?;
            for (left, right) in parts {
                let column = new.columns.start + right.start;
                if !left.is_empty() {
                    row.inline.get_or_insert_default().push(InlineRemoval {
                        column,
                        old_line: Some(old.row),
                        old_column: old.columns.start + left.start,
                        text: before.source().view(original.get(left)?)?,
                    });
                } else {
                    row.spans.push(column..new.columns.start + right.end);
                }
            }
            continue;
        }
        if let ([old], [new]) = (deleted, inserted)
            && let Some((left, right)) = super::token::literal::single_edit(old.text, new.text)
        {
            *remaining = remaining
                .checked_sub(usize::from(!left.is_empty()) + usize::from(!right.is_empty()))?;
            let row = &mut rows[new.row - b.lines.start];
            let column = new.columns.start + right.start;
            if !left.is_empty() {
                row.inline.get_or_insert_default().push(InlineRemoval {
                    column,
                    old_line: Some(old.row),
                    old_column: old.columns.start + left.start,
                    text: before.source().view(&old.text[left])?,
                });
            }
            if !right.is_empty() {
                row.spans.push(column..new.columns.start + right.end);
            }
            continue;
        }
        if let ([old], [new]) = (deleted, &b.tokens[start..end])
            && a.subject != b.subject
            && a.kind != forge_syntax::syntax::normalized::Kind::Field
            && old.text == a.subject
            && new.text == b.subject
            && old.kind.is_none()
            && new.kind.is_none()
            && let Some((removed, added)) =
                crate::matching::token::rules::identifier_prefix(old.text, new.text)
        {
            *remaining = remaining.checked_sub(2)?;
            let row = &mut rows[new.row - b.lines.start];
            row.inline.get_or_insert_default().push(InlineRemoval {
                column: new.columns.start,
                old_line: Some(old.row),
                old_column: old.columns.start,
                text: before.source().view(removed)?,
            });
            row.spans
                .push(new.columns.start..new.columns.start + added.len());
            continue;
        }
        for group in deleted.chunk_by(|left, right| left.row == right.row) {
            let first = group.first()?;
            let last = group.last()?;
            let offset = first.row - a.lines.start;
            if old_rows[offset].whole_line_change
                || old_counts[offset] == group.len()
                    && (start == end || first.row != deleted[0].row)
            {
                old_rows[offset].structural = Some(StructuralRow {
                    old: a.lines.clone(),
                    new: b.lines.clone(),
                    change: Change::Removed,
                });
                continue;
            }
            // A removed prefix belongs after the separator's whitespace.
            let prefix = a
                .tokens
                .get(edit.before.end as usize)
                .is_some_and(|next| next.row == last.row && next.columns.start == last.columns.end);
            let (row, column) = if start == end
                && !prefix
                && start > 0
                && edit.before.start > 0
                && a.tokens[edit.before.start as usize - 1].row == first.row
            {
                let token = &b.tokens[start - 1];
                (token.row, token.columns.end)
            } else if let Some(token) = b.tokens.get(start) {
                (token.row, token.columns.start)
            } else {
                let token = b.tokens.last()?;
                (token.row, token.columns.end)
            };
            let text = before.source().view(
                before
                    .source_row(first.row)?
                    .get(first.columns.start..last.columns.end)?,
            )?;
            *remaining = remaining.checked_sub(1)?;
            rows[row - b.lines.start]
                .inline
                .get_or_insert_default()
                .push(InlineRemoval {
                    column,
                    text,
                    old_line: Some(first.row),
                    old_column: first.columns.start,
                });
        }
        for group in b.tokens[start..end].chunk_by(|l, r| l.row == r.row) {
            *remaining = remaining.checked_sub(1)?;
            let first = group.first()?;
            rows[first.row - b.lines.start]
                .spans
                .push(first.columns.start..group.last()?.columns.end);
        }
    }
    mark(&b.tokens[previous..]);
    for (row, kept) in rows.iter_mut().zip(preserved) {
        let removed = row.inline.get_or_insert_default();
        let change = match (
            removed.is_empty(),
            row.spans.is_empty(),
            kept && !row.whole_line_change,
        ) {
            (true, true, _) => Change::Preserved,
            (true, false, false) => {
                row.spans.clear();
                Change::Added
            }
            (true, false, true) => Change::Insertion,
            (false, true, _) => Change::Deletion,
            (false, false, _) => Change::Substitution,
        };
        row.structural = Some(StructuralRow {
            old: a.lines.clone(),
            new: b.lines.clone(),
            change,
        });
    }
    Some(changed)
}
