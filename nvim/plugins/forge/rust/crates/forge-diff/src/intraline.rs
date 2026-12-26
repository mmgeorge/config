//! Bounded replacement emphasis uses UTF-8 byte ranges without changing base diff backgrounds.

use std::ops::Range;

use crate::line_matching::LinePair;
use crate::raw::RawDiff;
use imara_diff::{Algorithm, Diff, InternedInput};

#[derive(Clone, Copy, Debug)]
pub(crate) struct IntralinePolicy {
    pub(crate) line_pairs: usize,
    pub(crate) input_bytes: usize,
    pub(crate) output_spans: usize,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum FallbackReason {
    UnpairedLines,
    PairLimit,
    ByteLimit,
    SpanLimit,
    InvalidLine,
    DecorationLimit,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum IntralineResult {
    /// Byte ranges indexed independently by removed and added row offsets.
    Emphasis {
        old: Vec<Vec<Range<usize>>>,
        new: Vec<Vec<Range<usize>>>,
    },
    /// Retains removed/added line backgrounds without partial or misleading intraline spans.
    LineStyle(FallbackReason),
}

/// Text deleted at a UTF-8 byte boundary in the new source.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct InlineRemoval {
    pub column: usize,
    /// Reflow may put a deletion on a row with no one-to-one counterpart.
    pub old_line: Option<usize>,
    pub old_column: usize,
    pub text: forge_syntax::source::SourceText,
}

/// One source row's partner and character ranges. A partner can exist without spans.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct LineComparison {
    /// Preserve full-row styling for owned delimiters and interior blank lines.
    pub whole_line_change: bool,
    /// Membership in a matched syntax unit, including its raw selection boundaries.
    pub structural: Option<crate::structural::StructuralRow>,
    /// Absolute zero-based line on the opposite side, independent of any action target.
    pub counterpart: Option<usize>,
    /// Half-open byte ranges in the displayed text.
    pub spans: Vec<Range<usize>>,
    /// Present on a combined row, including insertions with no removed tokens.
    pub inline: Option<Vec<InlineRemoval>>,
    /// Reason for omitting emphasis.
    pub fallback: Option<FallbackReason>,
}

/// Pairs and optional emphasis for a replacement, indexed by side-relative offsets.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Replacement {
    /// Accepted pairs survive span overflow.
    pub pairs: Vec<LinePair>,
    /// Character diff for both sides, or the run's fallback reason.
    pub emphasis: IntralineResult,
    pub removal: Vec<Vec<InlineRemoval>>,
}

impl LineComparison {
    pub const SPAN_LIMIT: usize = 256;
}

impl crate::engine::DiffEngine {
    /// A declaration anchor already proves identity. Only the proposed text is visible.
    pub fn paired_emphasis(old: &str, new: &str) -> Result<Vec<Range<usize>>, FallbackReason> {
        proposed_emphasis(Default::default(), old, new)
    }
}

impl Default for IntralinePolicy {
    fn default() -> Self {
        Self {
            line_pairs: 64,
            input_bytes: 16 * 1024,
            output_spans: LineComparison::SPAN_LIMIT,
        }
    }
}

impl IntralinePolicy {
    /// Check run dimensions before collecting either side's text.
    pub(crate) fn validate_counts(self, old: usize, new: usize) -> Result<(), FallbackReason> {
        if old == 0 || new == 0 {
            return Err(FallbackReason::UnpairedLines);
        }
        if old.max(new) > self.line_pairs.min(64) {
            return Err(FallbackReason::PairLimit);
        }
        Ok(())
    }

    /// Admit both sides before allocating matching or character tables.
    pub(crate) fn validate(self, old: &[&str], new: &[&str]) -> Result<(), FallbackReason> {
        self.validate_counts(old.len(), new.len())?;
        let mut remaining = self.input_bytes.min(16 * 1024);
        for line in old.iter().chain(new) {
            remaining = remaining
                .checked_sub(line.len())
                .ok_or(FallbackReason::ByteLimit)?;
            if line.contains(['\n', '\0']) {
                return Err(FallbackReason::InvalidLine);
            }
        }
        Ok(())
    }
}

pub(crate) fn source_pairs(
    policy: IntralinePolicy,
    diff: &RawDiff,
    index: usize,
    old: &[&str],
    new: &[&str],
    syntax: Option<[&forge_syntax::syntax::ParsedSource; 2]>,
    profile: &forge_syntax::profile::Profile,
) -> Result<Vec<LinePair>, FallbackReason> {
    let hunk = &diff.hunks()[index];
    policy.validate(old, new)?;
    // An isolated final terminator edit is an exact line correspondence,
    // even when the last line contains only a closing delimiter.
    let source = diff.source();
    if old.len() == 1
        && old == new
        && hunk.old_bytes.end == source.old().bytes().len()
        && hunk.new_bytes.end == source.new_side().bytes().len()
        && source.old().newline().has_final_newline != source.new_side().newline().has_final_newline
    {
        return Ok(vec![LinePair { old: 0, new: 0 }]);
    }
    let mut pairs = crate::matching::line::passes::resolve(old, new, profile);
    pairs.retain(|pair| old[pair.old] != new[pair.new]);
    if let Some([before, after]) = syntax {
        let mut candidates = Vec::new();
        for (reverse, named, bare, fields, values, names, originals) in [
            (
                false,
                after,
                before,
                &hunk.new_lines,
                &hunk.old_lines,
                new,
                old,
            ),
            (
                true,
                before,
                after,
                &hunk.old_lines,
                &hunk.new_lines,
                old,
                new,
            ),
        ] {
            for (field, row) in fields.clone().enumerate() {
                let Some((column, kind, end)) = named.field_value_start(row) else {
                    continue;
                };
                let Some(suffix) = names.get(field).and_then(|name| name.get(column..)) else {
                    continue;
                };
                for (value, other) in values.clone().enumerate() {
                    if originals[value].trim_start() != suffix {
                        continue;
                    }
                    let Some(other_end) = bare.bare_value_end(other, kind) else {
                        continue;
                    };
                    // A bare opening brace identifies no particular object.
                    // Require its closing row to survive at the corresponding location.
                    if end != row || other_end != other {
                        let (a, b) = if reverse {
                            (end, other_end)
                        } else {
                            (other_end, end)
                        };
                        let next = diff.hunks().partition_point(|h| h.old_lines.end <= a);
                        if diff
                            .hunks()
                            .get(next)
                            .is_some_and(|h| h.old_lines.contains(&a))
                            || diff.opposite_line(a, forge_syntax::source::SourceSide::Old) != b
                        {
                            continue;
                        }
                    }
                    candidates.push(if reverse {
                        LinePair {
                            old: field,
                            new: value,
                        }
                    } else {
                        LinePair {
                            old: value,
                            new: field,
                        }
                    });
                }
            }
        }
        for &candidate in &candidates {
            if candidates
                .iter()
                .filter(|p| p.old == candidate.old || p.new == candidate.new)
                .count()
                == 1
            {
                insert_ordered(&mut pairs, candidate);
            }
        }
        let new_closers: Vec<_> = hunk
            .new_lines
            .clone()
            .enumerate()
            .filter_map(|(offset, row)| Some((offset, after.closing_list_anchor(row)?)))
            .collect();
        let mut opener_pairs = std::collections::HashMap::new();
        for (old_offset, row) in hunk.old_lines.clone().enumerate() {
            if new_closers.is_empty() {
                break;
            }
            let Some((open, kind, prefix)) = before.closing_list_anchor(row) else {
                continue;
            };
            let open_index = diff.hunks().partition_point(|h| h.old_lines.end <= open);
            let partner = if let Some(h) = diff
                .hunks()
                .get(open_index)
                .filter(|h| h.old_lines.contains(&open))
            {
                // Openers can belong to a different raw hunk. Only use its text
                // alignment here, never recursively infer another closer.
                let matched = opener_pairs.entry(open_index).or_insert_with(|| {
                    hunk_lines(diff, open_index, policy)
                        .and_then(|(a, b)| crate::matching::line::align(&a, &b, policy))
                        .unwrap_or_default()
                });
                matched
                    .iter()
                    .find(|p| p.old == open - h.old_lines.start)
                    .map(|p| h.new_lines.start + p.new)
            } else {
                Some(diff.opposite_line(open, forge_syntax::source::SourceSide::Old))
            };
            let Some(&(new_offset, _)) = new_closers.iter().find(|(_, (line, k, text))| {
                Some(*line) == partner && *k == kind && *text == prefix
            }) else {
                continue;
            };
            if old[old_offset] != new[new_offset] {
                insert_ordered(
                    &mut pairs,
                    LinePair {
                        old: old_offset,
                        new: new_offset,
                    },
                );
            }
        }
        for head in pairs.clone() {
            let Some((old_name, a)) =
                before.callable_signature_tail(hunk.old_lines.start + head.old)
            else {
                continue;
            };
            let Some((new_name, b)) =
                after.callable_signature_tail(hunk.new_lines.start + head.new)
            else {
                continue;
            };
            if old_name != new_name || !hunk.old_lines.contains(&a) || !hunk.new_lines.contains(&b)
            {
                continue;
            }
            let tail = LinePair {
                old: a - hunk.old_lines.start,
                new: b - hunk.new_lines.start,
            };
            if old[tail.old] != new[tail.new] {
                insert_ordered(&mut pairs, tail);
            }
        }
    }
    Ok(pairs)
}

fn insert_ordered(pairs: &mut Vec<LinePair>, candidate: LinePair) {
    let at = pairs.partition_point(|p| p.old < candidate.old);
    if pairs
        .get(at)
        .is_none_or(|p| p.old > candidate.old && p.new > candidate.new)
        && at
            .checked_sub(1)
            .is_none_or(|i| pairs[i].new < candidate.new)
    {
        pairs.insert(at, candidate);
    }
}

/// Compare adjacent removed/added runs in a saved hunk without pairing across context rows.
///
/// Each replacement uses the same admission limits as raw diffs. Unpaired or over-budget runs
/// retain line backgrounds with empty emphasis ranges. Returned indices match the source rows.
pub(crate) fn patch_emphasis(
    policy: IntralinePolicy,
    rows: &[crate::patch::PatchRow<'_>],
) -> Vec<LineComparison> {
    use crate::display::RowKind;
    let mut result = vec![LineComparison::default(); rows.len()];
    let mut position = 0;
    while position < rows.len() {
        if rows[position].kind() != RowKind::Removed {
            position += 1;
            continue;
        }
        let removed_start = position;
        while position < rows.len() && rows[position].kind() == RowKind::Removed {
            position += 1;
        }
        let added_start = position;
        while position < rows.len() && rows[position].kind() == RowKind::Added {
            position += 1;
        }
        let removed_count = added_start - removed_start;
        if policy
            .validate_counts(removed_count, position - added_start)
            .is_err()
        {
            continue;
        }
        let old = rows[removed_start..added_start]
            .iter()
            .map(|row| row.text.trim_end_matches('\r'))
            .collect::<Vec<_>>();
        let new = rows[added_start..position]
            .iter()
            .map(|row| row.text.trim_end_matches('\r'))
            .collect::<Vec<_>>();
        let Replacement {
            pairs,
            emphasis,
            mut removal,
        } = compare_replacement(policy, &old, &new);
        let run = &mut result[removed_start..position];
        for pair in pairs {
            let added = removed_count + pair.new;
            let old_line = rows[removed_start + pair.old].old_line();
            run[pair.old].counterpart = rows[removed_start + added].new_line();
            run[added].counterpart = old_line;
            if matches!(&emphasis, IntralineResult::Emphasis { .. }) {
                run[pair.old].inline = Some(Vec::new());
                let mut removed = std::mem::take(&mut removal[pair.new]);
                for fragment in &mut removed {
                    fragment.old_line = old_line;
                }
                run[added].inline = Some(removed);
            }
        }
        match emphasis {
            IntralineResult::Emphasis { old, new } => {
                for (target, spans) in run.iter_mut().zip(old.into_iter().chain(new)) {
                    target.spans = spans;
                }
            }
            IntralineResult::LineStyle(reason) => {
                for target in run {
                    target.fallback = Some(reason);
                }
            }
        }
    }
    result
}

/// Match both sides and discard only the spans if the character diff exceeds its budget.
fn compare_replacement(policy: IntralinePolicy, old: &[&str], new: &[&str]) -> Replacement {
    crate::comparison::pipeline::fragments(old, new, policy)
}

pub(crate) fn emphasized_pairs(
    policy: IntralinePolicy,
    source: Option<&forge_syntax::source::SourceVersion>,
    old: &[&str],
    new: &[&str],
    pairs: Vec<LinePair>,
) -> Replacement {
    let mut removal = vec![Vec::new(); new.len()];
    let emphasis = emphasize(policy, source, old, new, &pairs, &mut removal);
    Replacement {
        emphasis,
        pairs,
        removal,
    }
}

fn emphasize(
    policy: IntralinePolicy,
    source: Option<&forge_syntax::source::SourceVersion>,
    old: &[&str],
    new: &[&str],
    pairs: &[LinePair],
    removal: &mut [Vec<InlineRemoval>],
) -> IntralineResult {
    let mut remaining = policy.output_spans.min(256);
    let mut removed = vec![Vec::new(); old.len()];
    let mut added = vec![Vec::new(); new.len()];
    for pair in pairs {
        if let Err(reason) = compare_tokens(
            old[pair.old],
            new[pair.new],
            &mut remaining,
            &mut removed[pair.old],
            &mut added[pair.new],
            source,
            Some(&mut removal[pair.new]),
        ) {
            return IntralineResult::LineStyle(reason);
        }
    }
    IntralineResult::Emphasis {
        old: removed,
        new: added,
    }
}

/// Get new-side ranges for a pair already established by declaration identity.
/// Apply the same input and two-sided output budgets as for inferred pairs.
fn proposed_emphasis(
    policy: IntralinePolicy,
    old: &str,
    new: &str,
) -> Result<Vec<Range<usize>>, FallbackReason> {
    policy.validate(&[old], &[new])?;
    let mut proposed = Vec::new();
    let mut remaining = policy.output_spans.min(256);
    compare_tokens(
        old,
        new,
        &mut remaining,
        &mut Vec::new(),
        &mut proposed,
        None,
        None,
    )?;
    Ok(proposed)
}

pub(crate) fn hunk_lines(
    diff: &RawDiff,
    index: usize,
    policy: IntralinePolicy,
) -> Result<(Vec<&str>, Vec<&str>), FallbackReason> {
    let hunk = diff.hunks().get(index).ok_or(FallbackReason::InvalidLine)?;
    policy.validate_counts(hunk.old_lines.len(), hunk.new_lines.len())?;
    if hunk.old_bytes.len() + hunk.new_bytes.len() > policy.input_bytes {
        return Err(FallbackReason::ByteLimit);
    }
    Ok((
        diff.source().old().text()[hunk.old_bytes.clone()]
            .lines()
            .collect(),
        diff.source().new_side().text()[hunk.new_bytes.clone()]
            .lines()
            .collect(),
    ))
}

pub(crate) fn compare_tokens(
    old: &str,
    new: &str,
    remaining_spans: &mut usize,
    removed: &mut Vec<Range<usize>>,
    added: &mut Vec<Range<usize>>,
    source: Option<&forge_syntax::source::SourceVersion>,
    mut removal: Option<&mut Vec<InlineRemoval>>,
) -> Result<(), FallbackReason> {
    token_edits(old, new, |mut range, mut revised| {
        if let Some((a, b)) = crate::matching::token::literal::grapheme_edit(
            &old[range.clone()],
            &new[revised.clone()],
        ) {
            range = range.start + a.start..range.start + a.end;
            revised = revised.start + b.start..revised.start + b.end;
        }
        use crate::matching::token::rules;
        // A replacement can also introduce a distinct field or operand.
        // Preserve exact edit coordinates in token_edits and partition only
        // the displayed emphasis, charging each resulting fragment.
        let split = rules::property_insert(new, &revised).or_else(|| {
            let (literal, operator) =
                rules::extended_literal(&old[range.clone()], &new[revised.clone()])?;
            Some((
                revised.start..revised.start + literal,
                revised.start + operator..revised.end,
            ))
        });
        let count = usize::from(!range.is_empty())
            + usize::from(!revised.is_empty())
            + usize::from(split.as_ref().is_some_and(|(a, _)| !a.is_empty()));
        *remaining_spans = remaining_spans
            .checked_sub(count)
            .ok_or(FallbackReason::SpanLimit)?;
        if !range.is_empty() {
            if let Some(removal) = &mut removal {
                let text = &old[range.clone()];
                removal.push(InlineRemoval {
                    column: revised.start,
                    old_line: None,
                    old_column: range.start,
                    text: match source {
                        Some(source) => source.view(text).ok_or(FallbackReason::InvalidLine)?,
                        None => text.into(),
                    },
                });
            }
            removed.push(range);
        }
        if let Some((first, second)) = split {
            if !first.is_empty() {
                added.push(first);
            }
            added.push(second);
        } else if !revised.is_empty() {
            added.push(revised);
        }
        Ok(())
    })
}

/// Visit edits in order without copying source text for comparison-only callers.
pub(crate) fn token_edits<E>(
    old: &str,
    new: &str,
    mut visit: impl FnMut(Range<usize>, Range<usize>) -> Result<(), E>,
) -> Result<(), E> {
    let old_offset = token_offsets(old);
    let new_offset = token_offsets(new);
    let mut input = InternedInput::<&str>::default();
    input.update_before(
        old_offset
            .windows(2)
            .map(|bounds| &old[bounds[0]..bounds[1]]),
    );
    input.update_after(
        new_offset
            .windows(2)
            .map(|bounds| &new[bounds[0]..bounds[1]]),
    );
    let comparison = Diff::compute(Algorithm::Histogram, &input);
    for hunk in comparison.hunks() {
        let mut range =
            old_offset[hunk.before.start as usize]..old_offset[hunk.before.end as usize];
        let mut revised =
            new_offset[hunk.after.start as usize]..new_offset[hunk.after.end as usize];
        // A field key identifies the complete entry, even when its spelling shares a suffix.
        let field = old[range.end..].trim_start().starts_with(':')
            || new[revised.end..].trim_start().starts_with(':');
        if let Some((left, right)) = crate::matching::token::literal::spacing_edit(
            &old[range.clone()],
            &new[revised.clone()],
        ) {
            range = range.start + left.start..range.start + left.end;
            revised = revised.start + right.start..revised.start + right.end;
        } else if !field
            && let Some((left, right)) = crate::matching::token::rules::identifier_prefix(
                &old[range.clone()],
                &new[revised.clone()],
            )
        {
            range.end = range.start + left.len();
            revised.end = revised.start + right.len();
        }
        visit(range, revised)?;
    }
    Ok(())
}

// Keep identifiers and numbers whole. Operators, delimiters and spaces retain
// character precision, including edits between otherwise identical words.
fn token_offsets(text: &str) -> Vec<usize> {
    crate::matching::token::literal::offsets(text)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::line_matching::match_lines;

    #[test]
    fn changed_literal_and_inserted_shorthand_have_separate_spans() {
        let before = "{ quantity: 3, pending: 0 }";
        let after = "{ quantity: 5, réserve, pending: 0 }";
        let spans = proposed_emphasis(Default::default(), before, after).unwrap();
        assert_eq!(
            spans
                .into_iter()
                .map(|range| &after[range])
                .collect::<Vec<_>>(),
            ["5", "réserve,"]
        );
        assert_eq!(
            proposed_emphasis(
                IntralinePolicy {
                    output_spans: 2,
                    ..Default::default()
                },
                before,
                after
            ),
            Err(FallbackReason::SpanLimit)
        );
    }

    #[test]
    fn intraline_retains_pairs_when_span_overflow_discards_the_batch() {
        let policy = IntralinePolicy {
            output_spans: 3,
            ..Default::default()
        };
        let old = ["open(1)", "close(1)"];
        let new = ["open(2)", "close(2)"];
        assert_eq!(match_lines(policy, &old, &new).unwrap().len(), 2);
        assert_eq!(
            compare_replacement(policy, &old, &new).emphasis,
            IntralineResult::LineStyle(FallbackReason::SpanLimit)
        );
    }

    #[test]
    fn intraline_admission_precedes_candidate_selection() {
        let policy = IntralinePolicy {
            line_pairs: 1,
            input_bytes: 6,
            output_spans: 1,
        };
        assert_eq!(
            match_lines(policy, &[], &["x"]),
            Err(FallbackReason::UnpairedLines)
        );
        assert_eq!(
            match_lines(policy, &["x"], &["y", "z"]),
            Err(FallbackReason::PairLimit)
        );
        assert_eq!(
            match_lines(policy, &["a()"], &["ab()"]),
            Err(FallbackReason::ByteLimit)
        );
        assert_eq!(
            match_lines(policy, &["a()"], &["\0"]),
            Err(FallbackReason::InvalidLine)
        );
        assert_eq!(
            proposed_emphasis(policy, "a()", "b()"),
            Err(FallbackReason::SpanLimit)
        );
        let ranges = proposed_emphasis(Default::default(), "a()", "b()").unwrap();
        assert_eq!(ranges.len(), 1);
        assert_eq!(ranges[0], 0..1);
    }

    #[test]
    fn intraline_indexes_the_last_allowed_row_without_truncating_longer_runs() {
        let mut old = ["noise()"; 64];
        old[63] = "quota = 4";
        let new = ["quota = 8"];
        assert_eq!(
            match_lines(Default::default(), &old, &new).unwrap(),
            [LinePair { old: 63, new: 0 }]
        );
        let policy = IntralinePolicy {
            line_pairs: 65,
            ..Default::default()
        };
        assert_eq!(
            match_lines(policy, &old, &["quota = 8"; 65]),
            Err(FallbackReason::PairLimit)
        );
    }
}
