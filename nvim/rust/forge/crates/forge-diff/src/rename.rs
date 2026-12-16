//! Compare uses of paired declarations while retaining original Git coordinates.
use crate::intraline::{IntralinePolicy, LineComparison, compare_tokens, hunk_lines};
use crate::line_matching::align_lines;
use crate::raw::RawDiff;
use crate::structural::{Change, StructuralRow};
use forge_syntax::source::{SourceIdentity, SourceSide};
use forge_syntax::syntax::{HighlightedSource, RenameReference, RenameReferences, SyntaxLanguage};
use std::fmt::Write;
use std::sync::OnceLock;

/// Share one lazy reference analysis across a file's pages and presentation changes.
#[derive(Default)]
pub struct RenameComparison {
    analysis: OnceLock<Analysis>,
}

struct Analysis {
    sources: [SourceIdentity; 2],
    language: SyntaxLanguage,
    references: RenameReferences,
}

impl RenameComparison {
    /// Refine inline comparisons only for the exact sources that supplied the syntax trees.
    pub fn apply(
        &self,
        diff: &RawDiff,
        index: usize,
        before: &HighlightedSource,
        after: &HighlightedSource,
        rows: &mut Option<Vec<LineComparison>>,
    ) {
        let Some(hunk) = diff.hunks().get(index) else {
            return;
        };
        let sources = [diff.source().old.identity(), diff.source().new.identity()];
        if hunk.old_lines.is_empty()
            || hunk.new_lines.is_empty()
            || sources != [before.source_identity(), after.source_identity()]
            || before.language() != after.language()
        {
            return;
        }
        let analysis = self.analysis.get_or_init(|| Analysis {
            sources,
            language: before.language(),
            references: RenameReferences::between(before, after),
        });
        if analysis.sources == sources
            && analysis.language == before.language()
            && analysis
                .references
                .intersects(hunk.old_lines.clone(), hunk.new_lines.clone())
        {
            project(diff, index, &analysis.references, rows);
        }
    }
}

/// Replace only verified line pairs. Keep a structural unit's selection indivisible.
fn project(
    diff: &RawDiff,
    index: usize,
    references: &RenameReferences,
    rows: &mut Option<Vec<LineComparison>>,
) {
    let policy = IntralinePolicy::default();
    let Ok((old, new)) = hunk_lines(diff, index, policy) else {
        return;
    };
    if policy.validate(&old, &new).is_err() {
        return;
    }
    let hunk = &diff.hunks()[index];
    let before = old
        .iter()
        .zip(hunk.old_lines.clone())
        .map(|(text, line)| key(text, references.line(SourceSide::Old, line)))
        .collect::<Vec<_>>();
    let after = new
        .iter()
        .zip(hunk.new_lines.clone())
        .map(|(text, line)| key(text, references.line(SourceSide::New, line)))
        .collect::<Vec<_>>();
    let pairs = align_lines(
        &before.iter().map(String::as_str).collect::<Vec<_>>(),
        &after.iter().map(String::as_str).collect::<Vec<_>>(),
    );
    let structural = rows.is_some();
    let mut output = rows
        .clone()
        .unwrap_or_else(|| vec![LineComparison::default(); old.len() + new.len()]);
    let (removed, added) = output.split_at_mut(old.len());
    let mut changed = false;
    let mut remaining = policy.output_spans;
    for pair in pairs {
        let a = hunk.old_lines.start + pair.old;
        let b = hunk.new_lines.start + pair.new;
        let left = &mut removed[pair.old];
        let right = &mut added[pair.new];
        let first = references.line(SourceSide::Old, a);
        let second = references.line(SourceSide::New, b);
        let matched = !first.is_empty()
            && first
                .iter()
                .map(|r| r.declaration)
                .eq(second.iter().map(|r| r.declaration));
        if structural {
            if !matched {
                continue;
            }
            if let Some(unit) = &right.structural {
                // Never pair across a statement boundary or hide a reflowed row
                // whose remaining changes belong to a different source line.
                if unit.old.len() != unit.new.len()
                    || !unit.old.contains(&a)
                    || a - unit.old.start != b - unit.new.start
                {
                    continue;
                }
            } else if left.structural.is_some() || left.inline.is_some() {
                continue;
            }
        }
        let previous = old[pair.old];
        let current = new[pair.new];
        if previous == current {
            continue;
        }
        let mut comparison = LineComparison {
            counterpart: Some(a),
            inline: Some(Vec::new()),
            ..Default::default()
        };
        let mut i = 0;
        let mut j = 0;
        if matched {
            for (l, r) in first.iter().zip(second) {
                if !emphasize(
                    &previous[i..l.columns.start],
                    &current[j..r.columns.start],
                    i,
                    j,
                    &mut comparison,
                    &mut remaining,
                ) {
                    return;
                }
                i = l.columns.end;
                j = r.columns.end;
            }
            changed = true;
        }
        if !emphasize(
            &previous[i..],
            &current[j..],
            i,
            j,
            &mut comparison,
            &mut remaining,
        ) {
            return;
        }
        if matched {
            let change = match (
                comparison.inline.as_ref().is_none_or(Vec::is_empty),
                comparison.spans.is_empty(),
            ) {
                (true, true) => Change::Preserved,
                (true, false) => Change::Insertion,
                (false, true) => Change::Deletion,
                (false, false) => Change::Substitution,
            };
            comparison.structural = Some(match right.structural.take() {
                Some(unit) => StructuralRow { change, ..unit },
                None => StructuralRow {
                    old: a..a + 1,
                    new: b..b + 1,
                    change,
                },
            });
        }
        left.inline = Some(Vec::new());
        *right = comparison;
    }
    if changed {
        *rows = Some(output)
    }
}

// Synthetic names only guide line alignment. Always compare the actual intervening source.
fn key(text: &str, uses: &[RenameReference]) -> String {
    let mut result = String::new();
    let mut offset = 0;
    for usage in uses {
        result.push_str(&text[offset..usage.columns.start]);
        write!(result, "_{}", usage.declaration).unwrap();
        offset = usage.columns.end;
    }
    result.push_str(&text[offset..]);
    result
}

fn emphasize(
    old: &str,
    new: &str,
    old_offset: usize,
    offset: usize,
    row: &mut LineComparison,
    remaining: &mut usize,
) -> bool {
    if old == new {
        return true;
    }
    let removals = row.inline.get_or_insert_default();
    let deleted = removals.len();
    let added = row.spans.len();
    if compare_tokens(
        old,
        new,
        remaining,
        &mut Vec::new(),
        &mut row.spans,
        Some(removals),
    )
    .is_err()
    {
        return false;
    }
    for item in &mut removals[deleted..] {
        item.column += offset;
        item.old_column += old_offset;
    }
    for span in &mut row.spans[added..] {
        span.start += offset;
        span.end += offset
    }
    true
}
