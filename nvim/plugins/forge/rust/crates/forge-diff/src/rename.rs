//! Compare uses of paired declarations while retaining original Git coordinates.
use crate::comparison::{ComparisonError, Location, Relationship, state::{ComparisonContext, ComparisonState}};
use crate::intraline::{IntralinePolicy, LineComparison, compare_tokens, hunk_lines};
use crate::line_matching::align_lines;
use crate::raw::RawDiff;
use crate::structural::{Change, StructuralRow};
use forge_syntax::source::SourceSide;
use forge_syntax::syntax::{RenameReference, RenameReferences};
use std::collections::BTreeMap;
use std::fmt::Write;
use std::sync::Arc;

pub(crate) struct Usage {
    pub(crate) location: Location,
    pub(crate) shape: (Arc<str>, usize),
}

/// Reordering calls can preserve the use count. Pair repeated references
/// only within unique corresponding rows of the same binding. A reorder
/// can put those rows in different raw edits.
fn paired_uses([left, right]: [Vec<Usage>; 2]) -> Arc<[(Location, Location)]> {
    if left.len() != right.len() { return Arc::from([]); }
    if left.len() == 1 {
        return left.into_iter().zip(right).map(|(a, b)| (a.location, b.location)).collect();
    }
    let mut targets = BTreeMap::new();
    for usage in right {
        if targets.insert(usage.shape, usage.location).is_some() { return Arc::from([]); }
    }
    let mut links = Vec::new();
    for usage in left {
        let Some(target) = targets.remove(&usage.shape) else { return Arc::from([]) };
        links.push((usage.location, target));
    }
    links.into()
}

/// Publish exact lexical names first, then fall back to unique declaration shapes.
pub(crate) fn publish(
    context: &ComparisonContext<'_>,
    state: &mut ComparisonState,
    references: &RenameReferences,
    mut uses: BTreeMap<usize, [Vec<Usage>; 2]>,
) -> Result<usize, ComparisonError> {
    use SourceSide::{New, Old};
    let old = state.raw.source().old().text();
    let new = state.raw.source().new_side().text();
    let mut pairs = BTreeMap::new();
    for (first, second) in references.declarations() {
        context.check()?;
        if let Some([left, right]) = uses.get(&first.start)
            && !left.is_empty() && left.len() == right.len()
        {
            pairs.insert(first.start, (first, second));
        }
    }

    // Normalized subjects can cover an entire declarator. Never replace a resolved
    // identifier with that wider range or pair it with a different overload.
    let mut declarations = BTreeMap::new();
    let mut names = [std::collections::BTreeSet::new(), std::collections::BTreeSet::new()];
    for (side, body, name) in &state.decisions.declarations {
        context.check()?;
        let source = if *side == Old { old } else { new };
        let key = (source[body.start..name.start].trim(), source[name.end..body.end].trim());
        let entry = declarations.entry(key).or_insert([Vec::new(), Vec::new()]);
        names[usize::from(*side == New)].insert(&source[name.clone()]);
        entry[usize::from(*side == New)].push(name);
    }
    for [a, b] in declarations.into_values() {
        let ([first], [second]) = (&a[..], &b[..]) else { continue };
        let (first, second) = (*first, *second);
        // Exchanging implementations under surviving names is insufficient
        // evidence for two renames. Resolved lexical pairs take precedence.
        if names[1].contains(&old[first.clone()]) || names[0].contains(&new[second.clone()]) {
            continue;
        }
        if pairs.range(first.clone()).next().is_none() {
            pairs.insert(first.start, (first, second));
        }
    }
    let count = pairs.len();
    for (first, second) in pairs.into_values() {
        context.check()?;
        let links = paired_uses(uses.remove(&first.start).unwrap_or_default());
        state.relationships.push(Relationship::Rename(context.location(Old, first.clone()),
            context.location(New, second.clone()), links));
    }
    Ok(count)
}

/// Refine only source rows which contain a proven reference.
pub(crate) fn refine_references(
    diff: &RawDiff,
    index: usize,
    references: &RenameReferences,
    rows: &mut crate::comparison::state::HunkDecision,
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
        &before.iter().map(|line| line.as_ref()).collect::<Vec<_>>(),
        &after.iter().map(|line| line.as_ref()).collect::<Vec<_>>(),
    );
    let structural = rows.structural.is_some();
    let mut output = rows.structural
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
        // Keep the binding edge for navigation, but let the token comparison
        // show the key or the expansion to an explicit value.
        if first.iter().chain(second).any(|usage| usage.shorthand) {
            continue;
        }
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
                    diff.source().old(),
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
            diff.source().old(),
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
            // A resolved rename can be the only shared anchor in a short call.
            // Recover it only when every intervening fragment stayed identical.
            if old.len() == 1 && new.len() == 1
                && comparison.inline.as_ref().is_some_and(Vec::is_empty)
                && comparison.spans.is_empty()
                && rows.structural.as_ref().is_none_or(|existing|
                    existing.iter().all(|row| row.inline.is_none() && row.structural.is_none()))
            {
                let mut visible = LineComparison {
                    counterpart: Some(a),
                    structural: Some(StructuralRow {
                        old: a..a + 1, new: b..b + 1, change: Change::Substitution,
                    }),
                    ..Default::default()
                };
                if emphasize(diff.source().old(), previous, current, 0, 0, &mut visible, &mut remaining) {
                    rows.structural = Some(vec![
                        LineComparison { inline: Some(Vec::new()), ..Default::default() },
                        visible,
                    ]);
                }
            }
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
        rows.renamed = Some(output)
    }
}

// Synthetic names only guide line alignment. Always compare the actual intervening source.
pub(crate) fn key<'a>(text: &'a str, uses: &[RenameReference]) -> std::borrow::Cow<'a, str> {
    if uses.is_empty() { return text.into(); }
    let mut result = String::with_capacity(text.len());
    let mut offset = 0;
    for usage in uses {
        result.push_str(&text[offset..usage.columns.start]);
        write!(result, "_{}", usage.declaration).unwrap();
        offset = usage.columns.end;
    }
    result.push_str(&text[offset..]);
    result.into()
}

fn emphasize(
    source: &forge_syntax::source::SourceVersion,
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
        Some(source),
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
