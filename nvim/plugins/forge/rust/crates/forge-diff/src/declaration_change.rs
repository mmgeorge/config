//! Declaration identity matching shared by source comparisons and authored details.

use std::collections::HashMap;
use std::ops::Range;

use crate::raw::LineAnchor;
use forge_syntax::source::SourceError;
use forge_syntax::syntax::{
    LanguageCapability, ParsedSource, SourceDeclaration, SourceDeclarationRole, SyntaxError,
};
use forge_syntax::workers::{WorkBudget, WorkStop};

/// Borrowed declaration identity and zero-based, end-exclusive presentation extent.
/// Identities include lexical ownership and exclude occurrence ordinals.
pub struct DeclarationBoundary<'source> {
    pub identity: &'source str,
    pub lines: Range<usize>,
    pub signature: usize,
}

/// Corresponding indices in the old and new declaration inventories.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) struct DeclarationPair {
    pub(crate) old_index: usize,
    pub(crate) new_index: usize,
}

/// Ordered comparison boundaries and semantic revisions in the new presentation.
/// Signature markers indicate a changed declaration, including detail-only edits.
#[derive(Default)]
pub struct DeclarationAlignment {
    pub anchors: Vec<LineAnchor>,
    modified_signature: HashMap<usize, usize>,
}

impl DeclarationAlignment {
    /// Compare complete declaration extents after matching their lexical identities.
    ///
    /// Sources can contain exact implementation text or authored design details.
    /// Invalid line ranges return InconsistentMetadata without publishing partial output.
    /// This operation does not parse syntax or alter the authoritative source diff.
    pub fn compare(
        old_source: &str,
        new_source: &str,
        old: &[DeclarationBoundary<'_>],
        new: &[DeclarationBoundary<'_>],
    ) -> Result<Self, SourceError> {
        let old_lines = old_source.lines().collect::<Vec<_>>();
        let new_lines = new_source.lines().collect::<Vec<_>>();
        for (declaration, count) in [(old, old_lines.len()), (new, new_lines.len())] {
            if declaration.iter().any(|entry| {
                entry.lines.start >= entry.lines.end
                    || entry.lines.end > count
                    || !entry.lines.contains(&entry.signature)
            }) {
                return Err(SourceError::InconsistentMetadata);
            }
        }
        let mut result = Self::default();
        for pair in ordered_declarations(old, new) {
            let before = &old[pair.old_index];
            let after = &new[pair.new_index];
            result.anchors.extend([
                LineAnchor {
                    old: before.lines.start,
                    new: after.lines.start,
                },
                LineAnchor {
                    old: before.lines.end,
                    new: after.lines.end,
                },
            ]);
            if old_lines[before.lines.clone()] != new_lines[after.lines.clone()] {
                result
                    .modified_signature
                    .insert(after.signature, before.signature);
            }
        }
        Ok(result)
    }

    /// Resolve signature and parameter anchors together. Multiple bindings on one
    /// line can agree, but split or merged lines require independent display.
    pub fn unique_rows(
        candidates: impl IntoIterator<Item = (usize, usize)>,
    ) -> impl Iterator<Item = (usize, usize)> {
        let mut old = HashMap::new();
        let mut new = HashMap::new();
        for (a, b) in candidates {
            for (index, key, value) in [(&mut old, a, b), (&mut new, b, a)] {
                index
                    .entry(key)
                    .and_modify(|partner| {
                        if *partner != Some(value) {
                            *partner = None;
                        }
                    })
                    .or_insert(Some(value));
            }
        }
        old.into_iter().filter_map(move |(a, b)| {
            let b = b?;
            (new.get(&b) == Some(&Some(a))).then_some((a, b))
        })
    }

    /// Get the baseline heading paired with a modified proposed declaration.
    pub fn baseline_signature(&self, proposed: usize) -> Option<usize> {
        self.modified_signature.get(&proposed).copied()
    }
}

/// Match identities occurring exactly once on each side, retaining old source order.
/// Ambiguous identities remain unmatched, including overloads and repeated owners.
pub(crate) fn match_declarations(
    old: &[DeclarationBoundary<'_>],
    new: &[DeclarationBoundary<'_>],
) -> Vec<DeclarationPair> {
    let old_index = unique_index(old);
    let new_index = unique_index(new);
    let mut pairs = old
        .iter()
        .enumerate()
        .filter_map(|(index, declaration)| {
            (old_index.get(declaration.identity) == Some(&Some(index)))
                .then(|| new_index.get(declaration.identity).copied().flatten())
                .flatten()
                .map(|new_index| DeclarationPair {
                    old_index: index,
                    new_index,
                })
        })
        .collect::<Vec<_>>();
    pairs.sort_by_key(|pair| old[pair.old_index].lines.start);
    pairs
}

/// Select nonoverlapping ordered pairs for a line comparison's structural anchors.
/// Reordered and nested regions not admitted by the chain retain ordinary comparison.
/// Matching and chain selection use O(n log n) time and O(n) auxiliary storage.
pub(crate) fn ordered_declarations(
    old: &[DeclarationBoundary<'_>],
    new: &[DeclarationBoundary<'_>],
) -> Vec<DeclarationPair> {
    let pairs = match_declarations(old, new);
    let mut tails: Vec<usize> = Vec::new();
    let mut previous = vec![None; pairs.len()];
    for (index, pair) in pairs.iter().enumerate() {
        let start = new[pair.new_index].lines.start;
        let length = tails.partition_point(|&tail| new[pairs[tail].new_index].lines.start < start);
        if length > 0 {
            previous[index] = Some(tails[length - 1]);
        }
        if length == tails.len() {
            tails.push(index);
        } else {
            tails[length] = index;
        }
    }
    let mut selected = Vec::new();
    let mut cursor = tails.last().copied();
    while let Some(index) = cursor {
        selected.push(pairs[index]);
        cursor = previous[index];
    }
    selected.reverse();
    let mut old_end = 0;
    let mut new_end = 0;
    selected.retain(|pair| {
        let before = &old[pair.old_index].lines;
        let after = &new[pair.new_index].lines;
        if before.start < old_end || after.start < new_end {
            return false;
        }
        old_end = before.end;
        new_end = after.end;
        true
    });
    selected
}

fn unique_index<'source>(
    declaration: &[DeclarationBoundary<'source>],
) -> HashMap<&'source str, Option<usize>> {
    let mut index = HashMap::new();
    for (position, entry) in declaration.iter().enumerate() {
        index
            .entry(entry.identity)
            .and_modify(|position| *position = None)
            .or_insert(Some(position));
    }
    index
}

/// Cut source comparisons at paired declarations inside matching owners.
pub struct DeclarationPartition {
    pub(crate) extraction_calls: Vec<usize>,
    /// Ordered zero-based boundaries on both sides of the source pair.
    pub anchors: Vec<LineAnchor>,
}

impl DeclarationPartition {
    /// Keep declaration boundaries authoritative. Refine their gaps with
    /// ordered statement pairs before any line matching or hunk creation.
    pub(crate) fn for_sources(
        old: &ParsedSource,
        new: &ParsedSource,
        budget: &WorkBudget,
    ) -> Result<Option<Self>, SyntaxError> {
        let partition = Self::between(old, new, budget)?;
        let boundaries = partition.map(|part| part.anchors).unwrap_or_default();
        let mut anchors = Vec::new();
        let mut next = boundaries.iter().copied().peekable();
        let mut pairs = old.statement_pairs(new, budget)?;
        // A changed binding may have moved across an intact sequence. Anchoring
        // the binding would turn all the unchanged statements into edits.
        if !pairs.is_empty() {
            fn index(text: &str) -> HashMap<&str, Option<usize>> {
                let mut positions = HashMap::new();
                for (line, value) in text.lines().enumerate() {
                    if value.chars().any(char::is_alphanumeric) {
                        positions
                            .entry(value)
                            .and_modify(|entry| *entry = None)
                            .or_insert(Some(line));
                    }
                }
                positions
            }
            let before = index(old.source().text());
            let after = index(new.source().text());
            pairs.retain(|pair| {
                if pair.old.len() != 1 || pair.new.len() != 1 {
                    return true;
                }
                let a = pair.old.start;
                let b = pair.new.start;
                let crosses =
                    |left: &ParsedSource,
                     right: &ParsedSource,
                     a: usize,
                     b: usize,
                     positions: &HashMap<&str, Option<usize>>| {
                        let Some(first) = left.source_row(a + 1) else {
                            return false;
                        };
                        let Some(&Some(i)) = positions.get(first) else {
                            return false;
                        };
                        i < b
                            && left.source_row(a + (b - i)) == right.source_row(b - 1)
                            && left
                                .source_row(a + (b - i))
                                .is_some_and(|s| s.chars().any(char::is_alphanumeric))
                    };
                !crosses(old, new, a, b, &after) && !crosses(new, old, b, a, &before)
            });
        }
        // Only a helper introduced in this revision can own a displaced
        // operation. Ordinary shortened statements stay a single write unit.
        let mut extraction_calls = Vec::new();
        if pairs.iter().any(|pair| {
            pair.old.len() > 1
                && pair.new.len() == 1
                && pair.new.start > 0
                && new.source_row(pair.new.start - 1) == Some("")
                && new.source_row(pair.new.end) == Some("")
        }) {
            extraction_calls.extend(
                old.extraction_candidates(new)
                    .into_iter()
                    .map(|candidate| candidate.call),
            );
            extraction_calls.sort_unstable();
        }
        pairs.sort_unstable_by_key(|pair| {
            (
                pair.old.start,
                pair.new.start,
                std::cmp::Reverse(pair.old.end),
            )
        });
        let mut ends: Vec<LineAnchor> = Vec::new();
        for pair in pairs {
            budget.check().map_err(syntax_stop)?;
            let start = LineAnchor {
                old: pair.old.start,
                new: pair.new.start,
            };
            let end = LineAnchor {
                old: pair.old.end,
                new: pair.new.end,
            };
            while ends.last().is_some_and(|line| line.old <= start.old) {
                anchors.push(ends.pop().unwrap());
            }
            while next
                .peek()
                .is_some_and(|line| line.old <= start.old && line.new <= start.new)
            {
                anchors.push(next.next().unwrap());
            }
            if anchors
                .last()
                .is_some_and(|line| line.old > start.old || line.new > start.new)
                || ends
                    .last()
                    .is_some_and(|line| line.old < end.old || line.new < end.new)
                || next
                    .peek()
                    .is_some_and(|line| line.old < end.old || line.new < end.new)
            {
                continue;
            }
            anchors.push(start);
            ends.push(end);
        }
        anchors.extend(ends.into_iter().rev());
        anchors.extend(next);
        anchors.dedup();
        Ok((!anchors.is_empty()).then_some(Self {
            anchors,
            extraction_calls,
        }))
    }

    /// Pair only well-formed semantic declarations and their directly paired children.
    pub fn between(
        old: &ParsedSource,
        new: &ParsedSource,
        budget: &WorkBudget,
    ) -> Result<Option<Self>, SyntaxError> {
        budget.check().map_err(syntax_stop)?;
        let language = old.language();
        if language != new.language() || !language.supports(LanguageCapability::Declarations) {
            return Ok(None);
        }
        let sources = [old.source().text(), new.source().text()];
        let (old, new) = (Boundaries::of(old, budget)?, Boundaries::of(new, budget)?);
        let mut anchors = Vec::new();
        enum Pending {
            Siblings(Option<usize>, Option<usize>),
            Boundary(LineAnchor),
        }
        let mut pending = vec![Pending::Siblings(None, None)];
        while let Some(work) = pending.pop() {
            budget.check().map_err(syntax_stop)?;
            match work {
                Pending::Boundary(anchor) => {
                    if anchors.last() != Some(&anchor) {
                        anchors.push(anchor);
                    }
                }
                Pending::Siblings(old_parent, new_parent) => {
                    let (before, old_index) = old.children(old_parent);
                    let (mut after, new_index) = new.children(new_parent);
                    // A name exchange would otherwise anchor the two intact
                    // implementations in reverse order, splitting both bodies.
                    if before.len() == after.len() {
                        let positions = unique_index(&before);
                        let unchanged = |i: usize| {
                            let a = &old.declarations[old_index[i]];
                            let b = &new.declarations[new_index[i]];
                            a.callable
                                && b.callable
                                && a.role == b.role
                                && a.name != b.name
                                && !a.detail_bytes.is_empty()
                                && sources[0][a.source_bytes.clone()].replacen(&a.name, &b.name, 1)
                                    == sources[1][b.source_bytes.clone()]
                        };
                        for i in 0..before.len() {
                            if let Some(&Some(j)) = positions.get(after[i].identity)
                                && i < j
                                && after[j].identity == before[i].identity
                                && positions.get(before[i].identity) == Some(&Some(i))
                                && unchanged(i)
                                && unchanged(j)
                                && sources[0][old.declarations[old_index[i]].detail_bytes.clone()]
                                    != sources[0]
                                        [old.declarations[old_index[j]].detail_bytes.clone()]
                            {
                                after[i].identity = before[i].identity;
                                after[j].identity = before[j].identity;
                            }
                        }
                    }
                    let mut ordered = ordered_declarations(&before, &after);
                    let method = |i: usize| {
                        old.declarations[old_index[i]].role == SourceDeclarationRole::Method
                    };
                    // A method swap can leave two equally long anchor chains. Prefer the
                    // longer original body only when both alternatives own disjoint lines.
                    if before.iter().enumerate().any(|(i, _)| method(i))
                        && before
                            .windows(2)
                            .all(|p| p[0].lines.end <= p[1].lines.start)
                        && after.windows(2).all(|p| p[0].lines.end <= p[1].lines.start)
                    {
                        let alternative = ordered_declarations(&after, &before)
                            .into_iter()
                            .map(|p| DeclarationPair {
                                old_index: p.new_index,
                                new_index: p.old_index,
                            })
                            .collect::<Vec<_>>();
                        let weight = |chain: &[DeclarationPair]| {
                            chain
                                .iter()
                                .map(|p| before[p.old_index].lines.len())
                                .sum::<usize>()
                        };
                        if alternative.len() == ordered.len()
                            && ordered
                                .iter()
                                .zip(&alternative)
                                .all(|(a, b)| a == b || method(a.old_index) && method(b.old_index))
                            && weight(&alternative) > weight(&ordered)
                        {
                            ordered = alternative;
                        }
                    }
                    let destinations = unique_index(&after);
                    for (index, &pair) in ordered.iter().enumerate().rev() {
                        let left = &before[pair.old_index].lines;
                        let right = &after[pair.new_index].lines;
                        // A moved method has a known destination outside this gap.
                        // Separate its deletion from new siblings so shared delimiters
                        // cannot anchor unrelated bodies. Leave possible renames intact.
                        if let Some(next) = ordered.get(index + 1)
                            && pair.old_index + 1 < next.old_index
                            && pair.new_index + 1 < next.new_index
                            && (pair.old_index + 1..next.old_index).all(|i| {
                                method(i)
                                    && destinations.get(before[i].identity).is_some_and(|dest| {
                                        dest.is_some_and(|j| {
                                            j < pair.new_index || j > next.new_index
                                        })
                                    })
                            })
                        {
                            let removed = before[next.old_index - 1].lines.end;
                            let added = after[next.new_index - 1].lines.end;
                            if left.end <= removed
                                && removed <= before[next.old_index].lines.start
                                && right.end <= added
                                && added <= after[next.new_index].lines.start
                            {
                                pending.push(Pending::Boundary(LineAnchor {
                                    old: removed,
                                    new: added,
                                }));
                                pending.push(Pending::Boundary(LineAnchor {
                                    old: removed,
                                    new: right.end,
                                }));
                            }
                        }
                        pending.extend([
                            Pending::Boundary(LineAnchor {
                                old: left.end,
                                new: right.end,
                            }),
                            Pending::Siblings(
                                Some(old_index[pair.old_index]),
                                Some(new_index[pair.new_index]),
                            ),
                            Pending::Boundary(LineAnchor {
                                old: left.start,
                                new: right.start,
                            }),
                        ]);
                    }
                }
            }
        }
        Ok((!anchors.is_empty()).then_some(Self {
            anchors,
            extraction_calls: Vec::new(),
        }))
    }
}

struct Boundaries {
    declarations: std::sync::Arc<[SourceDeclaration]>,
    identity: Vec<String>,
    children: Vec<Vec<usize>>,
}

impl Boundaries {
    fn of(syntax: &ParsedSource, budget: &WorkBudget) -> Result<Self, SyntaxError> {
        let declarations = syntax.declarations_with_budget(budget)?;
        let (identity, semantic) =
            declaration_evidence(&declarations, budget).map_err(syntax_stop)?;
        let mut children = vec![Vec::new(); declarations.len() + 1];
        for (index, declaration) in declarations.iter().enumerate() {
            budget.check().map_err(syntax_stop)?;
            if semantic[index] {
                children[declaration.parent.unwrap_or(declarations.len())].push(index);
            }
        }
        Ok(Self {
            declarations,
            identity,
            children,
        })
    }

    fn children(&self, parent: Option<usize>) -> (Vec<DeclarationBoundary<'_>>, Vec<usize>) {
        let bounds = parent.map(|parent| {
            let declaration = &self.declarations[parent];
            declaration.start_line - 1..declaration.end_line
        });
        self.children[parent.unwrap_or(self.declarations.len())]
            .iter()
            .filter_map(|&index| {
                let declaration = &self.declarations[index];
                let mut lines = declaration.start_line - 1..declaration.end_line;
                if let Some(bounds) = &bounds {
                    lines.start = lines.start.max(bounds.start);
                    lines.end = lines.end.min(bounds.end);
                }
                (lines.start < lines.end).then(|| {
                    (
                        DeclarationBoundary {
                            identity: &self.identity[index],
                            signature: declaration.range_start_line - 1,
                            lines,
                        },
                        index,
                    )
                })
            })
            .unzip()
    }
}

/// Build the same lexical identities and semantic admission used by source display and partitioning.
pub(crate) fn declaration_evidence(
    declarations: &[SourceDeclaration],
    budget: &WorkBudget,
) -> Result<(Vec<String>, Vec<bool>), WorkStop> {
    let mut identity = Vec::<String>::with_capacity(declarations.len());
    let mut semantic = Vec::with_capacity(declarations.len());
    let mut executable = Vec::with_capacity(declarations.len());
    for entry in declarations {
        budget.check()?;
        let parent = entry.parent.map_or("", |parent| identity[parent].as_str());
        identity.push(format!("{parent}/{}:{}", entry.kind, entry.name));
        let inside_callable = entry.parent.is_some_and(|parent| executable[parent]);
        executable.push(entry.callable || inside_callable);
        semantic.push(
            entry.diff_fold_closed.is_some()
                && entry.syntax_valid
                && (!inside_callable
                    || entry.callable
                    || entry.role != SourceDeclarationRole::Binding && !entry.nested_binding),
        );
    }
    Ok((identity, semantic))
}

fn syntax_stop(stop: WorkStop) -> SyntaxError {
    match stop {
        WorkStop::Cancelled => SyntaxError::Cancelled,
        WorkStop::Deadline => SyntaxError::Deadline,
    }
}
