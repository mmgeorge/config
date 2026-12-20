use super::{Correspondence, Relationship, Location, Span, ComparisonError};
use crate::{cache::AnalysisHandle, intraline::{LineComparison, Replacement}, source::DocumentPair};
use forge_syntax::{source::SourceSide, syntax::ParsedSource, workers::{WorkBudget, WorkStop}};
use std::{collections::BTreeMap, ops::Range};

#[derive(Default)]
pub(crate) struct Decisions {
    // Rebinding an overlay changes document ids but preserves local table offsets.
    pub(super) location_count: usize,
    pub(super) reverse_rows: Box<[usize]>,
    pub(crate) hunks: Vec<HunkDecision>,
    pub(crate) extractions: Vec<crate::extraction::Extraction>,
    pub(crate) languages: [Option<forge_syntax::syntax::SyntaxLanguage>; 2],
    pub(crate) declarations: Vec<(SourceSide, Range<usize>, Range<usize>)>,
    pub(crate) comments: BTreeMap<usize, LineComparison>,
}

#[derive(Default)]
pub(crate) struct HunkDecision {
    pub(crate) displaced: bool,
    pub(crate) shared_cost: usize,
    pub(crate) renamed: Option<Vec<LineComparison>>,
    pub(crate) structural: Option<Vec<LineComparison>>,
    pub(crate) replacement: Option<Replacement>,
}

/// Unclaimed row offsets relative to the original edit.
pub(crate) struct LineGap {
    pub(crate) hunk: usize,
    pub(crate) old: Range<usize>,
    pub(crate) new: Range<usize>,
    pub(crate) pairs: Vec<crate::line_matching::LinePair>,
}

pub(crate) struct ComparisonState {
    pub(crate) affected: super::affected::AffectedRegions,
    pub(crate) raw: AnalysisHandle,
    pub(crate) locations: Vec<Location>,
    pub(crate) matches: Vec<Correspondence>,
    pub(crate) unresolved: Vec<LineGap>,
    pub(crate) displaced: Vec<crate::matching::Candidate>,
    pub(crate) spans: Vec<Span>,
    pub(crate) relationships: Vec<Relationship>,
    pub(crate) decisions: Decisions,
}

pub(crate) struct ComparisonContext<'a> {
    pub(crate) engine: Option<&'a crate::engine::DiffEngine>,
    pub(crate) container: Option<forge_syntax::syntax::normalized::Text>,
    pub(crate) syntax: [Option<&'a ParsedSource>; 2],
    pub(crate) budget: &'a WorkBudget,
    pub(crate) options: super::DiffOptions,
    pub(crate) pair: DocumentPair,
}

impl ComparisonContext<'_> {
    pub(crate) fn check(&self) -> Result<(), ComparisonError> {
        self.budget.check().map_err(stop)
    }

    pub(crate) fn roots(&self) -> Option<[&ParsedSource; 2]> {
        let [Some(left), Some(right)] = self.syntax else { return None };
        (self.options.mode == super::MatchingMode::Automatic && left.language() == right.language())
            .then_some([left, right])
    }

    pub(crate) fn location(&self, side: SourceSide, bytes: Range<usize>) -> Location {
        let document = match (self.pair, side) {
            (DocumentPair::Both(id, _), SourceSide::Old)
            | (DocumentPair::Both(_, id), SourceSide::New)
            | (DocumentPair::Created(id) | DocumentPair::Deleted(id), _) => id,
        };
        Location { side, document, bytes }
    }
}

pub(crate) fn stop(reason: WorkStop) -> ComparisonError {
    use crate::engine::EngineError;
    ComparisonError::Analysis(match reason {
        WorkStop::Cancelled => EngineError::Cancelled,
        WorkStop::Deadline => EngineError::Deadline,
    })
}

impl ComparisonState {
    pub(crate) fn claim(&mut self, before: Location, after: Location, kind: super::MatchKind) {
        if before.bytes.is_empty() || after.bytes.is_empty() { return; }
        let start = self.locations.len();
        self.locations.extend([before, after]);
        self.matches.push(Correspondence {
            before: start..start + 1, after: start + 1..start + 2, kind, subtree_end: 0,
        });
    }

    pub(super) fn order_matches(&mut self, context: &ComparisonContext<'_>) -> Result<(), ComparisonError> {
        let locations = &self.locations;
        self.matches.sort_by_key(|item| {
            let a = &locations[item.before.start].bytes;
            let b = &locations[item.after.start].bytes;
            (a.start, std::cmp::Reverse(a.end), b.start, std::cmp::Reverse(b.end))
        });
        let mut stack: Vec<usize> = Vec::new();
        let mut consumed = 0;
        let mut accepted: Vec<Correspondence> = Vec::with_capacity(self.matches.len());
        for item in self.matches.drain(..) {
            context.check()?;
            let a = &locations[item.before.start].bytes;
            let b = &locations[item.after.start].bytes;
            if self.raw.source().old().text().get(a.clone()).is_none()
                || self.raw.source().new_side().text().get(b.clone()).is_none() {
                return Err(ComparisonError::InvalidRange);
            }
            while let Some(&index) = stack.last() {
                let end = accepted.len();
                let parent = &mut accepted[index];
                if locations[parent.before.start].bytes.end > a.start { break; }
                consumed = locations[parent.after.start].bytes.end;
                parent.subtree_end = end;
                stack.pop();
            }
            if b.start < consumed { continue; }
            if let Some(&index) = stack.last() {
                let parent = &accepted[index];
                let x = &locations[parent.before.start].bytes;
                let y = &locations[parent.after.start].bytes;
                if a.end > x.end || b.start < y.start || b.end > y.end || (a == x && b == y) { continue; }
            }
            stack.push(accepted.len());
            accepted.push(item);
        }
        for index in stack { accepted[index].subtree_end = accepted.len(); }
        // Keep only accepted locations and release storage for discarded proposals.
        let mut compact = Vec::with_capacity(2 * accepted.len());
        for item in &mut accepted {
            let start = compact.len();
            compact.push(locations[item.before.start].clone());
            compact.push(locations[item.after.start].clone());
            item.before = start..start + 1;
            item.after = start + 1..start + 2;
        }
        self.locations = compact;
        self.matches = accepted;
        self.index_rows(context)?;
        Ok(())
    }

    /// Row correspondence may cross or fan out. Keep it outside the ordered
    /// match tree so pruning intersecting claims cannot lose those links.
    fn index_rows(&mut self, context: &ComparisonContext<'_>) -> Result<(), ComparisonError> {
        let mut pairs = Vec::new();
        for (hunk, decision) in self.raw.hunks().iter().zip(&self.decisions.hunks) {
            context.check()?;
            for rows in [&decision.structural, &decision.renamed].into_iter().flatten() {
                for (line, row) in hunk.new_lines.clone().zip(rows.iter().skip(hunk.old_lines.len())) {
                    collect_links(&mut pairs, line, row);
                }
            }
            if decision.structural.is_none() && decision.renamed.is_none()
                && let Some(replacement) = &decision.replacement
            {
                for pair in &replacement.pairs {
                    pairs.push((hunk.old_lines.start + pair.old, hunk.new_lines.start + pair.new));
                }
            }
        }
        for (&line, row) in &self.decisions.comments {
            collect_links(&mut pairs, line, row);
        }
        for extraction in &self.decisions.extractions {
            collect_links(&mut pairs, extraction.call, &extraction.replacement);
            for (&line, row) in &extraction.moved {
                collect_links(&mut pairs, line, row);
            }
        }
        pairs.sort_unstable();
        pairs.dedup();
        let first = self.locations.len();
        if !pairs.is_empty() {
            let old = changed_rows(context, &self.raw, SourceSide::Old, pairs.iter().map(|p| p.0))?;
            let new = changed_rows(context, &self.raw, SourceSide::New, pairs.iter().map(|p| p.1))?;
            self.locations.reserve(pairs.len() * 2);
            for (a, b) in pairs {
                context.check()?;
                let (Some(left), Some(right)) = (old.get(&a), new.get(&b)) else { continue };
                self.locations.push(context.location(SourceSide::Old, left.clone()));
                self.locations.push(context.location(SourceSide::New, right.clone()));
            }
            let mut reverse: Vec<_> = (first..self.locations.len()).step_by(2).collect();
            reverse.sort_unstable_by_key(|&i| (self.locations[i + 1].bytes.start, i));
            self.decisions.reverse_rows = reverse.into_boxed_slice();
        }
        self.decisions.location_count = self.locations.len();
        Ok(())
    }
}

fn collect_links(pairs: &mut Vec<(usize, usize)>, line: usize, row: &LineComparison) {
    if let Some(old) = row.counterpart {
        pairs.push((old, line));
    }
    for part in row.inline.iter().flatten() {
        if let Some(old) = part.old_line {
            pairs.push((old, line));
        }
    }
    if let Some(unit) = &row.structural {
        use crate::structural::Change;
        if matches!(unit.change, Change::Added | Change::Removed) || !unit.new.contains(&line) {
            return;
        }
        if unit.old.len() == 1 {
            pairs.push((unit.old.start, line));
        } else if unit.new.len() == 1 {
            pairs.extend(unit.old.clone().map(|old| (old, line)));
        } else if unit.old.len() == unit.new.len() && row.counterpart.is_none() {
            pairs.push((unit.old.start + (line - unit.new.start), line));
        }
    }
}

/// Translate zero-based row numbers in a single pass over changed bytes.
fn changed_rows(
    context: &ComparisonContext<'_>,
    raw: &crate::RawDiff,
    side: SourceSide,
    requested: impl Iterator<Item = usize>,
) -> Result<BTreeMap<usize, Range<usize>>, ComparisonError> {
    let mut result = BTreeMap::new();
    let Some(source) = raw.source().side(side) else { return Ok(result) };
    let mut requested: Vec<_> = requested.collect();
    requested.sort_unstable();
    requested.dedup();
    let mut next = requested.into_iter().peekable();
    for hunk in raw.hunks() {
        context.check()?;
        let (lines, bytes) = match side {
            SourceSide::Old => (&hunk.old_lines, &hunk.old_bytes),
            SourceSide::New => (&hunk.new_lines, &hunk.new_bytes),
        };
        while next.peek().is_some_and(|line| *line < lines.start) {
            next.next();
        }
        let Some(&line) = next.peek() else { break };
        if line >= lines.end { continue; }
        let mut start = bytes.start;
        for (line, text) in lines.clone().zip(source.text()[bytes.clone()].split_inclusive('\n')) {
            context.check()?;
            if next.next_if_eq(&line).is_some() {
                let content = text.strip_suffix("\r\n").or_else(|| text.strip_suffix('\n')).unwrap_or(text);
                result.insert(line, start..start + content.len());
                if next.peek().is_none_or(|next| *next >= lines.end) { break; }
            }
            start += text.len();
        }
    }
    Ok(result)
}
