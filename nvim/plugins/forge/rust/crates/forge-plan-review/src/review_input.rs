//! Reconstruct behavior explained by an authored Change before comparing the file.

use std::{collections::HashMap, ops::Range};

use forge_buffer::change::ChangeLine;
use forge_diff::{
    DeclarationAlignment, LineAnchor,
    cache::AnalysisHandle,
    comparison::Input,
    engine::DiffEngine,
    source::{DocumentPair, PairId},
};
use forge_syntax::{
    source::{Representation, SourceSide, SourceVersion},
    syntax::{AlgorithmDiffLineKind, DeclarationCallable, classify_algorithm_diff_line},
    workers::WorkBudget,
};

use super::{calls, calls::CallPresentation, review_alignment, review_diff::ReviewSides};
use crate::error::{PlanReviewError, Result};

/// Zero-based row in either the comparison or the authored presentation.
pub(super) type Row = (SourceSide, usize);

/// Original position of a comparison row in the authored plan.
#[derive(Clone, Copy)]
pub(super) struct Origin {
    /// Authored side and row, including proposed statements rendered as removals.
    pub(crate) row: Row,
    /// Authored diff prefix width in bytes.
    pub(crate) prefix: usize,
}

/// Immutable comparison of one file, with its authored addresses.
pub(super) struct FileComparison {
    /// Original declarations and complete authored behavior.
    pub(crate) authored: ReviewSides,
    /// Old and new presentations compared by the engine.
    pub(crate) sides: ReviewSides,
    /// Matched callable identities in comparison coordinates.
    pub(crate) alignment: DeclarationAlignment,
    /// Raw edits and line comparisons shared by the review.
    pub(crate) handle: AnalysisHandle,
    mapping: RowMapping,
}

impl FileComparison {
    /// Compare a file with each matched proposed Change split into its two sides.
    pub(crate) fn review(design: &super::DeclarationDesign, path: &str) -> Result<Self> {
        let authored = ReviewSides::new(design, path)?;
        let mut alignment = align(path, &authored)?;
        let changes = split_changes(path, &authored, &alignment)?;
        if changes.is_empty() {
            return Self::analyze(authored.clone(), authored, alignment, RowMapping::default());
        }

        let sides = reconstruct(design, path, &changes)?;
        let (mapping, boundaries) = RowMapping::reconstructed(&authored, &sides, &changes);
        alignment = align(path, &sides)?;
        alignment.anchors.extend(boundaries);
        alignment
            .anchors
            .sort_unstable_by_key(|anchor| (anchor.old, anchor.new));
        alignment.anchors.dedup();
        Self::analyze(authored, sides, alignment, mapping)
    }

    /// Compare original authored presentations for saved text and isolated references.
    pub(crate) fn authored(design: &super::DeclarationDesign, path: &str) -> Result<Self> {
        let authored = ReviewSides::new(design, path)?;
        let alignment = align(path, &authored)?;
        Self::analyze(authored.clone(), authored, alignment, RowMapping::default())
    }

    /// Resolve an engine row to its original authored row and prefix.
    pub(crate) fn origin(&self, row: Row) -> Origin {
        if self.mapping.origins.is_empty() {
            return Origin { row, prefix: 0 };
        }
        self.mapping.origins[&row]
    }

    /// Locate an authored row in the comparison, preferring the proposed copy of context.
    pub(crate) fn position(&self, row: Row) -> Option<Row> {
        if self.mapping.origins.is_empty() {
            return Some(row);
        }
        self.mapping.positions.get(&row).copied()
    }

    /// Restore a saved exception only while the same authored row is a raw edit.
    pub(crate) fn current_change(&self, saved: ChangeLine) -> Option<ChangeLine> {
        let original = row_of(saved);
        let current = self.position(original)?;
        let mut edits = self.handle.hunks().iter().map(|edit| match current.0 {
            SourceSide::Old => &edit.old_lines,
            SourceSide::New => &edit.new_lines,
        });
        (self.origin(current).row == original && edits.any(|lines| lines.contains(&current.1)))
            .then(|| change_of(current))
    }

    /// Persist a changed line using its original side and authored row.
    pub(crate) fn saved_change(&self, current: ChangeLine) -> ChangeLine {
        change_of(self.origin(row_of(current)).row)
    }

    /// Find the reconstructed payload extent for a final signature row.
    pub(crate) fn body(&self, signature: Row) -> Option<Range<usize>> {
        self.mapping.bodies.get(&signature).cloned()
    }

    fn analyze(
        authored: ReviewSides,
        sides: ReviewSides,
        alignment: DeclarationAlignment,
        mapping: RowMapping,
    ) -> Result<Self> {
        let source = DocumentPair::Both(
            display_source(sides.before.as_deref())?,
            display_source(sides.after.as_deref())?,
        );
        let analysis = DiffEngine::analyze_inline(
            Input::Anchored(source.as_ref(), &alignment.anchors),
            &WorkBudget::new(None),
        )
        .map_err(|error| PlanReviewError::Callback(Box::new(error)))?;
        let handle = analysis
            .handle(PairId(0))
            .expect("anchored input contains one pair");
        Ok(Self {
            authored,
            sides,
            alignment,
            handle,
            mapping,
        })
    }
}

#[derive(Default)]
struct RowMapping {
    origins: HashMap<Row, Origin>,
    positions: HashMap<Row, Row>,
    bodies: HashMap<Row, Range<usize>>,
}

impl RowMapping {
    fn reconstructed(
        authored: &ReviewSides,
        sides: &ReviewSides,
        changes: &[SplitChange<'_>],
    ) -> (Self, Vec<LineAnchor>) {
        let before = sides
            .before
            .as_deref()
            .expect("split changes have a captured side");
        let after = sides
            .after
            .as_deref()
            .expect("split changes have a proposed side");
        let old = authored
            .before
            .as_deref()
            .expect("split changes have a captured side");
        let new = authored
            .after
            .as_deref()
            .expect("split changes have a proposed side");
        let mut mapping = Self::default();
        mapping.unchanged(SourceSide::Old, old, before, changes);
        mapping.unchanged(SourceSide::New, new, after, changes);
        let mut boundaries = Vec::new();
        for change in changes {
            let before_signature = before.declaration_row[&change.old.signature];
            let after_signature = after.declaration_row[&change.new.signature];
            let authored_signature = new.declaration_row[&change.new.signature];
            let original = (authored_signature, new.body[&authored_signature].end);
            let old_start = mapping.record(
                SourceSide::Old,
                before,
                before_signature,
                original,
                &change.before,
            );
            let new_start = mapping.record(
                SourceSide::New,
                after,
                after_signature,
                original,
                &change.after,
            );
            boundaries.extend(change.boundaries.iter().map(|edge| LineAnchor {
                old: old_start + edge.old,
                new: new_start + edge.new,
            }));
        }
        (mapping, boundaries)
    }

    fn unchanged(
        &mut self,
        side: SourceSide,
        original: &CallPresentation,
        comparison: &CallPresentation,
        changes: &[SplitChange<'_>],
    ) {
        let mut original_rows = original.declaration_row.values().copied().peekable();
        let mut compared_rows = comparison.declaration_row.values().copied().peekable();
        let mut split_signatures = changes
            .iter()
            .map(|change| original.declaration_row[&change.callable(side).signature])
            .collect::<Vec<_>>();
        split_signatures.sort_unstable();
        let original_end = original.declaration.text.lines().count();
        while let (Some(original_row), Some(compared_row)) =
            (original_rows.next(), compared_rows.next())
        {
            self.insert(
                (side, compared_row),
                Origin {
                    row: (side, original_row),
                    prefix: 0,
                },
            );
            if split_signatures.binary_search(&original_row).is_ok() {
                continue;
            }
            let next = original_rows.peek().copied().unwrap_or(original_end);
            for offset in 1..next - original_row {
                self.insert(
                    (side, compared_row + offset),
                    Origin {
                        row: (side, original_row + offset),
                        prefix: 0,
                    },
                );
            }
        }
    }

    fn record(
        &mut self,
        side: SourceSide,
        comparison: &CallPresentation,
        signature: usize,
        (authored_signature, authored_close): (usize, usize),
        payload: &[Payload<'_>],
    ) -> usize {
        let start = signature + 2;
        self.bodies
            .insert((side, signature), start..start + payload.len());
        // The common heading and closing brace belong to the authored proposed body.
        for (current, original) in [
            (signature + 1, authored_signature + 1),
            (comparison.body[&signature].end, authored_close),
        ] {
            self.insert(
                (side, current),
                Origin {
                    row: (SourceSide::New, original),
                    prefix: 0,
                },
            );
        }
        for (offset, line) in payload.iter().enumerate() {
            self.insert((side, start + offset), line.origin);
        }
        start
    }

    fn insert(&mut self, row: Row, origin: Origin) {
        self.origins.insert(row, origin);
        if row.0 == SourceSide::New {
            self.positions.insert(origin.row, row);
        } else {
            self.positions.entry(origin.row).or_insert(row);
        }
    }
}

struct Callable<'source> {
    owner: &'source str,
    signature: usize,
}

struct Payload<'source> {
    text: &'source str,
    origin: Origin,
}

struct SplitChange<'source> {
    old: Callable<'source>,
    new: Callable<'source>,
    before: Vec<Payload<'source>>,
    after: Vec<Payload<'source>>,
    boundaries: Vec<LineAnchor>,
}

impl<'source> SplitChange<'source> {
    fn from_rows(
        old: Callable<'source>,
        new: Callable<'source>,
        rows: impl Iterator<Item = (usize, &'source str)>,
    ) -> Option<Self> {
        use AlgorithmDiffLineKind::{Added, Invalid, Removed};
        let mut split = Self {
            old,
            new,
            before: Vec::new(),
            after: Vec::new(),
            boundaries: Vec::new(),
        };
        let mut has_delta = false;
        split.boundary();
        for (line, text) in rows {
            let row = classify_algorithm_diff_line(text);
            if row.kind == Invalid
                || (row.prefix_width > 0
                    && (row.payload.trim().is_empty()
                        || row.elision_column == Some(row.prefix_width)))
            {
                return None;
            }
            let shared = !matches!(row.kind, Added | Removed);
            has_delta |= !shared;
            if shared {
                split.boundary();
            }
            let origin = Origin {
                row: (SourceSide::New, line),
                prefix: row.prefix_width,
            };
            if row.kind != Added {
                split.before.push(Payload {
                    text: row.payload,
                    origin,
                });
            }
            if row.kind != Removed {
                split.after.push(Payload {
                    text: row.payload,
                    origin,
                });
            }
            if shared {
                split.boundary();
            }
        }
        split.boundary();
        has_delta.then_some(split)
    }

    fn callable(&self, side: SourceSide) -> &Callable<'source> {
        match side {
            SourceSide::Old => &self.old,
            SourceSide::New => &self.new,
        }
    }

    fn boundary(&mut self) {
        self.boundaries.push(LineAnchor {
            old: self.before.len(),
            new: self.after.len(),
        });
    }
}

fn split_changes<'source>(
    path: &str,
    sides: &'source ReviewSides,
    alignment: &DeclarationAlignment,
) -> Result<Vec<SplitChange<'source>>> {
    let (Some(before), Some(after)) = (sides.before.as_deref(), sides.after.as_deref()) else {
        return Ok(Vec::new());
    };
    let baseline: HashMap<_, _> = before
        .callables(path)?
        .iter()
        .map(|call| (before.declaration_row[&(call.line as usize - 1)], call))
        .collect();
    let lines: Vec<_> = after.declaration.text.lines().collect();
    Ok(after
        .callables(path)?
        .iter()
        .filter_map(|proposed| {
            let heading = after.declaration_row[&(proposed.line as usize - 1)];
            let paired_row = alignment.baseline_signature(heading)?;
            split_callable(after, baseline[&paired_row], proposed, &lines)
        })
        .collect())
}

fn split_callable<'source>(
    after: &CallPresentation,
    captured: &'source DeclarationCallable,
    proposed: &'source DeclarationCallable,
    lines: &[&'source str],
) -> Option<SplitChange<'source>> {
    let old = Callable {
        owner: &captured.owner,
        signature: captured.end_line as usize - 1,
    };
    let new = Callable {
        owner: &proposed.owner,
        signature: proposed.end_line as usize - 1,
    };
    let new_signature = after.declaration_row[&new.signature];
    let body = after.body.get(&new_signature)?;
    let heading = after.behavior_row.get(&(new_signature + 1))?;
    if heading.category != "Change" || heading.owner != new.owner || heading.offset != 0 {
        return None;
    }
    let rows = (new_signature + 2..body.end)
        .map(|line| (line, &lines[line][after.behavior_row[&line].column..]));
    SplitChange::from_rows(old, new, rows)
}

fn reconstruct(
    design: &super::DeclarationDesign,
    path: &str,
    changes: &[SplitChange<'_>],
) -> Result<ReviewSides> {
    let parsed = design.parsed()?;
    let mut before = Vec::new();
    let mut after = parsed.proposed_calls.get(path).cloned().unwrap_or_default();
    for change in changes {
        replace_body(&mut before, change.old.owner, &change.before);
        replace_body(&mut after, change.new.owner, &change.after);
    }
    Ok(ReviewSides {
        before: Some(calls::present(path, &design.baseline[path].text, &before)?),
        after: Some(calls::present(path, &parsed.proposed[path], &after)?),
    })
}

fn replace_body(calls: &mut Vec<super::FunctionBody>, owner: &str, lines: &[Payload<'_>]) {
    let mut text = String::new();
    for row in lines {
        text.push_str(row.text);
        text.push('\n');
    }
    let behavior = super::FunctionBehavior::Algorithm(text);
    if let Some(call) = calls.iter_mut().find(|call| call.owner == owner) {
        call.behavior = behavior;
    } else {
        calls.push(super::FunctionBody {
            owner: owner.into(),
            behavior,
        });
    }
}

fn align(path: &str, sides: &ReviewSides) -> Result<DeclarationAlignment> {
    review_alignment::compare(path, sides.before.as_deref(), sides.after.as_deref())
}

fn display_source(presentation: Option<&CallPresentation>) -> Result<SourceVersion> {
    let text = presentation.map_or("", |source| source.declaration.text.as_str());
    Ok(SourceVersion::new(
        text.as_bytes().to_vec(),
        Representation::DisplayOnly,
    )?)
}

fn row_of(line: ChangeLine) -> Row {
    match line {
        ChangeLine::Before(row) => (SourceSide::Old, row),
        ChangeLine::After(row) => (SourceSide::New, row),
    }
}

fn change_of((side, row): Row) -> ChangeLine {
    match side {
        SourceSide::Old => ChangeLine::Before(row),
        SourceSide::New => ChangeLine::After(row),
    }
}
