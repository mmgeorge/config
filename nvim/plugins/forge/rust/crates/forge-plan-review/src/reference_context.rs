use std::collections::{HashMap, HashSet};

use crate::error::{Context, Result};
use forge_buffer::block::Decoration;
use forge_buffer::width::WidthProfile;
use serde::Serialize;

use super::PlanReviewTarget;
use super::references::PlanReference;
use super::review_source::PlanReviewSource;

#[derive(Clone, Serialize)]
struct ReferenceLine {
    text: String,
    text_highlight: Vec<Decoration>,
}

#[derive(Serialize)]
/// One semantic reference paired with its immutable, unfolded review line.
pub(super) struct ReferenceEntry {
    #[serde(flatten)]
    reference: PlanReference,
    #[serde(flatten)]
    line: ReferenceLine,
}

/// Caches full-line syntax independently of review folds, annotations, and viewport widths.
pub(super) struct ReferenceContext {
    /// Declaration rows keyed by path, side, and saved line.
    row: HashMap<(String, String, u32), ReferenceLine>,
}

impl ReferenceContext {
    /// Project one saved side once, reusing the review's existing syntax handles.
    pub(super) fn build(source: &PlanReviewSource, baseline: bool) -> Result<Self> {
        let mut document = source.document.clone();
        let design = &mut document.design;
        if baseline {
            design.proposed_source.clear();
            let parsed = design.parsed_mut()?;
            parsed.proposed.clear();
            parsed.proposed_calls.clear();
        } else {
            design.baseline.clear();
        }
        // Each side renders independently, so its parsed structure must describe exactly the
        // proposed source left after clearing the other side.
        let fingerprint = design.source_fingerprint()?;
        design.parsed_mut()?.source_fingerprint = fingerprint;
        let (blocks, targets) = super::design_review::render_blocks(
            &document,
            &WidthProfile::default(),
            &source.syntax,
            None,
            super::design_review::ReviewSelection {
                filter: forge_syntax::syntax::DeclarationFilter::ALL,
                revealed: &HashSet::new(),
                body: None,
            },
        )?;
        let mut row = HashMap::new();
        for block in blocks {
            for target in &block.metadata.target {
                let anchor = targets
                    .get(&target.id)
                    .context("reference context target is unavailable")?;
                let PlanReviewTarget::Declaration {
                    path, side, line, ..
                } = &anchor.target
                else {
                    continue;
                };
                let position = target.range.start.row;
                let text = block
                    .text
                    .row(position)
                    .context("reference context row is unavailable")?;
                let text_highlight = block
                    .metadata
                    .visible_decoration
                    .iter()
                    .filter_map(|decoration| {
                        if decoration.range.start.row > position
                            || decoration.range.end.row < position
                        {
                            return None;
                        }
                        let mut decoration = decoration.clone();
                        decoration.range.start.column = if decoration.range.start.row == position {
                            decoration.range.start.column
                        } else {
                            0
                        };
                        decoration.range.end.column = if decoration.range.end.row == position {
                            decoration.range.end.column
                        } else {
                            text.len()
                        };
                        decoration.range.start.row = 0;
                        decoration.range.end.row = 0;
                        Some(decoration)
                    })
                    .collect();
                row.entry((path.clone(), side.clone(), *line))
                    .or_insert_with(|| ReferenceLine {
                        text: text.into(),
                        text_highlight,
                    });
            }
        }
        Ok(Self { row })
    }

    /// Retain the display line after releasing the review lock.
    pub(super) fn entry(&self, reference: &PlanReference) -> Result<ReferenceEntry> {
        let line = self
            .row
            .get(&(
                reference.path.clone(),
                reference.side.clone(),
                reference.line,
            ))
            .context("plan reference display line is unavailable")?;
        Ok(ReferenceEntry {
            reference: reference.clone(),
            line: line.clone(),
        })
    }
}
