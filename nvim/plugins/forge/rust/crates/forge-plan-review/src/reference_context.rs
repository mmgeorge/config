use std::collections::HashMap;
use std::sync::Arc;

use crate::error::{Context, Result};
use forge_buffer::block::{BlockMetadata, Decoration};
use forge_syntax::source::SourceSide;
use forge_syntax::syntax::{DeclarationOverview, DeclarationPosition};
use serde::Serialize;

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

/// Declaration-only rows and token positions shared by occurrences in one file.
pub(super) struct ReferenceFile {
    pub(super) presentation: Arc<forge_plan::calls::CallPresentation>,
    positions: Option<HashMap<DeclarationPosition, DeclarationPosition>>,
}

impl ReferenceEntry {
    /// Read only the requested files on the indexed side, independently of review visibility.
    pub(super) fn collect(
        source: &PlanReviewSource,
        side: SourceSide,
        occurrences: Vec<&PlanReference>,
    ) -> Result<Vec<Self>> {
        let design = &source.document.design;
        let mut files = HashMap::new();
        let mut rows = HashMap::new();
        source.analysis.clone().run(|| {
            occurrences.into_iter().map(|reference| {
                let path = reference.path.as_str();
                let file = match files.entry(path) {
                    std::collections::hash_map::Entry::Occupied(entry) => entry.into_mut(),
                    std::collections::hash_map::Entry::Vacant(entry) => entry.insert(
                        ReferenceFile::new(design, path, side)?,
                    ),
                };
                let position = file.position(reference)?;
                let row = position.line as usize - 1;
                let line = match rows.entry((path, row)) {
                    std::collections::hash_map::Entry::Occupied(entry) => entry.into_mut(),
                    std::collections::hash_map::Entry::Vacant(entry) => {
                        let text = file.presentation.plain.lines().nth(row)
                            .context("plan reference display line is unavailable")?;
                        let mut metadata = BlockMetadata::default();
                        super::design_review::declaration_highlights(
                            &mut metadata, &source.syntax, path, side, row, text,
                        )?;
                        entry.insert(ReferenceLine {
                            text: text.into(),
                            text_highlight: metadata.visible_decoration,
                        })
                    }
                };
                Ok(Self { reference: reference.clone(), line: line.clone() })
            }).collect()
        })
    }
}

impl ReferenceFile {
    /// Reuse the canonical side's declaration layout and map reflowed tokens once per file.
    pub(super) fn new(
        design: &forge_plan::DeclarationDesign,
        path: &str,
        side: SourceSide,
    ) -> Result<Self> {
        let presentation = design.declaration(path, side)?.context("reference file is missing")?;
        let saved = match side {
            SourceSide::Old => &design.baseline[path].text,
            SourceSide::New => &design.parsed()?.proposed[path],
        };
        let positions = (saved != &presentation.plain)
            .then(|| DeclarationOverview::display_positions(path, saved, &presentation.plain))
            .transpose()?;
        Ok(Self { presentation, positions })
    }

    /// Locate a token before behavior rows are inserted.
    pub(super) fn position(&self, reference: &PlanReference) -> Result<DeclarationPosition> {
        let saved = DeclarationPosition { line: reference.line, column: reference.column };
        let Some(positions) = &self.positions else {
            return Ok(saved);
        };
        positions.get(&saved).copied().context("plan reference display token is unavailable")
    }
}
