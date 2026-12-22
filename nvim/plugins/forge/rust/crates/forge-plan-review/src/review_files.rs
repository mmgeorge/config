use super::review_input::FileComparison;
use forge_syntax::source::SourceSide;
use super::{DeclarationDesign, PlanReviewTarget, RenderedPlan};
use crate::error::{Context, Result};
use std::collections::{BTreeSet, HashMap};
use std::sync::{Arc, OnceLock};

pub(super) type ReviewSymbolCache = Arc<OnceLock<super::review_symbols::NarrativeSymbols>>;

/// The saved navigation index owns canonical line numbers even before a body is loaded.
#[derive(Default)]
pub struct ReviewFiles {
    pub files: Vec<FileHeading>,
    pub loaded: BTreeSet<String>,
    /// Presentation only, scoped to this captured revision and visibility filter.
    pub(super) gaps: HashMap<String, forge_diff_view::projection::GapExtent>,
    pub(super) saved: HashMap<String, u32>,
    pub(super) pinned: BTreeSet<u32>,
    comparisons: HashMap<String, OnceLock<FileComparison>>,
    by_path: HashMap<String, usize>,
    pub(super) symbols: ReviewSymbolCache,
}

#[derive(Clone)]
pub struct FileHeading {
    pub id: String,
    pub before: String,
    pub after: String,
    pub delta: Option<super::design::DeclarationDelta>,
    pub visibility: super::render::FileVisibility,
    pub first_line: u32,
    pub rows: u32,
}

impl ReviewFiles {
    pub fn new(
        design: &DeclarationDesign,
        rendered: &RenderedPlan,
        expanded: &BTreeSet<String>,
    ) -> Result<Self> {
        let mut result = Self::default();
        let parsed = design.parsed()?;
        let lines = rendered.markdown.lines().collect::<Vec<_>>();
        for anchor in &rendered.navigation.anchor {
            // Formatter-inserted blank lines can reuse a real declaration’s source position.
            if matches!(anchor.target, PlanReviewTarget::Declaration { .. })
                && lines[anchor.line as usize - 1].trim().is_empty()
            {
                continue;
            }
            if matches!(anchor.target, PlanReviewTarget::Declaration { .. } | PlanReviewTarget::Behavior { .. }) {
                result.saved.entry(anchor.json_path.clone()).or_insert(anchor.line);
            }
        }
        let line_count = lines.len();
        let mut end = if super::implementation_report::report_exchange(&rendered.navigation.plan_id)
            .is_some()
        {
            // Reports end after Changes and the canonical walkthrough anchors.
            u32::try_from(line_count - design.document.walkthrough.len())?
        } else {
            super::design_review::test_source_range(rendered)?.0 as u32
        };
        // The blank separator immediately before Tests belongs to the section, not its last file.
        for anchor in rendered.navigation.anchor.iter().rev() {
            let PlanReviewTarget::File { path } = &anchor.target else {
                continue;
            };
            if !anchor.json_path.starts_with("/design/proposed/") {
                continue;
            }
            let before = design
                .moved
                .iter()
                .find(|(_, to)| *to == path)
                .map_or(path, |(from, _)| from);
            let id = format!("plan:design:file:{}", super::digest(before.as_bytes()));
            crate::error::ensure!(
                (1..=line_count).contains(&(anchor.line as usize)),
                "file heading is outside the saved plan"
            );
            let slot = OnceLock::new();
            let visibility = match rendered.navigation.file_visibility.get(path) {
                Some(
                    visibility @ (super::render::FileVisibility::Empty
                    | super::render::FileVisibility::Modes(_)),
                ) => *visibility,
                _ => {
                    // Derive independent filters for revisions saved before they were recorded.
                    let comparison = FileComparison::review(design, before, path)?;
                    let visibility = super::review_diff::FileDiff::new(
                        before, path, &comparison, None, &[], &[],
                    )?.visibility(&comparison.sides)?;
                    slot.get_or_init(|| comparison);
                    visibility
                }
            };
            result.comparisons.insert(id.clone(), slot);
            result.files.push(FileHeading {
                first_line: anchor.line,
                id,
                before: before.clone(),
                after: path.clone(),
                delta: parsed.review_delta(design, before, path),
                visibility,
                rows: end
                    .checked_sub(anchor.line)
                    .context("invalid plan file range")?,
            });
            end = anchor.line;
        }
        result.files.reverse();
        for (index, file) in result.files.iter().enumerate() {
            result.by_path.insert(file.after.clone(), index);
            result.by_path.insert(file.before.clone(), index);
            if expanded.contains(&file.id) {
                result.loaded.insert(file.id.clone());
            }
        }
        for test in &design.document.tests {
            let id = format!("plan:tests:file:{}", super::digest(test.file.as_bytes()));
            if expanded.contains(&id) {
                result.loaded.insert(id);
            }
        }
        Ok(result)
    }

    /// Share one immutable comparison across layouts for this revision.
    pub(super) fn comparison(&self, design: &DeclarationDesign, file: &FileHeading) -> Result<&FileComparison> {
        let slot = &self.comparisons[&file.id];
        if let Some(current) = slot.get() {
            return Ok(current);
        }
        let next = FileComparison::review(design, &file.before, &file.after)?;
        Ok(slot.get_or_init(|| next))
    }

    /// Refresh the saved source positions after a successful comment replacement.
    pub(super) fn pin(&mut self, comments: &[super::ReviewAnnotation]) -> bool {
        let next = comments.iter().flat_map(|comment| {
            comment.source.start_line..=comment.source.end_line
        }).collect::<BTreeSet<_>>();
        let changed = self.pinned != next;
        self.pinned = next;
        changed
    }

    /// Restore feedback excerpts through the same addresses used by navigation.
    pub(super) fn pinned_positions(&self, file: &FileHeading, comparison: &FileComparison) -> Vec<(SourceSide, u32)> {
        let mut positions = std::collections::BTreeMap::new();
        let range = file.first_line..file.first_line + file.rows;
        if self.pinned.range(range).next().is_none() {
            return Vec::new();
        }
        for (side, path, source) in [
            (SourceSide::Old, &file.before, &comparison.authored.before),
            (SourceSide::New, &file.after, &comparison.authored.after),
        ] {
            let Some(source) = source else { continue };
            for (line, text) in source.declaration.text.lines().enumerate() {
                if !source.behavior_row.contains_key(&line)
                    && (text.trim().is_empty() || source.declaration_row.get(&source.plain_row[line]) != Some(&line))
                {
                    continue;
                }
                if let Some(address) = super::design_review::source_address(source, side, path, line)
                    && let Some(&saved) = self.saved.get(&address)
                    && self.pinned.contains(&saved)
                    && let Some((side, row)) = comparison.position((side, line))
                {
                    // Prefer the proposed coordinate for shared saved context.
                    positions.insert(saved, (side, row as u32));
                }
            }
        }
        positions.into_values().collect()
    }

    /// Visible prose and value references use the complete declaration namespace.
    pub(super) fn symbols(
        &self,
        design: &DeclarationDesign,
    ) -> Result<&super::review_symbols::NarrativeSymbols> {
        if let Some(symbols) = self.symbols.get() {
            return Ok(symbols);
        }
        let symbols =
            super::review_symbols::NarrativeSymbols::new(design, std::path::Path::new(""))?;
        Ok(self.symbols.get_or_init(|| symbols))
    }

    pub fn for_path(&self, path: &str) -> Option<&FileHeading> {
        self.by_path.get(path).map(|&index| &self.files[index])
    }
}
