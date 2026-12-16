//! Membership checks on source edits, independent of body pagination.

use forge_diff::{
    display::RowKind, raw::RawDiff, semantic_view::SourceComparison, visibility::DiffVisibility,
};
use forge_syntax::{
    source::SourceError,
    syntax::{HighlightedSource, SyntaxFamily},
};
use serde::Deserialize;

use crate::{
    presentation::RowChange,
    source_view::declaration_row_change,
    view::{DiffPresentation, DiffViewOptions},
};

/// Hidden edit categories and content classes in a source comparison.
#[derive(Clone, Copy, Debug, Default, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct SourceFilters {
    pub adds: bool,
    pub deletes: bool,
    pub modified: bool,
    pub comments: bool,
    pub types: bool,
    pub imports: bool,
}

impl SourceFilters {
    /// Require an explicit change or content filter before applying import hiding.
    pub fn active(self) -> bool {
        self.adds || self.deletes || self.modified || self.comments || self.types
    }

    /// Decide a Full comparison from nonzero exact line counts when syntax
    /// cannot change the result. Zero lines can describe a mode-only notice.
    pub fn full_counts(self, options: DiffViewOptions, added: u64, deleted: u64) -> Option<bool> {
        if options.presentation != DiffPresentation::Full || added == 0 && deleted == 0 {
            return None;
        }
        let visible = added > 0 && !self.adds || deleted > 0 && !self.deletes;
        if !visible {
            return Some(false);
        }
        (options.visibility == DiffVisibility::All && !self.comments && !self.types).then_some(true)
    }

    /// Find a surviving declaration or changed source row without preparing display pages.
    pub fn matches(
        self,
        diff: &RawDiff,
        old: Option<&HighlightedSource>,
        new: Option<&HighlightedSource>,
        options: DiffViewOptions,
    ) -> Result<bool, SourceError> {
        let semantic = options.presentation == DiffPresentation::Semantic;
        let comparison = (semantic || options.visibility == DiffVisibility::Public)
            .then(|| SourceComparison::analyze(diff, old, new))
            .transpose()?;

        if semantic && let Some(comparison) = &comparison {
            // A declaration fold survives on its heading even when its details remain closed.
            for change in &comparison.change {
                if self.hides(declaration_row_change(change))
                    || options.visibility == DiffVisibility::Public && !change.public_changed
                {
                    continue;
                }
                let (syntax, line) = if let Some(position) = change.after {
                    (new, comparison.after.declaration[position].start_line - 1)
                } else if let Some(position) = change.before {
                    (old, comparison.before.declaration[position].start_line - 1)
                } else {
                    return Err(SourceError::InconsistentMetadata);
                };
                if !self.types || !is_type_row(syntax, line) {
                    return Ok(true);
                }
            }
        }

        for (old_side, syntax, source, kind) in [
            (true, old, &diff.source().old, RowKind::Removed),
            (false, new, &diff.source().new, RowKind::Added),
        ] {
            let mut outline = crate::outline_groups::OutlineRun::default();
            if self.hides(RowChange::from(kind)) {
                continue;
            }
            for hunk in diff.hunks() {
                let (lines, bytes) = if old_side {
                    (&hunk.old_lines, &hunk.old_bytes)
                } else {
                    (&hunk.new_lines, &hunk.new_bytes)
                };
                for (line, text) in lines.clone().zip(source.text()[bytes.clone()].lines()) {
                    if let Some(comparison) = &comparison {
                        if semantic && comparison.row_change(old_side, line).is_some() {
                            continue;
                        }
                        if !comparison.visible_source_line(old_side, line, options.visibility) {
                            continue;
                        }
                    }
                    if self.types && is_type_row(syntax, line) {
                        continue;
                    }
                    if let Some(syntax) = syntax {
                        if self.comments && is_comment_row(syntax, line, text) {
                            continue;
                        }
                        if semantic {
                            let (import, banner) = outline.flags(syntax, line);
                            if banner || import && self.imports {
                                continue;
                            }
                        }
                    }
                    return Ok(true);
                }
            }
        }
        // A text comparison without source changes can represent a mode or path change.
        Ok(diff.hunks().is_empty())
    }

    fn hides(self, kind: RowChange) -> bool {
        match kind {
            RowChange::Context => true,
            RowChange::Added => self.adds,
            RowChange::Modified => self.modified,
            RowChange::Removed => self.deletes,
        }
    }
}

/// Check the displayed side's syntax declaration ranges.
pub(crate) fn is_type_row(syntax: Option<&HighlightedSource>, row: usize) -> bool {
    syntax.is_some_and(|syntax| in_ranges(&syntax.outline().type_declarations, row))
}

/// Check the displayed side's syntax import ranges.
pub(crate) fn is_import_row(syntax: &HighlightedSource, row: usize) -> bool {
    in_ranges(&syntax.outline().import, row)
}

fn in_ranges(ranges: &[std::ops::Range<usize>], row: usize) -> bool {
    ranges
        .get(ranges.partition_point(|range| range.end <= row))
        .is_some_and(|range| range.contains(&row))
}

fn is_comment_row(syntax: &HighlightedSource, row: usize, text: &str) -> bool {
    syntax
        .captures_intersecting_rows(row, row + 1)
        .filter(|capture| {
            capture.family == SyntaxFamily::Highlight && capture.name.starts_with("comment")
        })
        .filter_map(|capture| crate::projection::syntax_row_range(capture, row, row, text, 0))
        .any(|range| {
            text[..range.start.column].trim().is_empty()
                && text[range.end.column..].trim().is_empty()
        })
}
