//! Membership checks on source edits, independent of body pagination.

use forge_diff::{raw::RawDiff, semantic_view::SourceComparison, visibility::DiffVisibility};
use forge_syntax::{
    source::SourceError,
    syntax::{HighlightedSource, SyntaxFamily},
};
use serde::Deserialize;

use crate::view::{DiffPresentation, DiffViewOptions};

/// Hidden edit categories and content classes in a source comparison.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq, Deserialize, serde::Serialize)]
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
        if options.tree_sitter_diff
            && added > 0
            && deleted > 0
            && (self.adds || self.deletes || self.modified)
        {
            return None;
        }
        // Counts prove membership only if both extremes (no partners and
        // the maximum possible number of partners) give the same answer.
        let unpaired = added > 0 && !self.adds || deleted > 0 && !self.deletes;
        let paired = added > deleted && !self.adds
            || deleted > added && !self.deletes
            || added.min(deleted) > 0 && !self.modified;
        if unpaired != paired {
            return None;
        }
        if !unpaired {
            return Some(false);
        }
        (options.visibility == DiffVisibility::All && !self.comments && !self.types && !self.imports).then_some(true)
    }

    /// Find a surviving declaration or changed source row without preparing display pages.
    pub fn matches(
        self,
        diff: &RawDiff,
        old: Option<&HighlightedSource>,
        new: Option<&HighlightedSource>,
        options: DiffViewOptions,
    ) -> Result<bool, SourceError> {
        Ok(diff.hunks().is_empty() || self.visit(diff, old, new, options, |_, _| true)?)
    }

    pub(crate) fn selection(
        self, diff: &RawDiff, old: Option<&HighlightedSource>, new: Option<&HighlightedSource>,
        options: DiffViewOptions,
    ) -> Result<EditSelection, SourceError> {
        let mut selection = EditSelection::default();
        self.visit(diff, old, new, options, |side, line| {
            selection.lines[side].insert(line);
            false
        })?;
        selection.filters = self;
        Ok(selection)
    }

    fn visit(
        self, diff: &RawDiff, old: Option<&HighlightedSource>, new: Option<&HighlightedSource>,
        options: DiffViewOptions, mut stop: impl FnMut(usize, usize) -> bool,
    ) -> Result<bool, SourceError> {
        let comparison = (options.visibility == DiffVisibility::Public)
            .then(|| SourceComparison::analyze(diff, old, new))
            .transpose()?;
        let renames = forge_diff::rename::RenameComparison::default();
        for (index, hunk) in diff.hunks().iter().enumerate() {
            let structural = if options.tree_sitter_diff
                && let (Some(before), Some(after)) = (old, new)
            {
                let mut rows = forge_diff::structural::compare(
                    diff,
                    index,
                    before,
                    after,
                    comparison.as_ref(),
                );
                if options.hide_rename_references
                    && options.visibility == DiffVisibility::All
                {
                    renames.apply(diff, index, before, after, &mut rows);
                }
                rows
            } else {
                None
            };
            let pairs = if structural.is_none()
                && (self.modified != self.adds || self.modified != self.deletes)
            {
                let syntax = old.zip(new).filter(|_| options.tree_sitter_diff).map(|(a, b)| [a, b]);
                forge_diff::intraline::source_hunk_pairs(diff, index, syntax)
            } else {
                Vec::new()
            };
            for (side, (syntax, source, lines, bytes, hidden)) in [
                (
                    old,
                    &diff.source().old,
                    &hunk.old_lines,
                    &hunk.old_bytes,
                    self.deletes,
                ),
                (
                    new,
                    &diff.source().new,
                    &hunk.new_lines,
                    &hunk.new_bytes,
                    self.adds,
                ),
            ]
            .into_iter()
            .enumerate()
            {
                let old_side = side == 0;
                let mut partners = pairs
                    .iter()
                    .map(|pair| if old_side { pair.old } else { pair.new })
                    .peekable();
                for (line, text) in lines.clone().zip(source.text()[bytes.clone()].lines()) {
                    let paired = partners.next_if_eq(&(line - lines.start)).is_some();
                    let hidden = if let Some(rows) = &structural {
                        use forge_diff::structural::Change;
                        let index =
                            line - lines.start + if old_side { 0 } else { hunk.old_lines.len() };
                        match rows[index].structural.as_ref().map(|row| row.change) {
                            Some(Change::Preserved) => true,
                            Some(Change::Added | Change::Insertion) => self.adds,
                            Some(Change::Removed | Change::Deletion) => self.deletes,
                            Some(Change::Substitution) => self.modified,
                            None => rows[index].inline.is_some() || hidden,
                        }
                    } else if paired {
                        self.modified
                    } else {
                        hidden
                    };
                    if hidden {
                        continue;
                    }
                    if let Some(comparison) = &comparison {
                        if !comparison.visible_source_line(old_side, line, options.visibility) {
                            continue;
                        }
                    }
                    if !self.content_visible(syntax, line, text) { continue; }
                    if stop(side, line) { return Ok(true); }
                }
            }
        }
        Ok(false)
    }

    pub(crate) fn content_visible(self, syntax: Option<&HighlightedSource>, line: usize, text: &str) -> bool {
        syntax.is_none_or(|s| !(self.types && is_type_row(Some(s), line)
            || self.imports && is_import_row(s, line)
            || self.comments && is_comment_row(s, line, text)))
    }
}

    /// Surviving edits in original source coordinates, before layout or expansion.
    #[derive(Default)]
    pub(crate) struct EditSelection {
        lines: [std::collections::BTreeSet<usize>; 2],
        pub(crate) filters: SourceFilters,
    }

    impl EditSelection {
        pub(crate) fn intersects(&self, old: &std::ops::Range<usize>, new: &std::ops::Range<usize>) -> bool {
            self.lines[0].range(old.clone()).next().is_some()
                || self.lines[1].range(new.clone()).next().is_some()
        }

        pub(crate) fn includes(&self, row: &forge_diff::display::DisplayRow) -> bool {
            row.old_coordinate().is_some_and(|c| self.admits(c.side, c.line))
                || row.new_coordinate().is_some_and(|c| self.admits(c.side, c.line))
        }

        pub(crate) fn admits(&self, side: forge_syntax::source::SourceSide, line: usize) -> bool {
            self.lines[usize::from(side == forge_syntax::source::SourceSide::New)].contains(&line)
        }

        pub(crate) fn touches(&self, comparison: &SourceComparison, index: usize) -> bool {
            let change = &comparison.change[index];
            [(change.before, &comparison.before), (change.after, &comparison.after)]
                .into_iter().enumerate().any(|(side, (position, inventory))| {
                    position.is_some_and(|position| {
                        let decl = &inventory.declaration[position];
                        self.lines[side].range(decl.start_line - 1..decl.end_line).next().is_some()
                    })
                })
        }
    }

/// Check the displayed side's syntax declaration ranges.
pub(crate) fn is_type_row(syntax: Option<&HighlightedSource>, row: usize) -> bool {
    syntax.is_some_and(|syntax| in_ranges(&syntax.outline().type_declarations, row))
}

/// Check whether the displayed row belongs to an import group.
pub(crate) fn is_import_row(syntax: &HighlightedSource, row: usize) -> bool {
    in_ranges(&syntax.outline().import_groups, row)
}

fn in_ranges(ranges: &[std::ops::Range<usize>], row: usize) -> bool {
    ranges
        .get(ranges.partition_point(|range| range.end <= row))
        .is_some_and(|range| range.contains(&row))
}

pub(crate) fn is_comment_row(syntax: &HighlightedSource, row: usize, text: &str) -> bool {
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
