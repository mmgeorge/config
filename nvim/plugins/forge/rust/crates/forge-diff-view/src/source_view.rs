//! Demand-loaded source detail rows share exact coordinates with the Full presentation.

use crate::cursor::{DisplayCursor, DisplayGap};
use std::collections::HashSet;
use std::ops::Range;
use std::sync::Arc;

use crate::presentation::RowChange;
use forge_diff::DiffVisibility;
use forge_diff::SourceComparison;
use forge_diff::cache::AnalysisHandle;
use forge_diff::{ChunkLimits, DisplayChunk, DisplayHunk, DisplayRow, DisplayState};
use forge_diff::{RawDiff, RawHunkId};
use forge_syntax::source::{SourceCoordinate, SourceError, SourceIdentity, SourceSide};
use forge_syntax::syntax::{HighlightedSource, SyntaxFamily};

/// Signature text and change evidence supplied to the common declaration renderer.
#[derive(Clone)]
pub struct DeclarationSignature {
    pub origin: SourceCoordinate,
    pub(crate) source_identity: SourceIdentity,
    pub identity: String,
    pub text: String,
    pub old_line: Option<usize>,
    pub new_line: Option<usize>,
    pub change: RowChange,
    pub(crate) initially_open: bool,
    pub(crate) field_comment_changed: bool,
}

/// Paged detail for an entire comparison or one selected semantic declaration.
/// Creating a cursor formats no body rows and never reparses or reacquires sources.
#[derive(Clone)]
pub struct SourceViewCursor {
    selection: Option<Arc<crate::source_filter::EditSelection>>,
    cursor: DisplayCursor,
    full_syntax: [Option<HighlightedSource>; 2],
    comparison: Option<Arc<SourceComparison>>,
    extent: Option<[Option<Range<usize>>; 2]>,
    declaration: Option<usize>,
    unclassified: Option<Arc<UnclassifiedScope>>,
    visibility: DiffVisibility,
}

struct UnclassifiedScope {
    all_hunk: HashSet<RawHunkId>,
    public_hunk: HashSet<RawHunkId>,
}

impl SourceViewCursor {
    pub(crate) fn with_visibility(
        mut self,
        visibility: DiffVisibility,
    ) -> Result<Self, SourceError> {
        if visibility == DiffVisibility::Public && self.comparison.is_none() {
            return Err(SourceError::InconsistentMetadata);
        }
        self.visibility = visibility;
        Ok(self)
    }
    /// Preserve ordinary Full/All paging without preparing semantic analysis.
    pub(crate) fn full(
        diff: AnalysisHandle,
        old: Option<&HighlightedSource>,
        new: Option<&HighlightedSource>,
    ) -> Self {
        let cursor = DisplayCursor::new(diff, 3);
        let cursor = if old.is_some() || new.is_some() {
            cursor.with_syntax_context(old, new)
        } else {
            cursor
        };
        Self {
            cursor,
            full_syntax: [old.cloned(), new.cloned()],
            selection: None,
            comparison: None,
            extent: None,
            declaration: None,
            unclassified: None,
            visibility: DiffVisibility::All,
        }
    }

    /// Select Full rows or one declaration's details by its comparison-local change index.
    ///
    /// Foreign comparisons return InconsistentIdentity. An invalid declaration index
    /// returns InconsistentMetadata. Neither error creates a partially usable cursor.
    pub fn new(
        diff: AnalysisHandle,
        comparison: Arc<SourceComparison>,
        declaration: Option<usize>,
        visibility: DiffVisibility,
    ) -> Result<Self, SourceError> {
        if diff.source().old().identity() != comparison.source.old().identity()
            || diff.source().new_side().identity() != comparison.source.new_side().identity()
        {
            return Err(SourceError::InconsistentIdentity);
        }
        let extent = declaration
            .map(|index| {
                let change = comparison
                    .change
                    .get(index)
                    .ok_or(SourceError::InconsistentMetadata)?;
                Ok::<_, SourceError>([
                    change.before.map(|index| {
                        let entry = &comparison.before.declaration[index];
                        entry.start_line - 1..entry.end_line
                    }),
                    change.after.map(|index| {
                        let entry = &comparison.after.declaration[index];
                        entry.start_line - 1..entry.end_line
                    }),
                ])
            })
            .transpose()?;
        let cursor = match &extent {
            Some([old, new]) => {
                DisplayCursor::within_source_ranges(diff, 3, old.clone(), new.clone())
            }
            None => DisplayCursor::new(diff, 3),
        };
        Ok(Self {
            cursor,
            full_syntax: [None, None],
            selection: None,
            comparison: Some(comparison),
            extent,
            declaration,
            unclassified: None,
            visibility,
        })
    }

    /// Page raw rows with no unique changed declaration. Unsupported sources and
    /// ambiguous same-line declarations remain accessible through this cursor.
    /// Unchanged context cannot create a fallback section without an unclassified edit.
    pub fn unclassified(
        diff: AnalysisHandle,
        comparison: Arc<SourceComparison>,
        visibility: DiffVisibility,
    ) -> Result<Self, SourceError> {
        let mut cursor = Self::new(diff.clone(), comparison.clone(), None, visibility)?;
        let scope = UnclassifiedScope::new(&diff, &comparison);
        cursor.unclassified = Some(Arc::new(scope));
        Ok(cursor)
    }

    pub(crate) fn enable_inline_replacements(&mut self, structural: bool) {
        if self.declaration.is_none()
            && self.unclassified.is_none()
            && self.visibility == DiffVisibility::All
        {
            self.cursor.enable_inline_replacements();
        }
        if structural && let [Some(before), Some(after)] = &self.full_syntax {
            self.cursor.enable_structural_matching(before, after);
        }
    }

    /// Share the file's reference analysis across rebuilt Full cursors.
    pub(crate) fn hide_rename_references(&mut self) {
        self.cursor.hide_rename_references();
    }

    /// Return a bounded batch, retaining continuation when a filtered batch is empty.
    /// Limits bound source work per call rather than the total accessible content.
    pub fn next_rows(&mut self, limits: ChunkLimits) -> DisplayChunk {
        if self
            .unclassified
            .as_ref()
            .is_some_and(|scope| match self.visibility {
                DiffVisibility::All => scope.all_hunk.is_empty(),
                DiffVisibility::Public => scope.public_hunk.is_empty(),
            })
        {
            return DisplayChunk {
                rows: Vec::new(),
                text_bytes: 0,
                decorations: 0,
                state: DisplayState::Complete,
            };
        }
        let mut chunk = self.cursor.next_rows(limits);
        chunk.rows.retain(|row| self.includes(row));
        chunk.text_bytes = chunk.rows.iter().map(|row| row.text.len() + 1).sum();
        chunk.decorations = chunk
            .rows
            .iter()
            .map(|row| {
                row.comparison.spans.len() + row.comparison.inline.as_ref().map_or(0, Vec::len) + 1
            })
            .sum();
        chunk
    }

    /// Resolve the selected row's display group without changing its raw edit identities.
    pub(crate) fn group(&self, index: usize) -> Option<&DisplayHunk> {
        self.cursor.group(index)
    }

    pub(crate) fn without_method_moves(
        mut self,
        before: Option<&HighlightedSource>,
        after: Option<&HighlightedSource>,
    ) -> Self {
        if let (Some(before), Some(after)) = (before, after) {
            self.cursor = self.cursor.without_method_moves(before, after);
        }
        self
    }

    pub(crate) fn with_context(
        mut self,
        syntax: [Option<HighlightedSource>; 2],
        compact: bool,
        selection: Option<Arc<crate::source_filter::EditSelection>>,
    ) -> Self {
        let admit = selection.as_ref().map(|edits| {
            let edits = Arc::clone(edits);
            let declaration = self.declaration;
            let comparison = self.comparison.clone();
            Arc::new(move |side: SourceSide, row: usize| {
                edits.admits(side, row)
                    && declaration.is_none_or(|owner| {
                        comparison.as_ref().is_some_and(|comparison| {
                            comparison.row_change(side == SourceSide::Old, row) == Some(owner)
                        })
                    })
            }) as Arc<dyn Fn(SourceSide, usize) -> bool + Send + Sync>
        });
        self.cursor =
            self.cursor
                .plan_context([syntax[0].as_ref(), syntax[1].as_ref()], compact, admit);
        self.selection = selection;
        self.full_syntax = syntax;
        self
    }

    /// Filter the original run as a unit. A hidden declaration is a boundary,
    /// even when a subset of the omitted lines could be displayed.
    pub(crate) fn gap_between(&self, upper: &DisplayRow, lower: &DisplayRow) -> Option<DisplayGap> {
        if self.unclassified.is_some() {
            return None;
        }
        let gap = self.cursor.gap_between(upper, lower)?;
        // Full can skip semantic analysis. Use its existing context captures to
        // distinguish an intervening declaration from a scope enclosing an edit.
        for (syntax, lines) in self
            .full_syntax
            .iter()
            .zip([gap.old_lines(), gap.new_lines()])
        {
            if let (Some(selection), Some(source)) = (&self.selection, syntax)
                && lines.clone().any(|row| {
                    source.source_row(row).is_some_and(|text| {
                        !selection.filters.content_visible(Some(source), row, text)
                    })
                })
            {
                return None;
            }
            if let Some(source) = syntax
                && source
                    .context_captures_intersecting_rows(lines.start, lines.end)
                    .any(|capture| {
                        capture.family == SyntaxFamily::Context
                            && capture.name.as_ref() == "scope"
                            && capture.range.start.row >= lines.start
                            && capture.range.end.row < lines.end
                    })
            {
                return None;
            }
        }
        if let Some(comparison) = &self.comparison {
            let change = self.declaration.map(|index| &comparison.change[index]);
            for (side, lines, owner) in [
                (
                    &comparison.before,
                    gap.old_lines(),
                    change.and_then(|change| change.before),
                ),
                (
                    &comparison.after,
                    gap.new_lines(),
                    change.and_then(|change| change.after),
                ),
            ] {
                if self.visibility == DiffVisibility::Public
                    && side
                        .public_rows
                        .get(lines.clone())
                        .is_some_and(|rows| rows.contains(&false))
                {
                    return None;
                }
                if (self.unclassified.is_some() || self.declaration.is_some())
                    && side
                        .row_owner
                        .get(lines)
                        .is_some_and(|rows| rows.iter().any(|&row| row != owner))
                {
                    return None;
                }
            }
        }
        Some(gap)
    }

    pub fn declaration(&self) -> Option<usize> {
        self.declaration
    }

    pub(crate) fn with_optional_line_context(
        mut self,
        compact: bool,
        syntax: [Option<HighlightedSource>; 2],
        selection: Option<Arc<crate::source_filter::EditSelection>>,
    ) -> Self {
        self.selection = selection;
        self.full_syntax = syntax;
        if compact {
            self.cursor = self.cursor.with_line_context();
        }
        self
    }

    fn includes(&self, row: &DisplayRow) -> bool {
        if let Some(selection) = &self.selection {
            if row.raw_id.is_some() {
                if !selection.includes(row) {
                    // Matched units may reflow an unchanged signature line onto
                    // a new raw row. Keep its context only for a surviving edit.
                    let Some(unit) = &row.comparison.structural else {
                        return false;
                    };
                    if unit.change != forge_diff::StructuralChange::Preserved
                        || !selection.intersects(&unit.old, &unit.new)
                        || !row.new_coordinate().is_some_and(|c| {
                            selection.filters.content_visible(
                                self.full_syntax[1].as_ref(),
                                c.line,
                                &row.text,
                            )
                        })
                    {
                        return false;
                    }
                }
            } else if !self.cursor.admits_context(row)
                || row
                    .new_coordinate()
                    .or(row.old_coordinate())
                    .is_none_or(|c| {
                        !selection.filters.content_visible(
                            self.full_syntax[usize::from(c.side == SourceSide::New)].as_ref(),
                            c.line,
                            &row.text,
                        )
                    })
            {
                return false;
            }
        }
        let Some(comparison) = &self.comparison else {
            return true;
        };
        if !comparison.visible_row(row, self.visibility) {
            return false;
        }
        if self.unclassified.is_some() || self.declaration.is_some() {
            if row.is_gap() {
                return false;
            }
            let old = row
                .old_coordinate()
                .and_then(|coordinate| comparison.row_change(true, coordinate.line));
            let new = row
                .new_coordinate()
                .and_then(|coordinate| comparison.row_change(false, coordinate.line));
            let owner = match (old, new) {
                (Some(old), Some(new)) if old != new => None,
                (Some(owner), _) | (_, Some(owner)) => Some(owner),
                _ => None,
            };
            if let Some(scope) = &self.unclassified {
                let hunk = match self.visibility {
                    DiffVisibility::All => &scope.all_hunk,
                    DiffVisibility::Public => &scope.public_hunk,
                };
                return owner.is_none()
                    && row.raw_id.is_some_and(|identity| hunk.contains(&identity));
            }
            if owner != self.declaration {
                return false;
            }
        }
        let Some([old, new]) = &self.extent else {
            return true;
        };
        row.is_gap()
            || row.old_coordinate().is_some_and(|coordinate| {
                old.as_ref()
                    .is_some_and(|extent| extent.contains(&coordinate.line))
            })
            || row.new_coordinate().is_some_and(|coordinate| {
                new.as_ref()
                    .is_some_and(|extent| extent.contains(&coordinate.line))
            })
    }
}

impl DeclarationSignature {
    /// Omit attached comment rows before computing heading layout or syntax spans.
    pub(crate) fn omit_leading_comments(&mut self, source: &HighlightedSource) {
        let count = self
            .text
            .lines()
            .enumerate()
            .take_while(|(offset, text)| {
                crate::source_filter::is_comment_row(source, self.origin.line + offset, text)
            })
            .count();
        if count > 0
            && let Some((start, _)) = self.text.match_indices('\n').nth(count - 1)
        {
            self.text.drain(..=start);
            self.origin.line += count;
            self.origin.byte_column = 0;
        }
    }

    /// Prepare one declaration heading from original signature bytes, including documentation.
    /// A body-only change receives Modified without altering the signature-change evidence.
    /// Invalid indices return InconsistentMetadata. No implementation body text is copied.
    pub(crate) fn new(comparison: &SourceComparison, index: usize) -> Result<Self, SourceError> {
        let change = comparison
            .change
            .get(index)
            .ok_or(SourceError::InconsistentMetadata)?;
        let (inventory, source, position) = if let Some(index) = change.after {
            (&comparison.after, comparison.source.new_side(), index)
        } else if let Some(index) = change.before {
            (&comparison.before, comparison.source.old(), index)
        } else {
            return Err(SourceError::InconsistentMetadata);
        };
        let declaration = &inventory.declaration[position];
        let token = declaration.signature_bytes.start;
        let line_start = source.text()[..token]
            .rfind('\n')
            .map_or(0, |column| column + 1);
        let start = if source.text()[line_start..token]
            .bytes()
            .all(|byte| matches!(byte, b' ' | b'\t'))
        {
            line_start
        } else {
            token
        };
        let mut text = source.text()[start..declaration.signature_bytes.end]
            .trim_end()
            .to_owned();
        if source.bytes().get(declaration.detail_bytes.start) == Some(&b'{') {
            text.push_str(" {");
        }
        let row_change = declaration_row_change(change);
        let field_comment_changed = declaration.role
            == forge_syntax::syntax::SourceDeclarationRole::Field
            && change.before.zip(change.after).is_some_and(|(old, new)| {
                let old = &comparison.before.declaration[old];
                let new = &comparison.after.declaration[new];
                comparison.source.old().text()[old.signature_bytes.clone()]
                    .lines()
                    .take(old.range_start_line - old.start_line)
                    .ne(
                        comparison.source.new_side().text()[new.signature_bytes.clone()]
                            .lines()
                            .take(new.range_start_line - new.start_line),
                    )
            });
        Ok(DeclarationSignature {
            initially_open: declaration.diff_fold_closed == Some(false) || field_comment_changed,
            field_comment_changed,
            source_identity: source.identity(),
            origin: SourceCoordinate {
                side: if change.after.is_some() {
                    SourceSide::New
                } else {
                    SourceSide::Old
                },
                line: declaration.start_line - 1,
                byte_column: start - line_start,
            },
            identity: inventory.identity[position].clone(),
            text,
            old_line: change
                .before
                .map(|index| comparison.before.declaration[index].line),
            new_line: change
                .after
                .map(|index| comparison.after.declaration[index].line),
            change: row_change,
        })
    }
}

/// Classify a declaration by side presence, including detail-only modifications.
pub(crate) fn declaration_row_change(change: &forge_diff::DeclarationChange) -> RowChange {
    match (change.before, change.after) {
        (None, Some(_)) => RowChange::Added,
        (Some(_), None) => RowChange::Removed,
        _ => RowChange::Modified,
    }
}

impl UnclassifiedScope {
    fn new(diff: &RawDiff, comparison: &SourceComparison) -> Self {
        let mut scope = Self {
            all_hunk: HashSet::new(),
            public_hunk: HashSet::new(),
        };
        for hunk in diff.hunks() {
            for (old_side, lines, inventory) in [
                (true, &hunk.old_lines, &comparison.before),
                (false, &hunk.new_lines, &comparison.after),
            ] {
                for line in lines.clone() {
                    if comparison.row_change(old_side, line).is_none() {
                        scope.all_hunk.insert(hunk.id);
                        if !comparison.classified
                            || inventory.public_rows.get(line).copied().unwrap_or(true)
                        {
                            scope.public_hunk.insert(hunk.id);
                        }
                    }
                }
            }
        }
        scope
    }
}
