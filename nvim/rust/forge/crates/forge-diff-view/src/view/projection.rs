//! Page a captured comparison with file-relative display coordinates.
use forge_buffer::{ContractError, block::BufferBlock, identity::BlockId};

use crate::file_header::FileChange;
use crate::presentation::{DiffPresenter, HunkHeading};
use forge_diff::cache::{AnalysisBytes, AnalysisCache, AnalysisKey, MatcherKey};
use forge_diff::display::{
    DisplayCursor, DisplayHunk, DisplaySource, DisplayState, RowCoordinates,
};
use forge_diff::raw::compute_hunks;
use forge_syntax::source::SourcePair;

use super::{
    model::{FilePlacement, FileVersion, Membership, NodeRef, ViewStamp},
    source::{DiffContent, DiffFailure, Matching},
};
use forge_buffer::region::{BlockSpan, Boundary, RegionEdit, RegionLayout};
use forge_diff::display::ChunkLimits;

#[derive(Clone)]
pub struct PageRequest {
    pub view: ViewStamp,
    pub placement: FilePlacement,
    pub version: FileVersion,
    pub membership: Membership,
    pub node: NodeRef,
    pub loaded_rows: usize,
    pub layout: RegionLayout,
    pub limits: ChunkLimits,
}

#[derive(Clone)]
pub struct PreparedPage<S> {
    pub successor: S,
    pub edits: Vec<RegionEdit>,
    pub more: bool,
}

pub trait DiffProjection {
    type State;
    fn prepare(
        &self,
        content: &DiffContent,
        previous: Option<&Self::State>,
        request: &PageRequest,
    ) -> Result<PreparedPage<Self::State>, DiffFailure>;
}

/// Project a captured comparison into the gap immediately before the enclosing boundary.
pub struct CapturedComparison {
    pub end: Boundary,
}

impl DiffProjection for CapturedComparison {
    type State = ComparisonProjection;

    fn prepare(
        &self,
        content: &DiffContent,
        previous: Option<&Self::State>,
        request: &PageRequest,
    ) -> Result<PreparedPage<Self::State>, DiffFailure> {
        let DiffContent::Comparison(comparison) = content else {
            return Err(DiffFailure::InvalidEvidence("comparison expected".into()));
        };
        if !matches!(comparison.matching, Matching::Lines)
            || !matches!(request.membership, Membership::Whole)
        {
            return Err(DiffFailure::Denied(
                "captured comparison requires whole-file line matching".into(),
            ));
        }
        if request.version.file != request.placement.file {
            return Err(DiffFailure::Superseded);
        }
        let failure = |error: ContractError| DiffFailure::Projection(error.0.into());
        let id = BlockId(request.node.id.0.clone());
        let mut successor = if let Some(state) = previous {
            if state.identity != id
                || state.next_row != request.loaded_rows
                || state.offset != comparison.line_offset
                || state.source
                    != (
                        comparison.source.old.identity(),
                        comparison.source.new.identity(),
                    )
            {
                return Err(DiffFailure::Superseded);
            }
            state.clone()
        } else {
            if request.loaded_rows != 0 {
                return Err(DiffFailure::Superseded);
            }
            ComparisonProjection::new(id, comparison.source.clone(), comparison.line_offset)
                .map_err(failure)?
        };
        let mut edits = Vec::new();
        if let Some(insert) = successor.prepare(request.limits).map_err(failure)? {
            if successor.more() && successor.next_row == request.loaded_rows {
                return Err(DiffFailure::Projection(
                    "comparison page made no progress".into(),
                ));
            }
            edits.push(RegionEdit {
                replace: BlockSpan {
                    start: self.end.clone(),
                    end: self.end.clone(),
                },
                insert,
            });
        }
        Ok(PreparedPage {
            more: successor.more(),
            successor,
            edits,
        })
    }
}

/// The caller owns a private successor until it publishes the resulting edit.
pub trait PageCursor {
    type Page;
    fn prepare(
        &mut self,
        limits: forge_diff::display::ChunkLimits,
    ) -> Result<Self::Page, ContractError>;
}

/// First row requiring formatting after advancing an ordinary source comparison.
pub struct PreparedExtent {
    pub start: usize,
    pub more: bool,
}

impl PageCursor for crate::source_projection::SourceDiffProjection {
    type Page = PreparedExtent;

    fn prepare(
        &mut self,
        limits: forge_diff::display::ChunkLimits,
    ) -> Result<PreparedExtent, ContractError> {
        let start = self.append_start();
        self.demand(limits)?;
        Ok(PreparedExtent {
            start,
            more: self.more(),
        })
    }
}

/// Retain the matching result and formatting position across consecutive pages.
#[derive(Clone)]
pub struct ComparisonProjection {
    source: (
        forge_syntax::source::SourceIdentity,
        forge_syntax::source::SourceIdentity,
    ),
    counts: forge_diff::raw::LineCounts,
    cursor: DisplayCursor,
    presenter: DiffPresenter,
    offset: usize,
    identity: BlockId,
    next_row: usize,
    complete: bool,
}

impl ComparisonProjection {
    /// Published source rows, excluding headings.
    pub fn loaded_rows(&self) -> usize {
        self.next_row
    }

    /// Whether another page can be prepared.
    pub fn more(&self) -> bool {
        !self.complete
    }

    /// Compare two immutable excerpts which start at the same zero-based line.
    pub fn new(
        identity: BlockId,
        source: SourcePair,
        offset: usize,
    ) -> Result<Self, ContractError> {
        let lines = source
            .old
            .newline()
            .line_count
            .max(source.new.newline().line_count);
        offset
            .checked_add(lines)
            .ok_or(ContractError("source range overflow"))?;
        let key = AnalysisKey {
            old: source.old.identity(),
            new: source.new.identity(),
            matcher: MatcherKey::Lines,
        };
        let identities = (source.old.identity(), source.new.identity());
        let diff = compute_hunks(source);
        let mut cache = AnalysisCache::new(Default::default());
        let reservation = cache
            .reserve(AnalysisBytes {
                source: diff.retained_source_bytes(),
                result: diff.retained_result_bytes(),
            })
            .map_err(|_| ContractError("comparison accounting overflow"))?;
        let analysis = cache
            .insert(key, reservation, diff)
            .map_err(|_| ContractError("invalid captured analysis"))?;
        Ok(Self {
            source: identities,
            counts: analysis.line_counts(),
            cursor: DisplayCursor::new(analysis, 3).with_line_context(),
            presenter: DiffPresenter::new(Default::default()),
            offset,
            identity,
            next_row: 0,
            complete: false,
        })
    }

    /// Render counts over all changes independently of the loaded extent.
    pub fn heading(&self, path: &str) -> Result<BufferBlock, ContractError> {
        let counts = self.counts;
        let change = if counts.added == 0 && counts.deleted == 0 {
            FileChange::Unchanged
        } else {
            FileChange::Modified
        };
        self.presenter.file(
            self.identity.clone(),
            change,
            path,
            Some((counts.added, counts.deleted)),
        )
    }
}

impl PageCursor for ComparisonProjection {
    type Page = Option<Vec<BufferBlock>>;

    /// Emit only the new rows and each hunk heading at its first occurrence.
    fn prepare(
        &mut self,
        limits: forge_diff::display::ChunkLimits,
    ) -> Result<Option<Vec<BufferBlock>>, ContractError> {
        if self.complete {
            return Ok(None);
        }
        let mut cursor = self.cursor.clone();
        let mut presenter = self.presenter.clone();
        let mut chunk = cursor.next_rows(limits);
        let mut blocks = Vec::new();
        let mut position = self.next_row;
        for rows in chunk
            .rows
            .chunk_by_mut(|left, right| left.group_index == right.group_index)
        {
            let index = rows[0].group_index;
            let mut group = cursor
                .group(index)
                .ok_or(ContractError("missing display group"))?
                .clone();
            shift_group(&mut group, self.offset);
            if let Some(header) = presenter.begin_hunk(
                index,
                BlockId(format!("{}:hunk:{index}", self.identity.0)),
                &group,
                HunkHeading::Ranges,
            )? {
                blocks.push(header);
            }
            for row in rows.iter_mut() {
                shift_source(&mut row.source, self.offset);
            }
            blocks.push(presenter.rows(
                BlockId(format!("{}:rows:{position}", self.identity.0)),
                rows,
                &group,
                None,
                None,
            )?);
            position += rows.len();
        }
        self.complete = chunk.state == DisplayState::Complete;
        self.next_row = position;
        self.cursor = cursor;
        self.presenter = presenter;
        Ok(Some(blocks))
    }
}

/// Translate both range boundaries, including a zero-length side.
fn shift_group(group: &mut DisplayHunk, offset: usize) {
    for range in [&mut group.old_lines, &mut group.new_lines] {
        range.start += offset;
        range.end += offset;
    }
}

/// Translate the displayed coordinates without moving the matching cursor.
fn shift_source(source: &mut DisplaySource, offset: usize) {
    match source {
        DisplaySource::Diff(RowCoordinates::Added { new_line }) => *new_line += offset,
        DisplaySource::Diff(RowCoordinates::Removed { old_line }) => *old_line += offset,
        DisplaySource::Diff(RowCoordinates::Context { old_line, new_line }) => {
            *old_line += offset;
            *new_line += offset;
        }
        DisplaySource::Context(coordinate) => coordinate.line += offset,
        DisplaySource::Gap => {}
    }
}
