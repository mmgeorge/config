//! Row metadata shared by patch serializers and views.
use std::{collections::BTreeSet, ops::Range};
use crate::{LineComparison, RawDiff, RawHunkId};
use forge_syntax::source::{SourceCoordinate, SourceSide};

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct DisplayHunk {
    /// Added and removed lines across the grouped raw edits, excluding context.
    pub counts: (u64, u64),
    pub raw_ids: Vec<RawHunkId>,
    pub old_lines: Range<usize>,
    pub new_lines: Range<usize>,
    pub raw_range: Range<usize>,
}

impl DisplayHunk {
    /// Describes caller-supplied context without associating executable raw edits.
    pub fn context(old_lines: Range<usize>, new_lines: Range<usize>) -> Self {
        Self {
            raw_ids: Vec::new(),
            counts: (0, 0),
            old_lines,
            new_lines,
            raw_range: 0..0,
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum RowKind {
    Context,
    Removed,
    Added,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
/// Coordinates carry the source lines required by each change kind.
pub enum RowCoordinates {
    Added { new_line: usize },
    Removed { old_line: usize },
    Context { old_line: usize, new_line: usize },
}

impl RowCoordinates {
    pub fn kind(self) -> RowKind {
        match self {
            Self::Added { .. } => RowKind::Added,
            Self::Removed { .. } => RowKind::Removed,
            Self::Context { .. } => RowKind::Context,
        }
    }

    pub fn old_line(self) -> Option<usize> {
        match self {
            Self::Added { .. } => None,
            Self::Removed { old_line } | Self::Context { old_line, .. } => Some(old_line),
        }
    }

    pub fn new_line(self) -> Option<usize> {
        match self {
            Self::Removed { .. } => None,
            Self::Added { new_line } | Self::Context { new_line, .. } => Some(new_line),
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
/// Distinguishes paired diff rows, unchanged context from one source, and omission markers.
pub enum DisplaySource {
    Diff(RowCoordinates),
    Context(SourceCoordinate),
    Gap,
}

/// Text excludes diff gutters and source line terminators. Coordinates remain source-relative.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct DisplayRow {
    pub group_index: usize,
    pub text: forge_syntax::source::SourceText,
    pub source: DisplaySource,
    pub raw_id: Option<RawHunkId>,
    /// Correspondence and spans for this row, independent of raw edit identity.
    pub comparison: LineComparison,
}

impl DisplayRow {
    pub fn kind(&self) -> RowKind {
        match self.source {
            DisplaySource::Diff(coordinates) => coordinates.kind(),
            DisplaySource::Context(_) | DisplaySource::Gap => RowKind::Context,
        }
    }

    pub fn old_coordinate(&self) -> Option<SourceCoordinate> {
        match self.source {
            DisplaySource::Diff(coordinates) => coordinates
                .old_line()
                .or_else(|| {
                    self.comparison
                        .inline
                        .as_ref()
                        .and(self.comparison.counterpart)
                })
                .map(|line| SourceCoordinate {
                    side: SourceSide::Old,
                    line,
                    byte_column: 0,
                }),
            DisplaySource::Context(coordinate) if coordinate.side == SourceSide::Old => {
                Some(coordinate)
            }
            DisplaySource::Context(_) | DisplaySource::Gap => None,
        }
    }

    pub fn new_coordinate(&self) -> Option<SourceCoordinate> {
        match self.source {
            DisplaySource::Diff(coordinates) => {
                coordinates.new_line().map(|line| SourceCoordinate {
                    side: SourceSide::New,
                    line,
                    byte_column: 0,
                })
            }
            DisplaySource::Context(coordinate) if coordinate.side == SourceSide::New => {
                Some(coordinate)
            }
            DisplaySource::Context(_) | DisplaySource::Gap => None,
        }
    }

    /// Identifies an omission marker without source, navigation, or edit coordinates.
    pub fn is_gap(&self) -> bool {
        matches!(self.source, DisplaySource::Gap)
    }
}

#[derive(Clone, Copy, Debug)]
pub struct ChunkLimits {
    pub rows: usize,
    pub text_bytes: usize,
    pub decorations: usize,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum DisplayState {
    More,
    Complete,
}

#[derive(Debug)]
pub struct DisplayChunk {
    pub rows: Vec<DisplayRow>,
    pub text_bytes: usize,
    pub decorations: usize,
    pub state: DisplayState,
}
impl ChunkLimits {
    /// Largest source page a consumer can request in one delivery.
    pub const MAX: Self = Self {
        rows: 2048,
        text_bytes: 2 * 1024 * 1024,
        decorations: 131_072,
    };
}

impl Default for ChunkLimits {
    fn default() -> Self {
        Self {
            rows: 256,
            text_bytes: 128 * 1024,
            decorations: 8192,
        }
    }
}

/// Merges touching context windows without changing the contributing raw identities.
pub fn group_hunks(diff: &RawDiff, context: usize) -> Vec<DisplayHunk> {
    visible_groups(diff, context, &BTreeSet::new())
}

pub fn visible_groups(diff: &RawDiff, context: usize, hidden: &BTreeSet<usize>) -> Vec<DisplayHunk> {
    let mut group: Vec<DisplayHunk> = Vec::new();
    for (index, hunk) in diff.hunks().iter().enumerate() {
        if hidden.contains(&index) {
            continue;
        }
        let old_lines = hunk.old_lines.start.saturating_sub(context)
            ..hunk
                .old_lines
                .end
                .saturating_add(context)
                .min(diff.source().old().newline().line_count);
        let new_lines = hunk.new_lines.start.saturating_sub(context)
            ..hunk
                .new_lines
                .end
                .saturating_add(context)
                .min(diff.source().new_side().newline().line_count);
        if let Some(previous) = group.last_mut()
            && previous.raw_range.end == index
            && old_lines.start <= previous.old_lines.end
            && new_lines.start <= previous.new_lines.end
        {
            previous.old_lines.end = previous.old_lines.end.max(old_lines.end);
            previous.new_lines.end = previous.new_lines.end.max(new_lines.end);
            previous.raw_range.end = index + 1;
            previous.counts.0 += hunk.new_lines.len() as u64;
            previous.counts.1 += hunk.old_lines.len() as u64;
            previous.raw_ids.push(hunk.id);
        } else {
            group.push(DisplayHunk {
                counts: (hunk.new_lines.len() as u64, hunk.old_lines.len() as u64),
                raw_ids: vec![hunk.id],
                old_lines,
                new_lines,
                raw_range: index..index + 1,
            });
        }
    }
    group
}
