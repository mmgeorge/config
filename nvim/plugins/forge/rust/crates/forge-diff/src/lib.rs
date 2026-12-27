//! Shared diff analysis, independent of repository and UI owners.

pub mod body;
pub mod comparison;
mod matching;
mod relationships;
pub mod source;
pub use {
  declaration_change::{DeclarationAlignment, DeclarationBoundary, DeclarationPartition},
  display::{
    ChunkLimits, DisplayChunk, DisplayHunk, DisplayRow, DisplaySource, DisplayState,
    RowCoordinates, RowKind, group_hunks, visible_groups,
  },
  extraction::Extraction,
  intraline::{FallbackReason, InlineRemoval, IntralineResult, LineComparison},
  raw::{LineAnchor, LineCounts, PatchError, RawDiff, RawHunk, RawHunkId, compute_counts},
  semantic_view::{DeclarationChange, SourceComparison, SourceDeclarationNode, intersecting_edits},
  structural::{Change as StructuralChange, StructuralRow},
  unified::{write_file_header, write_unified},
  visibility::DiffVisibility,
};
pub mod cache;
mod declaration_change;
mod display;
pub mod edit;
pub mod engine;
mod extraction;
mod intraline;
pub mod line_mapping;
mod line_matching;
pub mod patch;
mod raw;
mod rename;
pub mod saved_source;
mod semantic_view;
mod structural;
mod unified;
mod visibility;

/// Cache fixtures for tests that exercise retained comparisons.
#[cfg(feature = "test-fixtures")]
pub mod test_support;
