//! Shared diff analysis, independent of repository and UI owners.

pub mod body;
pub mod comparison;
mod matching;
mod relationships;
mod single;
pub use single::{PreparedEdits, CountSource, count_changes};
pub mod source;
pub use raw::{compute_counts, RawDiff, RawHunk, RawHunkId, LineAnchor, LineCounts, PatchBody, PatchError};
pub use unified::{write_unified, write_file_header};
pub use extraction::Extraction;
pub use structural::{Change as StructuralChange, StructuralRow};
pub use display::{group_hunks, visible_groups, ChunkLimits, DisplayChunk, DisplayHunk, DisplayRow, DisplaySource, DisplayState, RowCoordinates, RowKind};
pub use intraline::{Replacement, IntralineResult, InlineRemoval, LineComparison, FallbackReason};
pub use declaration_change::{DeclarationPartition, DeclarationAlignment, DeclarationBoundary};
pub use semantic_view::{SourceComparison, DeclarationChange, SourceDeclarationNode, intersecting_edits};
pub use visibility::DiffVisibility;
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
