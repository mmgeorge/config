//! Shared diff analysis, independent of repository and UI owners.

pub mod body;
pub mod cache;
pub mod declaration_change;
pub mod display;
pub mod edit;
pub mod engine;
pub mod extraction;
pub mod intraline;
pub mod line_mapping;
pub mod line_matching;
pub mod patch;
pub mod raw;
pub mod rename;
pub mod saved_source;
pub mod semantic_view;
pub mod structural;
pub mod unified;
pub mod visibility;

/// Cache fixtures for tests that exercise retained comparisons.
#[cfg(feature = "test-fixtures")]
pub mod test_support;
