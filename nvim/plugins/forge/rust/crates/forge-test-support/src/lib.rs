//! Fixtures shared by Forge test targets.

pub mod protocol;

#[path = "workspace/git.rs"]
mod git;
pub use git::git_repository;

/// Capture diagnostic fields for redaction assertions.
pub mod diagnostics;
