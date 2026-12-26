//! Fixtures shared by Forge test targets.

pub mod protocol;
pub mod replica;

#[path = "workspace/git.rs"]
mod git;
pub use git::git_repository;
