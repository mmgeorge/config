pub mod checkpoint;
pub mod config_location;
pub mod content;
pub mod history;
pub mod identity;
pub mod mutation;
pub mod read_pool;
pub mod reader;
pub mod repository;
pub mod revision;
pub mod snapshot;
pub mod stash;
pub mod store;
/// Linked checkouts beside a shared bare Git store.
pub mod worktree;
pub mod write_queue;
pub mod writer;

pub use identity::RepositoryIdentity;
pub use identity::RepositoryPath;
pub use identity::WorktreeId;
pub use identity::discover_identity;
pub use identity::resolve_argument;
pub use identity::validate_path;
pub mod command;

#[cfg(test)]
extern crate self as forge_git;
/// In-process fixture repositories for tests. Other crates enable the `test-fixtures` feature in
/// their dev-dependencies instead of launching `git` to prepare repositories.
#[cfg(any(test, feature = "test-fixtures"))]
pub mod test_support;

pub mod error;
pub use error::GitError;
