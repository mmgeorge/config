//! Read the commit a generated message builds on.

use crate::error::{Context, Result, ensure};
use forge_git::store::RepositoryStore;
use std::path::PathBuf;

/// The commit a message builds on, with recent messages as style examples.
pub(super) struct CommitHead {
    /// Canonical worktree root, independent of the caller's subdirectory.
    workspace: String,
    /// Full symbolic branch reference, absent for detached HEAD.
    pub(super) branch: Option<String>,
    /// Commit captured before collecting the diff.
    pub(super) head: Option<String>,
    /// Up to ten complete commit messages, each prefixed by its object ID.
    pub(super) history: String,
}

impl CommitHead {
    /// Read committed examples without creating a Harness or provider session.
    pub(super) async fn read(store: &RepositoryStore, workspace: &str) -> Result<Self> {
        let repository = store
            .open(PathBuf::from(workspace))
            .await?
            .context("commit message generation requires a Git worktree")?;
        let workspace = repository
            .identity
            .worktree_root
            .as_deref()
            .context("commit message generation requires a Git worktree")?
            .to_string_lossy()
            .into_owned();
        store
            .read(repository, move |local, cancellation| {
                let head = local.head().map_err(|error| {
                    forge_git::GitError::external("read commit message HEAD", error)
                })?;
                let branch = head
                    .referent_name()
                    .map(|name| {
                        String::from_utf8(name.as_bstr().to_vec()).map_err(|error| {
                            forge_git::GitError::external(
                                "decode commit message branch reference as UTF-8",
                                error,
                            )
                        })
                    })
                    .transpose()?;
                let object = head.id().map(|object| object.detach());
                let mut history = String::new();
                if let Some(object) = object {
                    for commit in forge_git::history::recent(&local, object, 10, &mut || {
                        cancellation.check()
                    })? {
                        history.push_str(&format!("Commit {}\n{}\n\n", commit.id, commit.message));
                    }
                }
                Ok(Self {
                    workspace,
                    branch,
                    head: object.map(|object| object.to_string()),
                    history,
                })
            })
            .await
            .map(|read| read.value)
            .map_err(crate::HarnessError::from)
    }

    /// Reject a changed HEAD rather than pairing history with another revision's diff.
    pub(super) async fn verify(&self, store: &RepositoryStore) -> Result<()> {
        let current = Self::read(store, &self.workspace).await?;
        ensure!(
            current.head == self.head && current.branch == self.branch,
            crate::HarnessError::ComparisonChanged
        );
        Ok(())
    }
}
