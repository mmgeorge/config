use crate::error::{Context, Result, ensure};
use forge_git::store::RepositoryStore;
use serde::{Deserialize, Serialize};
use std::path::PathBuf;

#[derive(Clone, Debug, Deserialize, Serialize)]
/// Pins repository identity and complete commit-message examples for one request.
pub struct BackgroundContext {
    /// Canonical worktree root, independent of the caller's subdirectory.
    pub workspace: String,
    /// Full symbolic branch reference, absent for detached HEAD.
    pub branch: Option<String>,
    /// Commit captured before collecting the diff.
    pub head: Option<String>,
    /// Up to ten complete commit messages, each prefixed by its object ID.
    pub history: String,
}

impl BackgroundContext {
    /// Read committed examples without creating a Harness or provider session.
    pub async fn read(store: &RepositoryStore, workspace: &str) -> Result<Self> {
        let repository = store
            .open(PathBuf::from(workspace))
            .await?
            .context("Background generation requires a Git worktree")?;
        let workspace = repository
            .identity
            .worktree_root
            .as_deref()
            .context("Background generation requires a Git worktree")?
            .to_string_lossy()
            .into_owned();
        store
            .read(repository, 0, move |local, cancellation| {
                let head = local.head().map_err(|error| {
                    forge_git::GitError::external("Read Background HEAD", error)
                })?;
                let branch = head
                    .referent_name()
                    .map(|name| {
                        String::from_utf8(name.as_bstr().to_vec()).map_err(|error| {
                            forge_git::GitError::external(
                                "Decode Background branch reference as UTF-8",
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
    pub async fn verify(&self, store: &RepositoryStore) -> Result<()> {
        let current = Self::read(store, &self.workspace).await?;
        ensure!(
            current.head == self.head && current.branch == self.branch,
            crate::HarnessError::ComparisonChanged
        );
        Ok(())
    }
}
