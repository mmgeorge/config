use std::{path::PathBuf, process::Command};

use serde::{Deserialize, Serialize};

use super::{Checkout, Layout, path_key, write};
use crate::{
    error::{Context, Result, ensure},
    reader::StatusReader,
    repository::RepositoryState,
    snapshot::{ChangeKind, PathState, WorktreeStamp, read_index_stamp},
    store::RepositoryStore,
    writer::{GitWriteAction, GitWriteService, fingerprint},
};

/// Request removal of one linked checkout selected in the worktree picker.
#[derive(Clone, Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Remove {
    /// Canonical parent of the shared bare store.
    pub root: PathBuf,
    /// Picker origin, which must survive removal.
    pub source: PathBuf,
    /// Registration and HEAD captured when the picker opened.
    pub checkout: Checkout,
    /// Digest of the changes the user agreed to discard.
    pub confirmation: Option<String>,
}

/// Report a completed removal or the changes that need explicit consent.
#[derive(Debug, Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
pub enum Removal {
    /// Git removed the linked checkout and kept the branch.
    Removed,
    /// The checkout still exists and has uncommitted changes.
    Confirm {
        /// Change descriptions and checkout-relative paths.
        changes: Vec<String>,
        /// Pass back only after the user confirms this list.
        confirmation: String,
    },
}

impl Remove {
    /// Inspect the selected checkout and reserve its files, index and shared refs before removal.
    pub async fn run(self, store: &RepositoryStore, writer: &GitWriteService) -> Result<Removal> {
        let path = self.checkout.path.clone();
        if self.confirmation.is_none() {
            let repository = store
                .open(path.clone())
                .await?
                .context("worktree disappeared")?;
            let request = self.clone();
            let preview = store
                .reads
                .submit(self.retained_bytes(), move |cancellation| {
                    request.inspect(&repository, &mut || cancellation.check())
                })?
                .finish()
                .await?;
            if let Some(preview) = preview {
                return Ok(preview);
            }
        }
        write(
            store,
            writer,
            &path,
            GitWriteAction::RemoveWorktree(Box::new(self)),
            || format!("remove worktree {}", path.display()),
        )
        .await?;
        Ok(Removal::Removed)
    }

    /// Account for the request while it waits for admission.
    pub(crate) fn retained_bytes(&self) -> usize {
        self.root.capacity()
            + self.source.capacity()
            + self.checkout.path.capacity()
            + self.checkout.commit.capacity()
            + self.checkout.branch.as_ref().map_or(0, String::capacity)
            + self.confirmation.as_ref().map_or(0, String::capacity)
    }

    /// Recheck consent under writer admission and run Git from outside the target.
    pub(crate) fn prepare(
        &self,
        repository: &RepositoryState,
        command: &mut Command,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<()> {
        let current = self.inspect(repository, check)?;
        command
            .arg("-C")
            .arg(&self.root)
            .args(["worktree", "remove"]);
        let expected = match &current {
            Some(Removal::Confirm { confirmation, .. }) => Some(confirmation),
            _ => None,
        };
        ensure!(
            self.confirmation.as_ref() == expected,
            "worktree changes differ from the preview, review them again"
        );
        if expected.is_some() {
            command.arg("--force");
        }
        command.arg("--").arg(&self.checkout.path);
        Ok(())
    }

    fn inspect(
        &self,
        repository: &RepositoryState,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<Option<Removal>> {
        check()?;
        let source = Layout::open(&self.source)?;
        source.validate_source(&self.root, &self.source)?;
        ensure!(
            !self.source.starts_with(&self.checkout.path),
            "cannot remove the current worktree"
        );
        let target = Layout::open_checkout(&self.checkout.path)?;
        target.validate_source(&self.root, &self.checkout.path)?;
        ensure!(
            target.identity == repository.identity,
            "worktree registration changed"
        );
        let checkouts = source.checkouts(Some(&self.checkout.path), check)?;
        ensure!(
            checkouts.as_slice() == std::slice::from_ref(&self.checkout),
            "worktree registration, branch or commit changed since selection"
        );
        // Git can remove nested checkout directories along with a dirty parent.
        let destination = path_key(&self.checkout.path);
        for registration in source.repository.worktrees()? {
            check()?;
            let registered = gix::path::normalize(registration.base()?.into(), &self.root)
                .context("invalid registered worktree path")?;
            let key = path_key(&registered);
            ensure!(
                key == destination || !key.starts_with(&destination),
                "cannot remove a worktree containing another checkout at {}",
                registered.display()
            );
        }

        let status = StatusReader::worktree_paths(&target.repository, check)?;
        if status.path.is_empty() {
            return Ok(None);
        }
        let mut changes = Vec::new();
        let mut digest = gix::hash::hasher(gix::hash::Kind::Sha256);
        digest.update(self.checkout.path.as_os_str().as_encoded_bytes());
        digest.update(self.checkout.commit.as_bytes());
        let index = read_index_stamp(&target.identity.index, check)?;
        for file in index.index.iter().chain(&index.shared) {
            digest.update(&file.checksum_tail);
        }
        for record in status.path {
            check()?;
            let path = record.path.display_label();
            match record.state {
                PathState::Untracked => changes.push(format!("Untracked  {path}")),
                PathState::Conflict { .. } => changes.push(format!("Conflict  {path}")),
                PathState::Ignored => continue,
                PathState::Tracked { index, .. } => {
                    digest.update(index.object.as_bytes());
                    digest.update(&index.mode.to_le_bytes());
                    if record.staged != ChangeKind::Unchanged {
                        changes.push(format!("Staged {:?}  {path}", record.staged));
                    }
                    if record.unstaged != ChangeKind::Unchanged {
                        changes.push(format!("Unstaged {:?}  {path}", record.unstaged));
                    }
                }
            }
            let (stamp, content) = fingerprint(repository, &record.path, check)?;
            digest.update(&record.path.raw().len().to_le_bytes());
            digest.update(record.path.raw());
            if let Some(content) = content {
                digest.update(b"file");
                digest.update(content.as_bytes());
            } else if let WorktreeStamp::Symlink { target, .. } = stamp {
                digest.update(b"link");
                digest.update(&target.as_os_str().len().to_le_bytes());
                digest.update(target.as_os_str().as_encoded_bytes());
            } else {
                digest.update(b"missing");
            }
        }
        ensure!(!changes.is_empty(), "cannot describe worktree changes");
        for change in &changes {
            digest.update(&change.len().to_le_bytes());
            digest.update(change.as_bytes());
        }
        Ok(Some(Removal::Confirm {
            changes,
            confirmation: digest.try_finalize()?.to_string(),
        }))
    }
}
