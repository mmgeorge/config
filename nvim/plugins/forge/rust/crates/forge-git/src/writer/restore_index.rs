use crate::{
    RepositoryPath,
    content::{SavedContent, saved_content},
    error::{Context, Result, bail, ensure},
    repository::RepositoryState,
    revision::comparison::{checkout_identity, worktree_base},
    snapshot::ObjectState,
};
use forge_diff::edit::EditSelection;
use forge_syntax::source::{Representation, SourceIdentity};
use gix::{
    bstr::ByteSlice,
    index::entry::{Flags, Mode, Stage},
};

/// Scope of a reverse edit against the saved working file.
#[derive(Clone, Debug)]
pub enum RestoreIndexChange {
    Whole,
    Text(Box<EditSelection>),
}

/// Capture the base and saved file versions before requesting confirmation.
#[derive(Clone, Debug)]
pub struct RestoreIndexPath {
    pub path: RepositoryPath,
    pub base: ObjectState,
    pub working: ObjectState,
    pub change: RestoreIndexChange,
}

/// Restore a branch-review selection without publishing a change to the user's index.
#[derive(Clone, Debug)]
pub struct RestoreBranchIndex {
    pub reference: String,
    pub base: gix::ObjectId,
    pub checkout: String,
    pub paths: Vec<RestoreIndexPath>,
}

impl RestoreBranchIndex {
    pub(super) fn paths(&self) -> impl Iterator<Item = &RepositoryPath> {
        self.paths.iter().map(|target| &target.path)
    }

    pub(super) fn retained_bytes(&self) -> usize {
        self.reference.capacity()
            + self.checkout.capacity()
            + self.paths.capacity() * std::mem::size_of::<RestoreIndexPath>()
            + self
                .paths
                .iter()
                .map(|target| match &target.change {
                    RestoreIndexChange::Whole => 0,
                    RestoreIndexChange::Text(edit) => edit.retained_bytes(),
                })
                .sum::<usize>()
    }

    fn validate_scope(&self, local: &gix::Repository) -> Result<()> {
        ensure!(
            checkout_identity(local)? == self.checkout,
            "checkout changed, refresh branch review"
        );
        ensure!(
            worktree_base(local, &self.reference)? == self.base,
            "base changed, refresh branch review"
        );
        Ok(())
    }
}

pub(super) fn run(
    repository: &RepositoryState,
    action: &RestoreBranchIndex,
    verify: impl Fn(&mut gix::Repository, &mut dyn FnMut() -> Result<()>) -> Result<()>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    let mut local = repository.local_repository()?;
    action.validate_scope(&local)?;
    let index = local.index_or_empty()?;
    let objects = repository.local_repository()?;
    let mut before = objects.empty_tree().edit()?;
    let mut after = objects.empty_tree().edit()?;
    for target in &action.paths {
        let path = target.path.raw().as_bstr();
        if let Some(range) = index.entry_range(path) {
            let entry = index.entry(range.start);
            ensure!(
                range.len() == 1
                    && entry.stage() == Stage::Unconflicted
                    && !entry
                        .flags
                        .intersects(Flags::SKIP_WORKTREE | Flags::ASSUME_VALID),
                "cannot restore a conflicted or hidden working file"
            );
        }
        let saved = match saved_content(&mut local, &repository.identity, &target.path, check)? {
            SavedContent::Bytes(bytes, _, _) => Some(bytes),
            SavedContent::Missing => None,
            SavedContent::Unavailable(reason) => {
                bail!("cannot restore unavailable working file: {reason:?}")
            }
        };
        let root = repository
            .identity
            .worktree_root
            .as_deref()
            .context("missing worktree")?;
        let absolute = crate::validate_path(root, &target.path)?;
        let mode = if saved.is_some() {
            let metadata = std::fs::symlink_metadata(absolute)?;
            if metadata.is_symlink() {
                Mode::SYMLINK.bits()
            } else {
                ensure!(metadata.is_file(), "not a regular working file");
                let mode = target.working.mode;
                #[cfg(unix)]
                let mode = if local.config_snapshot().boolean("core.filemode") != Some(false) {
                    use std::os::unix::fs::PermissionsExt;
                    if metadata.permissions().mode() & 0o100 != 0 {
                        Mode::FILE_EXECUTABLE.bits()
                    } else {
                        Mode::FILE.bits()
                    }
                } else {
                    mode
                };
                mode
            }
        } else {
            0
        };
        ensure!(
            mode == target.working.mode,
            "working file changed, refresh branch review"
        );
        if let Some(bytes) = &saved {
            ensure!(
                gix::objs::compute_hash(local.object_hash(), gix::objs::Kind::Blob, bytes)?
                    == target.working.object,
                "working file changed, refresh branch review"
            );
            let blob = local.write_blob(bytes)?.detach();
            before.upsert(
                path,
                gix::objs::tree::EntryMode::try_from(mode)
                    .map_err(|_| crate::error::rejected!("unsupported working mode"))?
                    .kind(),
                blob,
            )?;
        }
        let next = match &target.change {
            RestoreIndexChange::Whole => target.base.clone(),
            RestoreIndexChange::Text(edit) => {
                ensure!(
                    edit.before().identity()
                        == SourceIdentity::from_bytes(
                            saved.as_deref().unwrap_or_default(),
                            Representation::GitCanonical
                        ),
                    "working file changed, refresh branch review"
                );
                let result = edit.apply()?;
                if result.after().bytes().is_empty() && target.base.mode == 0 {
                    target.base.clone()
                } else {
                    ObjectState {
                        mode: if mode == 0 { target.base.mode } else { mode },
                        object: local.write_blob(result.after().bytes())?.detach(),
                    }
                }
            }
        };
        if next.mode != 0 {
            after.upsert(
                path,
                gix::objs::tree::EntryMode::try_from(next.mode)
                    .map_err(|_| crate::error::rejected!("unsupported restored mode"))?
                    .kind(),
                next.object,
            )?;
        }
    }
    let before = before.write()?.detach().to_string();
    let after = after.write()?.detach().to_string();
    let scratch = tempfile::tempdir()?;
    let checkout = |args: &[&str], check: &mut dyn FnMut() -> Result<()>| -> Result<()> {
        let mut command = super::git_command(repository)?;
        let mut hooks = std::ffi::OsString::from("core.hooksPath=");
        hooks.push(scratch.path().join("no-hooks"));
        command
            .env("GIT_INDEX_FILE", scratch.path().join("index"))
            .arg("-c")
            .arg(hooks)
            .args([
                "-c",
                "core.splitIndex=false",
                "-c",
                "core.sparseCheckout=false",
            ])
            .args(args);
        let output = crate::command::read_command(
            &mut command,
            crate::command::CommandLimits {
                stderr_bytes: 4096,
                timeout: std::time::Duration::from_secs(30),
            },
            check,
        )?;
        ensure!(
            output.status.success(),
            "Git {} failed: {}{}",
            args[0],
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        Ok(())
    };
    checkout(&["read-tree", &before], check)?;
    checkout(&["update-index", "--refresh"], check)?;
    verify(&mut local, check)?;
    action.validate_scope(&local)?;
    checkout(&["read-tree", "-m", "-u", &before, &after], &mut || Ok(()))
}
