use forge_diff::{
    edit::{EditDirection, EditSelection},
    raw::compute_hunks,
};
use forge_syntax::source::{Representation, SourceIdentity, SourcePair};
use gix::{
    bstr::ByteSlice,
    index::entry::{Flags, Mode, Stage},
    lock,
};

use crate::{
    RepositoryPath,
    content::{
        ContentRequest, ContentResult, ContentSource, WorktreeConversion, acquire_with_identity,
    },
    error::{Context, Result, bail, ensure},
    repository::RepositoryState,
    revision::comparison::checkout_identity,
    snapshot::ObjectState,
    validate_path,
};

/// A checked reverse edit from the published base-to-index comparison.
#[derive(Clone, Debug)]
pub enum RestoreIndexChange {
    /// Replace the index entry with the captured base entry, including absence and mode.
    Whole,
    /// Apply exact selected changes without replacing the index mode.
    Text(Box<EditSelection>),
}

/// A literal path and its captured comparison endpoints.
#[derive(Clone, Debug)]
pub struct RestoreIndexPath {
    /// Repository-relative path without pathspec interpretation.
    pub path: RepositoryPath,
    /// Base state, using a null object for an absent entry.
    pub base: ObjectState,
    /// Stage-zero index state, using a null object for an absent entry.
    pub index: ObjectState,
    /// Scope of the index replacement.
    pub change: RestoreIndexChange,
}

/// Restore selected branch-review changes in the index and worktree without changing HEAD.
#[derive(Clone, Debug)]
pub struct RestoreBranchIndex {
    /// Original comparison revision expression, re-resolved before publishing the index.
    pub reference: String,
    /// Commit the comparison resolved to when the user chose the selection.
    pub base: gix::ObjectId,
    /// Checked-out ref or detached commit captured by branch review.
    pub checkout: String,
    /// Mutually distinct paths in the atomic replacement.
    pub paths: Vec<RestoreIndexPath>,
}

impl RestoreBranchIndex {
    /// Iterate over the paths held by the writer reservation.
    pub(super) fn paths(&self) -> impl Iterator<Item = &RepositoryPath> {
        self.paths.iter().map(|target| &target.path)
    }

    /// Account for edit inputs retained until settlement.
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
        let revision = format!("{}^{{commit}}", self.reference);
        ensure!(
            local.rev_parse_single(revision.as_str())?.detach() == self.base,
            "base changed, refresh branch review"
        );
        Ok(())
    }
}

struct Replacement {
    index: Option<ObjectState>,
    original_worktree: Option<ObjectState>,
    worktree: Option<ObjectState>,
}

impl Replacement {
    fn matching(target: &RestoreIndexPath) -> Self {
        let base = (!target.base.object.is_null()).then(|| target.base.clone());
        Self {
            index: base.clone(),
            original_worktree: (!target.index.object.is_null()).then(|| target.index.clone()),
            worktree: base,
        }
    }
}

/// Publish all selected paths while excluding concurrent Git index writers.
pub(super) fn run(
    repository: &RepositoryState,
    action: &RestoreBranchIndex,
    verify: impl Fn(&mut gix::Repository, &mut dyn FnMut() -> Result<()>) -> Result<()>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    let mut local = repository.local_repository()?;
    let path = &repository.identity.index;
    let mut lock = lock::File::acquire_to_update_resource(
        path.clone(),
        lock::acquire::Fail::Immediately,
        path.parent().map(ToOwned::to_owned),
    )?;
    action.validate_scope(&local)?;

    // Load the real index only after acquiring Git's lock, so the final rename cannot overwrite
    // a concurrent update to unrelated entries.
    let mut index = if path.exists() {
        local.open_index()?
    } else {
        gix::index::File::from_state(gix::index::State::new(local.object_hash()), path)
    };
    ensure!(
        !index.is_sparse()
            && index.link().is_none()
            && !local
                .config_snapshot()
                .boolean("core.splitIndex")
                .unwrap_or(false),
        "branch restore does not support sparse or split indexes"
    );
    let preserve_resolutions = index.resolve_undo().is_some();
    let objects = repository.local_repository()?;
    let mut before = objects.empty_tree().edit()?;
    let mut after = objects.empty_tree().edit()?;
    for target in &action.paths {
        check()?;
        let replacement = replace_path(&mut local, repository, &mut index, target, check)?;
        for (tree, state) in [
            (&mut before, replacement.original_worktree),
            (&mut after, replacement.worktree),
        ] {
            if let Some(state) = state {
                let mode = gix::objs::tree::EntryMode::try_from(state.mode)
                    .map_err(|mode| crate::error::rejected!("unsupported file mode {mode:o}"))?;
                tree.upsert(target.path.raw().as_bstr(), mode.kind(), state.object)?;
            }
        }
    }
    if preserve_resolutions {
        write_with_resolutions(repository, &index, action, &mut lock, check)?;
    } else {
        index.remove_tree();
        index
            .write_to(&mut lock, Default::default())
            .map_err(|error| crate::GitError::external("serialize restored index", error))?;
    }

    // A private index lets Git check out the rebased working files with their native filters
    // and modes, without staging any of the user's unrelated working-file edits.
    let before = before.write()?.detach().to_string();
    let after = after.write()?.detach().to_string();
    let scratch = tempfile::tempdir()?;
    let private_index = scratch.path().join("index");
    let checkout = |args: &[&str], check: &mut dyn FnMut() -> Result<()>| -> Result<()> {
        let mut command = super::git_command(repository)?;
        let mut hooks = std::ffi::OsString::from("core.hooksPath=");
        hooks.push(scratch.path().join("no-hooks"));
        command
            .env("GIT_INDEX_FILE", &private_index)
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
    // Finish both publications once mutation starts, even if the request is cancelled.
    checkout(&["read-tree", "-m", "-u", &before, &after], &mut || Ok(()))?;
    if let Err(error) = lock.commit() {
        checkout(&["read-tree", "-m", "-u", &after, &before], &mut || Ok(()))
            .with_context(|| format!("index publication failed ({error}), reverting working files failed"))?;
        return Err(error.into());
    }
    Ok(())
}

// Git preserves the resolve-undo extension when updating stage-zero entries. Let it
// edit a private copy so cancellation or failed verification cannot publish the update.
fn write_with_resolutions(
    repository: &RepositoryState,
    updated: &gix::index::File,
    action: &RestoreBranchIndex,
    output: &mut impl std::io::Write,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    use std::io::Write;
    let scratch = tempfile::tempdir()?;
    let copy = scratch.path().join("index");
    std::fs::copy(&repository.identity.index, &copy)?;
    let mut input = Vec::new();
    for target in &action.paths {
        let path = target.path.raw().as_bstr();
        let (mode, id) = updated.entry_range(path).map_or_else(
            || (0, gix::ObjectId::null(repository.object_hash())),
            |range| {
                let entry = updated.entry(range.start);
                (entry.mode.bits(), entry.id)
            },
        );
        write!(input, "{mode:o} {id}\t")?;
        input.extend_from_slice(target.path.raw());
        input.push(0);
    }
    let mut command = super::git_command(repository)?;
    let mut hooks = std::ffi::OsString::from("core.hooksPath=");
    hooks.push(scratch.path().join("no-hooks"));
    command
        .env("GIT_INDEX_FILE", &copy)
        .arg("-c")
        .arg(hooks)
        .args(["update-index", "-z", "--index-info"]);
    let result = crate::command::write_command(
        &mut command,
        crate::command::CommandLimits {
            stderr_bytes: 4096,
            timeout: std::time::Duration::from_secs(30),
        },
        &input,
        check,
    )?;
    ensure!(
        result.status.success(),
        "update branch index: {}",
        String::from_utf8_lossy(&result.stderr)
    );
    std::io::copy(&mut std::fs::File::open(copy)?, output)?;
    Ok(())
}

fn replace_path(
    local: &mut gix::Repository,
    repository: &RepositoryState,
    index: &mut gix::index::File,
    target: &RestoreIndexPath,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Replacement> {
    let path = target.path.raw().as_bstr();
    let old_range = index.entry_range(path);
    if let Some(range) = &old_range {
        ensure!(
            range.len() == 1
                && index.entry(range.start).stage() == Stage::Unconflicted
                && !index
                    .entry(range.start)
                    .flags
                    .intersects(Flags::INTENT_TO_ADD | Flags::SKIP_WORKTREE | Flags::ASSUME_VALID),
            "branch restore requires an ordinary stage-zero index entry"
        );
        let entry = index.entry(range.start);
        ensure!(
            entry.id == target.index.object && entry.mode.bits() == target.index.mode,
            "selected index entry changed, refresh branch review"
        );
    } else {
        ensure!(
            target.index.object.is_null(),
            "selected index entry disappeared, refresh branch review"
        );
    }
    let replacement = replacement(local, repository, target, check)?;
    if let Some(range) = old_range {
        index.remove_entry_at_index(range.start);
    }
    if let Some(replacement) = &replacement.index {
        // Adding a file cannot silently replace an unrelated indexed directory or ancestor.
        ensure!(
            !index.path_is_directory(path)
                && !target.path.raw().iter().enumerate().any(|(offset, byte)| {
                    *byte == b'/'
                        && index
                            .entry_range(target.path.raw()[..offset].as_bstr())
                            .is_some()
                }),
            "restored path conflicts with another index entry"
        );
        let mode = Mode::from_bits(replacement.mode).context("invalid restored index mode")?;
        index.dangerously_push_entry(
            Default::default(),
            replacement.object,
            Flags::empty(),
            mode,
            path,
        );
        index.sort_entries();
    }
    Ok(replacement)
}

fn replacement(
    local: &mut gix::Repository,
    repository: &RepositoryState,
    target: &RestoreIndexPath,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Replacement> {
    let present = !target.index.object.is_null();
    let root = repository
        .identity
        .worktree_root
        .as_deref()
        .context("missing worktree")?;
    let absolute = validate_path(root, &target.path)?;
    let metadata = match std::fs::symlink_metadata(absolute) {
        Ok(metadata) => Some(metadata),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => None,
        Err(error) => return Err(error.into()),
    };
    ensure!(
        metadata
            .as_ref()
            .map(|metadata| worktree_mode(local, metadata, target.index.mode))
            == present.then_some(target.index.mode),
        "unstaged file presence or mode conflicts with the selected branch change"
    );
    if !present && matches!(target.change, RestoreIndexChange::Whole) {
        return Ok(Replacement::matching(target));
    }

    let mut identity = None;
    let content = acquire_with_identity(
        local,
        repository,
        ContentRequest {
            source: ContentSource::Worktree {
                path: target.path.clone(),
                conversion: WorktreeConversion::GitCanonical,
            },
            expected: None,
        },
        Some(&mut identity),
        check,
    )?;
    match &target.change {
        RestoreIndexChange::Whole => {
            if let ContentResult::Failed(error) = content {
                return Err(error);
            }
            let blob = local.find_blob(target.index.object)?;
            let indexed = SourceIdentity::from_bytes(&blob.data, Representation::GitCanonical);
            ensure!(
                identity == Some(indexed),
                "unstaged changes overlap the selected branch file"
            );
            Ok(Replacement::matching(target))
        }
        RestoreIndexChange::Text(edit) => {
            let worktree = match content {
                ContentResult::Ready(content) => content.source,
                ContentResult::Missing if !present => edit.before().clone(),
                ContentResult::Failed(error) => return Err(error),
                _ => bail!("cannot verify unstaged text for the selected branch change"),
            };
            let indexed = if present {
                local.find_blob(target.index.object)?.data.clone()
            } else {
                Vec::new()
            };
            ensure!(
                edit.before().identity()
                    == SourceIdentity::from_bytes(&indexed, Representation::GitCanonical),
                "selected text does not match the captured index entry"
            );
            let diff = compute_hunks(SourcePair {
                old: edit.before().clone(),
                new: worktree.clone(),
            });
            let hunks = diff.hunks().iter().map(|hunk| hunk.id).collect::<Vec<_>>();
            let unstaged = EditSelection::capture(&diff, &hunks, EditDirection::Forward)?;
            ensure!(
                !edit.overlaps(&unstaged)?,
                "unstaged changes overlap the selected branch change"
            );
            let applied = edit.apply()?;
            if target.base.object.is_null() && applied.after().bytes().is_empty() {
                ensure!(
                    unstaged.is_empty(),
                    "unstaged changes overlap removal of the selected branch file"
                );
                return Ok(Replacement::matching(target));
            }
            let mode = if present {
                target.index.mode
            } else {
                target.base.mode
            };
            let index = ObjectState {
                mode,
                object: local.write_blob(applied.after().bytes())?.detach(),
            };
            let original_worktree = if !present {
                None
            } else if unstaged.is_empty() {
                Some(target.index.clone())
            } else {
                Some(ObjectState {
                    mode,
                    object: local.write_blob(worktree.bytes())?.detach(),
                })
            };
            let worktree = if unstaged.is_empty() {
                index.clone()
            } else {
                let remaining = unstaged.rebase_over(&applied)?.apply()?;
                ObjectState {
                    mode,
                    object: local.write_blob(remaining.after().bytes())?.detach(),
                }
            };
            Ok(Replacement {
                index: Some(index),
                original_worktree,
                worktree: Some(worktree),
            })
        }
    }
}

fn worktree_mode(local: &gix::Repository, metadata: &std::fs::Metadata, indexed: u32) -> u32 {
    if metadata.is_symlink() {
        return Mode::SYMLINK.bits();
    }
    if !metadata.is_file() {
        return 0;
    }
    if local.config_snapshot().boolean("core.filemode") != Some(false) {
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            return if metadata.permissions().mode() & 0o100 != 0 {
                Mode::FILE_EXECUTABLE.bits()
            } else {
                Mode::FILE.bits()
            };
        }
    }
    if indexed == Mode::FILE_EXECUTABLE.bits() {
        indexed
    } else {
        Mode::FILE.bits()
    }
}
