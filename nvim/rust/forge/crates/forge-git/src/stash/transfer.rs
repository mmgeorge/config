//! Prepare both sides of a stash transfer in temporary indexes before publishing either side.

use forge_diff::source::DocumentPair;
use std::{
    collections::HashSet,
    path::{Path, PathBuf},
    process::Output,
    sync::{Arc, OnceLock},
    time::Duration,
};

use crate::error::{Context, Result, ensure};
use forge_diff::edit::EditSelection;
use forge_syntax::source::{Representation, SourceIdentity};
use gix::{ObjectId, bstr::ByteSlice};

use super::{
    STASH, StashEntry, StashSide, StashSource, StashTarget, drop_entries, message, read_log,
    replace_entry, select,
};
use crate::{
    RepositoryPath,
    command::{CommandLimits, progress_command},
    repository::RepositoryState,
    resolve_argument,
    snapshot::{ObjectState, read_head, read_index_stamp},
    writer::git_command,
};

const LIMITS: CommandLimits = CommandLimits {
    stderr_bytes: 64 * 1024,
    timeout: Duration::from_secs(30),
};

/// Exact forward and reverse selections from the displayed raw comparison.
#[derive(Clone, Debug)]
pub struct StashLines {
    /// Both displayed canonical source versions.
    pub source: DocumentPair<forge_syntax::source::SourceVersion>,
    /// Change that enters the destination.
    pub forward: EditSelection,
    /// Change that leaves the origin.
    pub reverse: EditSelection,
}

/// A captured whole file, hunk, or line selection on one side of a stash comparison.
#[derive(Clone, Debug)]
pub struct StashPath {
    /// Repository-relative literal path.
    pub path: RepositoryPath,
    /// Origin of a whole-file rename when both endpoints move together.
    pub origin: Option<RepositoryPath>,
    /// Whether the captured edit was staged, unstaged, or an untracked file.
    pub side: StashSide,
    /// Exact edit for a partial selection.
    pub lines: Option<Box<StashLines>>,
}

/// A named new stash or an exact existing stash entry.
#[derive(Clone, Debug)]
pub enum StashDestination {
    /// Create a standard Git stash on the first successful transfer.
    New { message: String },
    /// Update this entry in place in the stash stack.
    Saved(StashTarget),
}

/// Repository writes associated with the stash stack.
#[derive(Clone, Debug)]
pub enum StashWrite {
    /// Restore a complete stack entry, optionally dropping it after success.
    Apply { target: StashTarget, pop: bool },
    /// Remove captured stack entries as one checked selection.
    Drop { target: Vec<StashTarget> },
    /// Save a selection into a stash before removing it from the checkout.
    Save {
        destination: StashDestination,
        path: Vec<StashPath>,
        updated: Arc<OnceLock<StashEntry>>,
    },
    /// Move a selection back to the checkout before removing it from its stash.
    Restore {
        target: StashTarget,
        path: Vec<StashPath>,
        updated: Arc<OnceLock<StashEntry>>,
    },
}

impl StashWrite {
    pub(crate) fn paths(&self) -> Vec<RepositoryPath> {
        let paths = match self {
            Self::Save { path, .. } | Self::Restore { path, .. } => path,
            Self::Apply { .. } | Self::Drop { .. } => return Vec::new(),
        };
        let mut seen = HashSet::new();
        paths
            .iter()
            .flat_map(|path| std::iter::once(&path.path).chain(path.origin.as_ref()))
            .filter(|path| seen.insert((*path).clone()))
            .cloned()
            .collect()
    }

    pub(crate) fn retained_bytes(&self) -> usize {
        match self {
            Self::Save { path, .. } | Self::Restore { path, .. } => path
                .iter()
                .map(|path| {
                    path.lines.as_ref().map_or(0, |lines| {
                        lines.forward.retained_bytes() + lines.reverse.retained_bytes()
                    })
                })
                .sum(),
            Self::Drop { target } => target
                .iter()
                .map(|target| std::mem::size_of::<StashTarget>() + target.object.capacity())
                .sum(),
            Self::Apply { .. } => 0,
        }
    }
}

#[derive(Clone, Copy)]
struct Trees {
    base: ObjectId,
    index: ObjectId,
    worktree: ObjectId,
    untracked: ObjectId,
}

impl Trees {
    fn load(local: &gix::Repository, source: &StashSource, empty: ObjectId) -> Result<Self> {
        let tree =
            |commit| Ok::<_, crate::GitError>(local.find_commit(commit)?.tree_id()?.detach());
        Ok(Self {
            base: tree(source.base)?,
            index: tree(source.index)?,
            worktree: tree(source.worktree)?,
            untracked: source.untracked.map(tree).transpose()?.unwrap_or(empty),
        })
    }

    fn edge(self, side: StashSide, empty: ObjectId) -> (ObjectId, ObjectId) {
        match side {
            StashSide::Staged => (self.base, self.index),
            StashSide::Unstaged => (self.index, self.worktree),
            StashSide::Untracked => (empty, self.untracked),
        }
    }
}

struct Edge {
    side: StashSide,
    path: Vec<RepositoryPath>,
    forward: (ObjectId, ObjectId),
    reverse: (ObjectId, ObjectId),
}

struct Scratch<'a> {
    local: &'a gix::Repository,
    repository: &'a RepositoryState,
    index: PathBuf,
    empty: ObjectId,
    check: &'a mut dyn FnMut() -> Result<()>,
}

pub(crate) fn run(
    repository: &RepositoryState,
    action: &StashWrite,
    verify: impl Fn(&mut dyn FnMut() -> Result<()>) -> Result<()>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Output> {
    let local = repository.local_repository()?;
    match action {
        StashWrite::Apply { target, pop } => {
            let entries = read_log(&local)?;
            let object = entries[select(&entries, target)?].new.to_string();
            let output = git(
                repository,
                ["stash", "apply", "--index", &object],
                None,
                None,
                check,
            )?;
            if *pop && output.status.success() {
                check()?;
                drop_entries(&local, std::slice::from_ref(target))
                    .context("stash applied, but the original entry could not be dropped")?;
            }
            Ok(output)
        }
        StashWrite::Drop { target } => {
            check()?;
            drop_entries(&local, target)?;
            Ok(success())
        }
        StashWrite::Save {
            destination,
            path,
            updated,
        } => {
            let (existing, name) = match destination {
                StashDestination::New { message } => {
                    let name = message.trim();
                    ensure!(
                        !name.is_empty() && !name.chars().any(char::is_control),
                        "invalid stash message"
                    );
                    (None, name.to_owned())
                }
                StashDestination::Saved(target) => {
                    let entries = read_log(&local)?;
                    (Some(target), message(&entries[select(&entries, target)?]))
                }
            };
            transfer(
                repository, &local, path, existing, &name, updated, true, verify, check,
            )
        }
        StashWrite::Restore {
            target,
            path,
            updated,
        } => {
            let entries = read_log(&local)?;
            let name = message(&entries[select(&entries, target)?]);
            transfer(
                repository,
                &local,
                path,
                Some(target),
                &name,
                updated,
                false,
                verify,
                check,
            )
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn transfer(
    repository: &RepositoryState,
    local: &gix::Repository,
    paths: &[StashPath],
    target: Option<&StashTarget>,
    name: &str,
    updated: &OnceLock<StashEntry>,
    saving: bool,
    verify: impl Fn(&mut dyn FnMut() -> Result<()>) -> Result<()>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Output> {
    ensure!(!paths.is_empty(), "select changed files, hunks, or lines");
    let head = read_head(local)?;
    let index_stamp = read_index_stamp(&repository.identity.index, check)?;
    let head_commit = local
        .head_id()
        .context("stashing requires a commit at HEAD")?
        .detach();
    let base = local.find_commit(head_commit)?.tree_id()?.detach();
    let temporary = tempfile::tempdir()?;
    let index = temporary.path().join("index");
    let empty = local
        .write_object(gix::objs::Tree {
            entries: Vec::new(),
        })?
        .detach();
    let mut scratch = Scratch {
        local,
        repository,
        index,
        empty,
        check,
    };
    let (live, live_worktree) = scratch.capture_checkout(base, paths)?;
    let source = target
        .map(|target| StashSource::load(local, ObjectId::from_hex(target.object.as_bytes())?))
        .transpose()?;
    let stash = source
        .as_ref()
        .map(|source| Trees::load(local, source, empty))
        .transpose()?
        .unwrap_or(Trees {
            base,
            index: base,
            worktree: base,
            untracked: empty,
        });
    let origin = if saving { live } else { stash };
    let edges = scratch.capture_edges(origin, paths)?;
    ensure!(!edges.is_empty(), "the selection contains no stash changes");
    let (next_stash, next_index, next_worktree) =
        scratch.plan(live, live_worktree, stash, &edges, saving)?;
    let staged = scratch.diff(live.index, next_index)?;
    let unstaged = scratch.diff(live_worktree, next_worktree)?;
    scratch.apply_checkout(&staged, &unstaged, true)?;
    let object = scratch.create_stash(
        next_stash,
        source.as_ref().map_or(head_commit, |source| source.base),
        name,
    )?;
    ensure!(
        head == read_head(local)?,
        "HEAD changed while preparing the stash"
    );
    ensure!(
        index_stamp == read_index_stamp(&repository.identity.index, scratch.check)?,
        "index changed while preparing the stash"
    );
    verify(scratch.check)?;

    // Keep the captured changes reachable before a save removes them from the checkout. A
    // restore keeps the original stash reachable until its checkout changes have succeeded.
    if saving {
        publish(
            repository,
            local,
            target,
            name,
            object,
            updated,
            scratch.check,
        )?;
    }
    let output = scratch
        .apply_checkout(&staged, &unstaged, false)
        .with_context(|| {
            if saving {
                "stash saved, but removing its changes from the checkout failed"
            } else {
                "stash retained because restoring its changes failed"
            }
        })?;
    if !saving {
        publish(
            repository,
            local,
            target,
            name,
            object,
            updated,
            scratch.check,
        )
        .context("changes restored, but the original stash could not be updated")?;
    }
    Ok(output)
}

impl Scratch<'_> {
    fn run(&mut self, args: &[&str], input: Option<&[u8]>) -> Result<Output> {
        checked(
            git(
                self.repository,
                args.iter().copied(),
                Some(&self.index),
                input,
                self.check,
            )?,
            args[0],
        )
    }

    fn tree(&mut self) -> Result<ObjectId> {
        oid(self.run(&["write-tree"], None)?)
    }

    fn reset(&mut self, tree: ObjectId) -> Result<()> {
        self.run(&["read-tree", &tree.to_string()], None)?;
        Ok(())
    }

    fn capture_checkout(
        &mut self,
        base: ObjectId,
        paths: &[StashPath],
    ) -> Result<(Trees, ObjectId)> {
        match std::fs::copy(&self.repository.identity.index, &self.index) {
            Ok(_) => {}
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => self.reset(base)?,
            Err(error) => return Err(error).context("copy index for stash preparation"),
        }
        let index = self.tree()?;
        let mut tracked = Vec::new();
        let mut all = Vec::new();
        let mut seen = HashSet::new();
        let root = self
            .repository
            .identity
            .worktree_root
            .as_ref()
            .context("stash requires worktree")?;
        for path in paths
            .iter()
            .flat_map(|path| std::iter::once(&path.path).chain(path.origin.as_ref()))
        {
            if !seen.insert(path) {
                continue;
            }
            let indexed = entry(self.local, index, path)?.is_some();
            if !indexed {
                match std::fs::symlink_metadata(root.join(resolve_argument(path)?)) {
                    Ok(_) => {}
                    Err(error) if error.kind() == std::io::ErrorKind::NotFound => continue,
                    Err(error) => return Err(error).context("inspect stash target"),
                }
            }
            all.extend_from_slice(path.raw());
            all.push(0);
            if indexed || entry(self.local, base, path)?.is_some() {
                tracked.extend_from_slice(path.raw());
                tracked.push(0);
            }
        }
        let worktree = if tracked.is_empty() {
            index
        } else {
            self.add_checkout(&tracked)?;
            self.tree()?
        };
        let actual = if tracked == all {
            worktree
        } else {
            self.add_checkout(&all)?;
            self.tree()?
        };
        let untracked = paths
            .iter()
            .filter(|path| path.side == StashSide::Untracked)
            .map(|path| Ok((path.path.clone(), entry(self.local, actual, &path.path)?)))
            .collect::<Result<Vec<_>>>()?;
        let untracked = edit_tree(self.local, self.empty, untracked)?;
        Ok((
            Trees {
                base,
                index,
                worktree,
                untracked,
            },
            actual,
        ))
    }

    fn add_checkout(&mut self, pathspec: &[u8]) -> Result<()> {
        if !pathspec.is_empty() {
            self.run(
                &[
                    "add",
                    "-f",
                    "-A",
                    "--pathspec-from-file=-",
                    "--pathspec-file-nul",
                ],
                Some(pathspec),
            )?;
        }
        Ok(())
    }

    fn capture_edges(&mut self, trees: Trees, paths: &[StashPath]) -> Result<Vec<Edge>> {
        let mut edges = Vec::new();
        for side in [StashSide::Staged, StashSide::Unstaged, StashSide::Untracked] {
            let selected = paths
                .iter()
                .filter(|path| path.side == side)
                .collect::<Vec<_>>();
            if selected.is_empty() {
                continue;
            }
            let (before, after) = trees.edge(side, self.empty);
            let mut forward = Vec::new();
            let mut reverse = Vec::new();
            for path in selected {
                (self.check)()?;
                let (old, new) = (
                    entry(self.local, before, &path.path)?,
                    entry(self.local, after, &path.path)?,
                );
                if let Some(lines) = &path.lines {
                    ensure!(
                        source_identity(self.local, old.as_ref())? == lines.source.old().identity()
                            && source_identity(self.local, new.as_ref())?
                                == lines.source.new_side().identity(),
                        "stash selection changed for {}",
                        path.path.display_label()
                    );
                    forward.push((
                        path.path.clone(),
                        edited_entry(self.local, &lines.forward, old.as_ref(), new.as_ref())?,
                    ));
                    reverse.push((
                        path.path.clone(),
                        edited_entry(self.local, &lines.reverse, new.as_ref(), old.as_ref())?,
                    ));
                } else {
                    forward.push((path.path.clone(), new));
                    reverse.push((path.path.clone(), old));
                    if let Some(origin) = &path.origin {
                        forward.push((origin.clone(), entry(self.local, after, origin)?));
                        reverse.push((origin.clone(), entry(self.local, before, origin)?));
                    }
                }
            }
            let path = forward.iter().map(|(path, _)| path.clone()).collect();
            let selected_after = edit_tree(self.local, before, forward)?;
            let remaining = edit_tree(self.local, after, reverse)?;
            if selected_after != before {
                edges.push(Edge {
                    side,
                    path,
                    forward: (before, selected_after),
                    reverse: (after, remaining),
                });
            }
        }
        Ok(edges)
    }

    fn diff(&mut self, before: ObjectId, after: ObjectId) -> Result<Vec<u8>> {
        if before == after {
            return Ok(Vec::new());
        }
        Ok(checked(
            git(
                self.repository,
                [
                    "diff",
                    "--binary",
                    "--full-index",
                    "--no-color",
                    "--no-ext-diff",
                    "--no-textconv",
                    "--no-renames",
                    "--src-prefix=a/",
                    "--dst-prefix=b/",
                    &before.to_string(),
                    &after.to_string(),
                    "--",
                ],
                None,
                None,
                self.check,
            )?,
            "diff",
        )?
        .stdout)
    }

    fn merge(&mut self, tree: ObjectId, edge: &Edge, forward: bool) -> Result<ObjectId> {
        let (before, after) = if forward { edge.forward } else { edge.reverse };
        if tree == before {
            return Ok(after);
        }
        // A disjoint path can use the captured object directly. Git only needs a
        // three-way content merge when that path changed on both sides.
        let mut updates = Vec::new();
        for path in &edge.path {
            (self.check)()?;
            let current = entry(self.local, tree, path)?;
            let desired = entry(self.local, after, path)?;
            if current == desired {
                continue;
            }
            if current != entry(self.local, before, path)? {
                let patch = self.diff(before, after)?;
                if patch.is_empty() {
                    return Ok(tree);
                }
                self.reset(tree)?;
                self.run(
                    &["apply", "--cached", "--3way", "--whitespace=nowarn", "-"],
                    Some(&patch),
                )
                .context("stash selection overlaps changes at its destination")?;
                return self.tree();
            }
            updates.push((path.clone(), desired));
        }
        edit_tree(self.local, tree, updates)
    }

    fn plan(
        &mut self,
        live: Trees,
        mut worktree: ObjectId,
        mut stash: Trees,
        edges: &[Edge],
        saving: bool,
    ) -> Result<(Trees, ObjectId, ObjectId)> {
        let mut index = live.index;
        if saving {
            // Remove unstaged edits before staged edits, and apply them in the opposite order.
            for edge in edges.iter().rev() {
                worktree = self.merge(worktree, edge, false)?;
                if edge.side == StashSide::Staged {
                    index = self.merge(index, edge, false)?;
                }
            }
            for edge in edges {
                match edge.side {
                    StashSide::Staged => {
                        stash.index = self.merge(stash.index, edge, true)?;
                        stash.worktree = self.merge(stash.worktree, edge, true)?;
                    }
                    StashSide::Unstaged => {
                        stash.worktree = self.merge(stash.worktree, edge, true)?
                    }
                    StashSide::Untracked => {
                        stash.untracked = self.merge(stash.untracked, edge, true)?
                    }
                }
            }
        } else {
            for edge in edges.iter().rev() {
                match edge.side {
                    StashSide::Staged => {
                        stash.index = self.merge(stash.index, edge, false)?;
                        stash.worktree = self.merge(stash.worktree, edge, false)?;
                    }
                    StashSide::Unstaged => {
                        stash.worktree = self.merge(stash.worktree, edge, false)?
                    }
                    StashSide::Untracked => {
                        stash.untracked = self.merge(stash.untracked, edge, false)?
                    }
                }
            }
            for edge in edges {
                worktree = self.merge(worktree, edge, true)?;
                if edge.side == StashSide::Staged {
                    index = self.merge(index, edge, true)?;
                }
            }
        }
        Ok((stash, index, worktree))
    }

    fn create_stash(&self, trees: Trees, base: ObjectId, name: &str) -> Result<ObjectId> {
        let author = self
            .local
            .author()
            .transpose()?
            .context("stash requires a Git author")?
            .to_owned()?;
        let committer = self
            .local
            .committer()
            .transpose()?
            .context("stash requires a Git committer")?
            .to_owned()?;
        let write = |tree, parents: &[ObjectId], message: &str| -> Result<ObjectId> {
            Ok(self
                .local
                .write_object(gix::objs::Commit {
                    tree,
                    parents: parents.iter().copied().collect(),
                    author: author.clone(),
                    committer: committer.clone(),
                    encoding: None,
                    message: message.into(),
                    extra_headers: Vec::new(),
                })?
                .detach())
        };
        let index = write(trees.index, &[base], "Saved index")?;
        let mut parents = vec![base, index];
        if trees.untracked != self.empty {
            parents.push(write(trees.untracked, &[], "Saved untracked files")?);
        }
        write(trees.worktree, &parents, name)
    }

    fn apply_checkout(&mut self, index: &[u8], worktree: &[u8], validate: bool) -> Result<Output> {
        let mut output = success();
        for (patch, cached) in [(index, true), (worktree, false)] {
            if patch.is_empty() {
                continue;
            }
            let mut args = vec!["apply", "--whitespace=nowarn"];
            if cached {
                args.push("--cached")
            }
            if validate {
                args.push("--check")
            }
            args.push("-");
            output = checked(
                git(self.repository, args, None, Some(patch), self.check)?,
                "apply to checkout",
            )?;
        }
        Ok(output)
    }
}

fn entry(
    local: &gix::Repository,
    tree: ObjectId,
    path: &RepositoryPath,
) -> Result<Option<ObjectState>> {
    let tree = local.find_tree(tree)?;
    Ok(tree
        .lookup_entry(path.raw().split(|byte| *byte == b'/'))?
        .map(|entry| ObjectState {
            object: entry.object_id(),
            mode: u32::from(entry.mode().value()),
        }))
}

fn edit_tree(
    local: &gix::Repository,
    tree: ObjectId,
    entries: Vec<(RepositoryPath, Option<ObjectState>)>,
) -> Result<ObjectId> {
    if entries.is_empty() {
        return Ok(tree);
    }
    let mut editor = local.find_tree(tree)?.edit()?;
    for (path, entry) in &entries {
        if entry.is_none() {
            editor.remove(path.raw().as_bstr())?;
        }
    }
    for (path, entry) in entries {
        if let Some(entry) = entry {
            let mode = gix::objs::tree::EntryMode::try_from(entry.mode)
                .map_err(|mode| crate::error::rejected!("unsupported stash file mode {mode:o}"))?;
            editor.upsert(path.raw().as_bstr(), mode.kind(), entry.object)?;
        }
    }
    Ok(editor.write()?.detach())
}

fn source_identity(local: &gix::Repository, entry: Option<&ObjectState>) -> Result<SourceIdentity> {
    if let Some(entry) = entry {
        return Ok(SourceIdentity::from_bytes(
            &local.find_blob(entry.object)?.data,
            Representation::GitCanonical,
        ));
    }
    Ok(SourceIdentity::from_bytes(
        b"",
        Representation::GitCanonical,
    ))
}

fn edited_entry(
    local: &gix::Repository,
    edit: &EditSelection,
    before: Option<&ObjectState>,
    desired: Option<&ObjectState>,
) -> Result<Option<ObjectState>> {
    let applied = edit.apply()?;
    let bytes = applied.after().bytes();
    if desired.is_none() && bytes.is_empty() {
        return Ok(None);
    }
    let mode = before
        .or(desired)
        .context("selected edit has no file mode")?
        .mode;
    Ok(Some(ObjectState {
        mode,
        object: local.write_blob(bytes)?.detach(),
    }))
}

fn publish(
    repository: &RepositoryState,
    local: &gix::Repository,
    target: Option<&StashTarget>,
    name: &str,
    object: ObjectId,
    updated: &OnceLock<StashEntry>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    check()?;
    let position = if let Some(target) = target {
        replace_entry(local, target, object)?;
        target.position
    } else {
        let previous = read_log(local)?
            .last()
            .map_or(local.object_hash().null(), |entry| entry.new);
        checked(
            git(
                repository,
                [
                    "update-ref",
                    "--create-reflog",
                    "-m",
                    name,
                    STASH,
                    &object.to_string(),
                    &previous.to_string(),
                ],
                None,
                None,
                check,
            )?,
            "save stash",
        )?;
        0
    };
    let _ = updated.set(StashEntry {
        target: StashTarget {
            position,
            object: object.to_string(),
        },
        message: name.to_owned(),
    });
    Ok(())
}

fn git<'a>(
    repository: &RepositoryState,
    args: impl IntoIterator<Item = &'a str>,
    index: Option<&Path>,
    input: Option<&[u8]>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Output> {
    let mut command = git_command(repository)?;
    command.args(["-c", "core.splitIndex=false", "-c", "stash.index=true"]);
    if let Some(index) = index {
        command.env("GIT_INDEX_FILE", index);
    }
    command.args(args);
    progress_command(&mut command, LIMITS, input, None, check)
}

fn checked(output: Output, action: &str) -> Result<Output> {
    ensure!(
        output.status.success(),
        "Git {action} failed: {}",
        String::from_utf8_lossy(&output.stderr).trim()
    );
    Ok(output)
}

fn oid(output: Output) -> Result<ObjectId> {
    Ok(ObjectId::from_hex(
        std::str::from_utf8(&output.stdout)?.trim().as_bytes(),
    )?)
}

fn success() -> Output {
    #[cfg(unix)]
    use std::os::unix::process::ExitStatusExt;
    #[cfg(windows)]
    use std::os::windows::process::ExitStatusExt;
    Output {
        status: std::process::ExitStatus::from_raw(0),
        stdout: Vec::new(),
        stderr: Vec::new(),
    }
}
