use std::collections::BTreeMap;
use std::{path::Path, process::Command, sync::Arc, time::Duration};

use crate::error::{Context, Result, ensure};

use crate::{
    RepositoryPath,
    command::{CommandLimits, read_command},
    repository::RepositoryState,
    resolve_argument,
    snapshot::PathRecord,
    store::RepositoryStore,
};

/// File bytes and blob identity from a tree at a pinned commit.
pub struct PinnedBlob {
    /// Git blob object ID.
    pub id: String,
    /// Canonical Git blob bytes, including binary data.
    pub bytes: Vec<u8>,
}

/// Resolve each local revision once for a settled response.
pub async fn resolve_commits(
    store: &RepositoryStore,
    repository: Arc<RepositoryState>,
    references: Vec<String>,
) -> Result<BTreeMap<String, String>> {
    let bytes = references.iter().map(String::len).sum();
    let read = store
        .read(repository, bytes, move |local, cancellation| {
            let mut commits = BTreeMap::new();
            for reference in references {
                cancellation.check()?;
                if let Ok(commit) =
                    local.rev_parse_single(format!("{reference}^{{commit}}").as_str())
                {
                    commits.insert(reference, commit.detach().to_string());
                }
            }
            Ok(commits)
        })
        .await?;
    Ok(read.value)
}

/// Read the same file at both endpoints. With no base, select the first parent.
pub async fn path_comparison(
    store: &RepositoryStore,
    repository: Arc<RepositoryState>,
    base: Option<String>,
    head: String,
    path: RepositoryPath,
) -> Result<[Option<PinnedBlob>; 2]> {
    let retained = base.as_ref().map_or(0, String::len) + head.len() + path.retained_bytes();
    let path = resolve_argument(&path)?;
    let read = store
        .read(repository, retained, move |local, cancellation| {
            let commit = find_commit(&local, &head)?;
            let base = match base {
                Some(base) => Some(base),
                None => commit.parent_ids().next().map(|id| id.to_string()),
            };
            cancellation.check()?;
            let old = base
                .as_deref()
                .map(|base| tree_blob(&local, base, &path))
                .transpose()?
                .flatten();
            cancellation.check()?;
            let new = tree_blob(&local, &head, &path)?;
            cancellation.check()?;
            Ok([old, new])
        })
        .await?;
    Ok(read.value)
}

/// Get the merge base of two commits in the local object database.
pub async fn merge_base(
    store: &RepositoryStore,
    repository: Arc<RepositoryState>,
    base: String,
    head: String,
) -> Result<String> {
    let read = store.read(repository, base.len() + head.len(), move |local, cancellation| {
        cancellation.check()?;
        let base = find_commit(&local, &base)?.id;
        let head = find_commit(&local, &head)?.id;
        let ancestor = local.merge_base(base, head).with_context(|| {
            format!("Find the local merge base of {base} and {head}. Fetch the required history")
        })?.detach();
        if ancestor != base && ancestor != head && local.is_shallow() {
            // A shallow boundary above the common ancestor could hide a better merge base.
            let boundary = local.shallow_commits()?.context("read the shallow boundary")?;
            for tip in [base, head] {
                for entry in local.find_commit(tip)?.ancestors().with_hidden([ancestor]).all()? {
                    cancellation.check()?;
                    let entry = entry?;
                    ensure!(boundary.binary_search(&entry.id).is_err(),
                        "Fetch more history for {base} and {head} to verify their merge base");
                }
            }
        }
        cancellation.check()?;
        Ok(ancestor.to_string())
    }).await?;
    Ok(read.value)
}

/// Read both tree paths for a pinned comparison. A missing path is an absent side.
pub async fn blobs(
    store: &RepositoryStore,
    repository: Arc<RepositoryState>,
    base: String,
    head: String,
    old_path: RepositoryPath,
    new_path: RepositoryPath,
) -> Result<[Option<PinnedBlob>; 2]> {
    let retained = base.len() + head.len() + old_path.retained_bytes() + new_path.retained_bytes();
    let old_path = resolve_argument(&old_path)?;
    let new_path = resolve_argument(&new_path)?;
    let read = store
        .read(repository, retained, move |local, cancellation| {
            cancellation.check()?;
            let old = tree_blob(&local, &base, &old_path)?;
            cancellation.check()?;
            let new = tree_blob(&local, &head, &new_path)?;
            cancellation.check()?;
            Ok([old, new])
        })
        .await?;
    Ok(read.value)
}

/// Local commit identity, first parent, and changes against that parent.
pub struct CommitChanges {
    /// First parent commit ID. Absent for root commits.
    pub parent: Option<String>,
    /// File changes relative to the first parent.
    pub paths: Vec<PathRecord>,
}

/// Enumerate changes to a pinned commit against its first parent.
pub async fn commit_changes(
    store: &RepositoryStore,
    repository: Arc<RepositoryState>,
    commit: String,
) -> Result<CommitChanges> {
    let read = store
        .read(repository, commit.len(), move |local, cancellation| {
            let commit = find_commit(&local, &commit)?;
            let Some(parent) = commit.parent_ids().next() else {
                return Ok(CommitChanges {
                    parent: None,
                    paths: Vec::new(),
                });
            };
            let parent = parent.to_string();
            find_commit(&local, &parent)?;
            cancellation.check()?;
            let mut command = diff_command(&local)?;
            command
                .args(["--raw", "-z", "--no-abbrev"])
                .arg(&parent)
                .arg(commit.id.to_string())
                .arg("--");
            let bytes = diff_output(&mut command, &mut || cancellation.check())?;
            Ok(CommitChanges {
                parent: Some(parent),
                paths: super::comparison::parse(&bytes)?,
            })
        })
        .await?;
    Ok(read.value)
}

/// Render a local fallback patch for a changed path whose source cannot be projected.
pub async fn patch(
    store: &RepositoryStore,
    repository: Arc<RepositoryState>,
    base: String,
    head: String,
    old_path: RepositoryPath,
    new_path: RepositoryPath,
) -> Result<String> {
    let retained = base.len() + head.len() + old_path.retained_bytes() + new_path.retained_bytes();
    let old_path = resolve_argument(&old_path)?;
    let new_path = resolve_argument(&new_path)?;
    let read = store
        .read(repository, retained, move |local, cancellation| {
            let base = find_commit(&local, &base)?.id;
            let head = find_commit(&local, &head)?.id;
            let mut command = diff_command(&local)?;
            command
                .args(["--patch", "--no-color"])
                .arg(base.to_string())
                .arg(head.to_string())
                .arg("--")
                .arg(old_path)
                .arg(new_path);
            let bytes = diff_output(&mut command, &mut || cancellation.check())?;
            Ok(String::from_utf8_lossy(&bytes).into_owned())
        })
        .await?;
    Ok(read.value)
}

/// Read a commit by its full object ID.
pub(super) fn find_commit<'repo>(
    local: &'repo gix::Repository,
    commit: &str,
) -> Result<gix::Commit<'repo>> {
    let id = gix::ObjectId::from_hex(commit.as_bytes()).context("invalid pinned commit ID")?;
    ensure!(
        id.kind() == local.object_hash(),
        "commit object hash kind mismatch"
    );
    local
        .find_commit(id)
        .with_context(|| format!("Fetch commit {commit} into the local repository"))
}

fn tree_blob(
    local: &gix::Repository,
    commit: &str,
    path: &std::ffi::OsStr,
) -> Result<Option<PinnedBlob>> {
    let commit = find_commit(local, commit)?.id;
    let Some(entry) = super::revision_tree_entry(local, commit, path).with_context(|| {
        format!(
            "Read {} at {commit}. Fetch the required tree objects",
            Path::new(path).display()
        )
    })?
    else {
        return Ok(None);
    };
    if entry.mode.is_tree() {
        return Ok(None);
    }
    let object = local.find_blob(entry.oid).with_context(|| {
        format!(
            "Read {} at {commit}. Fetch blob {}",
            Path::new(path).display(),
            entry.oid
        )
    })?;
    Ok(Some(PinnedBlob {
        id: entry.oid.to_string(),
        bytes: object.detach().data,
    }))
}

fn diff_command(local: &gix::Repository) -> Result<Command> {
    let mut command = Command::new("git");
    // A pinned comparison only reads tree objects. Starting a filesystem monitor would also
    // keep the owned process group alive after diff-tree exits.
    command.args(["-c", "core.fsmonitor=false"]);
    command
        .args([
            "--no-lazy-fetch",
            "--no-replace-objects",
            "--no-pager",
            "--no-optional-locks",
            "--literal-pathspecs",
            "-C",
        ])
        .arg(
            local
                .workdir()
                .context("local commit diff requires a checkout")?,
        )
        .args([
            "diff-tree",
            "--no-commit-id",
            "-r",
            "--find-renames=50%",
            "--no-ext-diff",
            "--no-textconv",
        ]);
    Ok(command)
}

fn diff_output(command: &mut Command, check: &mut dyn FnMut() -> Result<()>) -> Result<Vec<u8>> {
    let output = read_command(
        command,
        CommandLimits {
            stderr_bytes: 4096,
            timeout: Duration::from_secs(30),
        },
        check,
    )?;
    ensure!(
        output.status.success(),
        "Read local commit changes. Fetch the required objects. {}",
        String::from_utf8_lossy(&output.stderr)
    );
    Ok(output.stdout)
}
