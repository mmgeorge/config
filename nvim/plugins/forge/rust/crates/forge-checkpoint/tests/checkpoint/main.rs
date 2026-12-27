mod objects;
use forge_checkpoint::error::{Context, Result};
use forge_checkpoint::{
    CheckpointRecord, GitCheckpoint, ObjectLease, ObjectStore, RestorePreview, checkpoint_diff,
    object_path,
};
use forge_git::{store::RepositoryStore, test_support::git};
use std::{fs, path::Path, sync::Arc};

struct Lease(Arc<tempfile::TempDir>);
impl ObjectLease for Lease {
    fn directory(&self) -> &Path {
        self.0.path()
    }
}

#[tokio::test]
async fn linked_restore_refuses_edits_after_preview() -> Result<()> {
    let source = repository();
    let scratch = tempfile::tempdir()?;
    let destination = scratch.path().join("linked");
    let (objects, repositories, initial, changed, repository_id) =
        linked_restore_inputs(source.path(), &destination).await?;
    let preview = RestorePreview::prepare_in_repository(
        &objects,
        &destination,
        &changed,
        &initial,
        repository_id,
    )?;
    let path = destination.join("tracked.txt");
    fs::write(&path, "edited after preview\n")?;
    preview.save(&objects)?;
    let error = GitCheckpoint::new(&destination)
        .apply_preview(repositories, objects, preview, false)
        .await
        .unwrap_err();
    assert!(error.to_string().contains("restore preview is stale"));
    assert_eq!(fs::read_to_string(path)?, "edited after preview\n");
    assert_eq!(
        fs::read_to_string(source.path().join("tracked.txt"))?,
        "source edit\n"
    );
    Ok(())
}

#[tokio::test]
async fn linked_restore_writes_only_the_reviewed_destination() -> Result<()> {
    let source = repository();
    let scratch = tempfile::tempdir()?;
    let destination = scratch.path().join("linked");
    let (objects, repositories, initial, changed, repository_id) =
        linked_restore_inputs(source.path(), &destination).await?;
    let unrelated = repository();
    assert!(
        RestorePreview::prepare_in_repository(
            &objects,
            unrelated.path(),
            &changed,
            &initial,
            repository_id.clone(),
        )
        .unwrap_err()
        .to_string()
        .contains("another repository")
    );
    let preview = RestorePreview::prepare_in_repository(
        &objects,
        &destination,
        &changed,
        &initial,
        repository_id,
    )?;
    assert!(
        preview
            .warning
            .iter()
            .any(|text| text.contains("another worktree"))
    );
    preview.save(&objects)?;
    GitCheckpoint::new(&destination)
        .apply_preview(repositories, objects, preview, false)
        .await?;
    assert_eq!(
        fs::read_to_string(destination.join("tracked.txt"))?,
        "before\n"
    );
    assert_eq!(
        fs::read_to_string(source.path().join("tracked.txt"))?,
        "source edit\n"
    );
    Ok(())
}

/// A staged-only checkpoint must not materialize the worktree as Forge content.
#[tokio::test]
async fn staged_checkpoint_reuses_git_references_after_restart_and_pruning() -> Result<()> {
    let repository = repository();
    let root = repository.path();
    let data = Arc::new(tempfile::tempdir()?);
    let store = ObjectStore::with_lease(Lease(Arc::clone(&data)))?;
    let repositories = Arc::new(RepositoryStore::default());
    let checkpoint = GitCheckpoint::new(root);
    let path = root.join("tracked.txt");
    let staged = b"uniquely staged\n";
    fs::write(&path, staged)?;
    git(root, &["add", "tracked.txt"]);
    let before = checkpoint
        .capture(&store, &repositories, "staged", 1)
        .await?;
    assert!(
        before.file.is_empty(),
        "expected Git references, not raw overrides: {:?}",
        before.file
    );
    let identity = forge_checkpoint::digest(staged);
    assert!(!object_path(&data.path().join("objects/sha256"), &identity)?.exists());

    forge_git::test_support::reset_index_to_head(root);
    git(root, &["prune", "--expire=now"]);
    let unstaged = GitCheckpoint::new(root)
        .capture(&store, &repositories, "staged", 2)
        .await?;
    assert_eq!(before.id, unstaged.id);
    assert!(!object_path(&data.path().join("objects/sha256"), &identity)?.exists());
    git(root, &["add", "tracked.txt"]);

    fs::write(&path, b"unstaged edit\n")?;
    let after = checkpoint
        .capture(&store, &repositories, "staged", 3)
        .await?;
    assert_eq!(
        after.read(&store, "tracked.txt")?.as_deref(),
        Some(b"unstaged edit\n".as_slice())
    );
    forge_git::test_support::reset_index_to_head(root);
    git(root, &["prune", "--expire=now"]);
    let reopened = ObjectStore::with_lease(Lease(Arc::clone(&data)))?;
    assert_eq!(
        before.read(&reopened, "tracked.txt")?.as_deref(),
        Some(staged.as_slice())
    );
    assert_eq!(before.changed_paths(&after)?, ["tracked.txt"]);
    let preview = RestorePreview::prepare_in_repository(
        &reopened,
        root,
        &after,
        &before,
        repository_id(root)?,
    )?;
    let restored = preview
        .path
        .iter()
        .find(|p| p.path == "tracked.txt")
        .and_then(|p| p.after.as_ref())
        .context("restore must reference staged bytes")?;
    reopened.restore_file(&restored.object_id, &path)?;
    assert_eq!(fs::read(path)?, staged);
    Ok(())
}

/// The saved tree and its clean blobs survive both a history rewrite and collection in the source.
#[tokio::test]
async fn pinned_base_survives_source_rewrite_and_gc() -> Result<()> {
    let repository = repository();
    let root = repository.path();
    let data = Arc::new(tempfile::tempdir()?);
    let objects = ObjectStore::with_lease(Lease(Arc::clone(&data)))?;
    git(root, &["gc", "--prune=now"]);
    let saved = GitCheckpoint::new(root)
        .capture(&objects, &Arc::new(RepositoryStore::default()), "pin", 0)
        .await?;
    forge_git::test_support::set_head_branch(root, "replacement");
    fs::write(root.join("tracked.txt"), "replacement")?;
    let replacement =
        forge_git::test_support::stage_and_commit(root, &["tracked.txt"], "replacement");
    forge_git::test_support::set_reference(root, "refs/heads/main", replacement);
    git(root, &["reflog", "expire", "--expire=now", "--all"]);
    git(root, &["gc", "--prune=now"]);
    let old = std::process::Command::new("git")
        .current_dir(root)
        .args(["cat-file", "-e", saved.tree.as_ref().unwrap()])
        .output()?;
    assert!(
        !old.status.success(),
        "fixture did not prune the original tree"
    );
    let reopened: CheckpointRecord = serde_json::from_slice(&serde_json::to_vec(&saved)?)?;
    assert_eq!(
        reopened.read(&objects, "tracked.txt")?,
        Some(b"before\n".to_vec())
    );
    Ok(())
}

/// Reference the staged blob as-is even when the working file has CRLF endings.
#[tokio::test]
async fn staged_checkpoint_uses_canonical_line_endings() -> Result<()> {
    let repository = repository();
    let root = repository.path();
    let data = Arc::new(tempfile::tempdir()?);
    let store = ObjectStore::with_lease(Lease(Arc::clone(&data)))?;
    let repositories = Arc::new(RepositoryStore::default());
    let checkpoint = GitCheckpoint::new(root);
    fs::write(root.join(".gitattributes"), "tracked.txt text eol=crlf\n")?;
    let content = b"staged with CRLF\r\n";
    fs::write(root.join("tracked.txt"), content)?;
    git(root, &["add", "tracked.txt"]);
    let record = checkpoint
        .capture(&store, &repositories, "converted", 1)
        .await?;
    let file = record
        .retained
        .as_ref()
        .and_then(|r| r.files.get("tracked.txt"))
        .context("staged content must be recorded as a native reference")?;
    assert_eq!(file.checkout, Default::default());
    assert!(!record.file.iter().any(|file| file.path == "tracked.txt"));
    assert_eq!(
        record.read(&store, "tracked.txt")?.as_deref(),
        Some(b"staged with CRLF\n".as_slice())
    );
    Ok(())
}

/// Keep the physical encoding when a checkout conversion changes more than line endings.
#[tokio::test]
async fn staged_checkpoint_preserves_worktree_encoding() -> Result<()> {
    let repository = repository();
    let root = repository.path();
    let data = Arc::new(tempfile::tempdir()?);
    let objects = ObjectStore::with_lease(Lease(Arc::clone(&data)))?;
    fs::write(
        root.join(".gitattributes"),
        "tracked.txt working-tree-encoding=ISO-8859-1\n",
    )?;
    git(root, &["add", ".gitattributes"]);
    let content = b"caf\xe9\n";
    fs::write(root.join("tracked.txt"), content)?;
    git(root, &["add", "tracked.txt"]);
    let record = GitCheckpoint::new(root)
        .capture(
            &objects,
            &Arc::new(RepositoryStore::default()),
            "encoding",
            1,
        )
        .await?;
    assert!(record.file.iter().any(|file| file.path == "tracked.txt"));
    assert_eq!(
        record.read(&objects, "tracked.txt")?.as_deref(),
        Some(content.as_slice())
    );
    Ok(())
}

/// An unresolved index has no stage-zero source for the conflict-marker version on disk.
#[tokio::test]
async fn conflicted_worktree_remains_a_raw_override() -> Result<()> {
    let repository = repository();
    let root = repository.path();
    forge_git::test_support::stage_conflict(root, "tracked.txt", b"before\n", b"one\n", b"other\n");
    let markers = b"<<<<<<< HEAD\none\n=======\nother\n>>>>>>> other-side\n".to_vec();
    fs::write(root.join("tracked.txt"), &markers)?;
    let data = Arc::new(tempfile::tempdir()?);
    let store = ObjectStore::with_lease(Lease(Arc::clone(&data)))?;
    let record = GitCheckpoint::new(root)
        .capture(&store, &Arc::new(RepositoryStore::default()), "merge", 0)
        .await?;
    assert!(record.file.iter().any(|file| file.path == "tracked.txt"));
    assert_eq!(record.read(&store, "tracked.txt")?, Some(markers));
    Ok(())
}

struct CheckpointWorkspace {
    directory: tempfile::TempDir,
    store: ObjectStore,
    repositories: Arc<RepositoryStore>,
    checkpoint: GitCheckpoint,
}

impl CheckpointWorkspace {
    fn new() -> Self {
        let directory = repository();
        let data = Arc::new(tempfile::tempdir().unwrap());
        let checkpoint = GitCheckpoint::new(directory.path());
        Self {
            directory,
            store: ObjectStore::with_lease(Lease(data)).unwrap(),
            repositories: Arc::default(),
            checkpoint,
        }
    }

    async fn capture(&self, time: i64) -> CheckpointRecord {
        self.checkpoint
            .capture(&self.store, &self.repositories, "reuse", time)
            .await
            .unwrap()
    }
}

#[cfg(windows)]
#[tokio::test]
async fn locked_sources_do_not_block_capture_or_become_deletions() -> Result<()> {
    use std::os::windows::fs::OpenOptionsExt;

    let workspace = CheckpointWorkspace::new();
    let root = workspace.directory.path();
    let ledger = root.join("ledger.txt");
    let notes = root.join("notes.txt");
    fs::write(&ledger, "pending")?;
    fs::write(&notes, "draft")?;
    let locked = fs::File::options().read(true).write(true).open(&ledger)?;
    locked.lock()?;
    let exclusive = fs::File::options().read(true).share_mode(0).open(&notes)?;
    let before = workspace.capture(1).await;
    assert!(before.excluded.contains("ledger.txt"));
    assert!(before.excluded.contains("notes.txt"));
    drop((locked, exclusive));

    let after = workspace.capture(2).await;
    assert_eq!(
        after.read(&workspace.store, "ledger.txt")?,
        Some(b"pending".to_vec())
    );
    assert_eq!(
        after.read(&workspace.store, "notes.txt")?,
        Some(b"draft".to_vec())
    );
    assert!(after.changed_paths(&before)?.is_empty());
    Ok(())
}

#[tokio::test]
async fn restore_lists_each_exclusion_once_across_both_checkpoints() -> Result<()> {
    let workspace = CheckpointWorkspace::new();
    let root = workspace.directory.path();
    fs::write(root.join("sample.bin"), [0])?;
    fs::write(root.join("first.txt"), [0])?;
    let before = workspace.capture(1).await;
    fs::write(root.join("first.txt"), "text")?;
    fs::write(root.join("last.txt"), [0])?;
    fs::write(root.join("tracked.txt"), "updated")?;
    let after = workspace.capture(2).await;

    let preview = RestorePreview::prepare_in_repository(
        &workspace.store,
        root,
        &after,
        &before,
        repository_id(root)?,
    )?;
    assert_eq!(preview.path.len(), 1);
    assert_eq!(preview.path[0].path, "tracked.txt");
    assert_eq!(
        preview.warning,
        [
            "Excluded from restore: first.txt",
            "Excluded from restore: last.txt",
            "Excluded from restore: sample.bin",
        ]
    );
    Ok(())
}

#[tokio::test]
async fn ignored_edits_reuse_the_original_checkpoint_timestamp() {
    let workspace = CheckpointWorkspace::new();
    let original = workspace.capture(1).await;
    fs::write(workspace.directory.path().join("ignored.tmp"), "ignored").unwrap();
    let reused = workspace.capture(2).await;
    assert_eq!(reused.id, original.id);
    assert_eq!(reused.created_at_ms, 1);
}

#[tokio::test]
async fn same_length_edit_with_restored_mtime_invalidates_checkpoint_reuse() {
    let workspace = CheckpointWorkspace::new();
    let path = workspace.directory.path().join("tracked.txt");
    fs::write(&path, "first!\n").unwrap();
    let dirty = workspace.capture(1).await;
    let modified = fs::metadata(&path).unwrap().modified().unwrap();
    fs::write(&path, "second\n").unwrap();
    fs::File::options()
        .write(true)
        .open(&path)
        .unwrap()
        .set_times(fs::FileTimes::new().set_modified(modified))
        .unwrap();
    let edited = workspace.capture(2).await;
    assert_ne!(
        edited.id, dirty.id,
        "same-length edits with restored mtime must invalidate reuse"
    );
    let captured = edited
        .file
        .iter()
        .find(|file| file.path == "tracked.txt")
        .unwrap();
    assert_eq!(
        workspace.store.get(&captured.object_id).unwrap(),
        b"second\n"
    );
}

#[tokio::test]
async fn external_add_delete_and_commit_each_invalidate_the_previous_checkpoint() {
    let workspace = CheckpointWorkspace::new();
    let root = workspace.directory.path();
    let original = workspace.capture(1).await;
    fs::write(root.join("new.txt"), "external").unwrap();
    let added = workspace.capture(2).await;
    assert_ne!(added.id, original.id);
    fs::remove_file(root.join("tracked.txt")).unwrap();
    let removed = workspace.capture(3).await;
    assert!(removed.deleted.contains(&"tracked.txt".to_owned()));
    forge_git::test_support::stage_and_commit(
        root,
        &["tracked.txt", "new.txt"],
        "external changes",
    );
    let committed = workspace.capture(4).await;
    assert_ne!(committed.head, removed.head);
    assert_ne!(committed.id, removed.id);
}

fn repository() -> tempfile::TempDir {
    let temporary = tempfile::tempdir().unwrap();
    forge_git::test_support::init_repository(temporary.path());
    forge_git::test_support::set_identity(temporary.path());
    fs::write(
        temporary.path().join(".gitignore"),
        "ignored.tmp\ntarget/\n",
    )
    .unwrap();
    fs::write(temporary.path().join("tracked.txt"), "before\n").unwrap();
    forge_git::test_support::stage_and_commit(
        temporary.path(),
        &[".gitignore", "tracked.txt"],
        "seed",
    );
    temporary
}

async fn linked_restore_inputs(
    source: &Path,
    destination: &Path,
) -> Result<(
    ObjectStore,
    Arc<RepositoryStore>,
    CheckpointRecord,
    CheckpointRecord,
    String,
)> {
    use forge_git::test_support::{add_detached_worktree, head_commit};
    add_detached_worktree(source, destination, head_commit(source));
    let objects = ObjectStore::with_lease(Lease(Arc::new(tempfile::tempdir()?)))?;
    let repositories = Arc::new(RepositoryStore::default());
    let checkpoint = GitCheckpoint::new(source);
    let initial = checkpoint
        .capture(&objects, &repositories, "session", 1)
        .await?;
    fs::write(source.join("tracked.txt"), "source edit\n")?;
    let changed = checkpoint
        .capture(&objects, &repositories, "session", 2)
        .await?;
    fs::write(destination.join("tracked.txt"), "source edit\n")?;
    let repository_id = repository_id(source)?;
    Ok((objects, repositories, initial, changed, repository_id))
}

/// Encode the Git common directory as the exchange history records it.
fn repository_id(root: &Path) -> Result<String> {
    let identity = forge_git::discover_identity(root)?.context("fixture repository is missing")?;
    Ok(hex::encode(
        identity.common_directory.to_string_lossy().as_bytes(),
    ))
}

/// Compare submodule commit pointers without requiring their objects in the parent repository.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn checkpoint_preserves_gitlinks_without_loading_submodule_commits()
-> forge_checkpoint::error::Result<()> {
    let repository = repository();
    let data = Arc::new(tempfile::tempdir()?);
    let objects = ObjectStore::with_lease(Lease(Arc::clone(&data)))?;
    let repositories = Arc::new(RepositoryStore::default());
    let checkpoint = GitCheckpoint::new(repository.path());
    fs::create_dir(repository.path().join("submodule"))?;
    forge_git::test_support::stage_gitlink(
        repository.path(),
        "submodule",
        "1725b6e1be1f349e0250000824d92d3dc2193e64"
            .parse()
            .map_err(forge_git::GitError::from)?,
    );
    forge_git::test_support::commit_index(repository.path(), "record submodule pointer");
    let initial = checkpoint
        .capture(&objects, &repositories, "gitlink", 1)
        .await?;
    let baseline =
        forge_git::checkpoint::tree_file(repository.path(), initial.tree.as_deref(), "submodule")?
            .unwrap();
    assert_eq!(baseline.mode, 0o160000);
    let unchanged = checkpoint
        .capture(&objects, &repositories, "gitlink", 2)
        .await?;
    assert!(initial.changed_paths(&unchanged)?.is_empty());
    forge_git::test_support::stage_gitlink(
        repository.path(),
        "submodule",
        "2725b6e1be1f349e0250000824d92d3dc2193e64"
            .parse()
            .map_err(forge_git::GitError::from)?,
    );
    forge_git::test_support::commit_index(repository.path(), "change submodule pointer");
    let changed = checkpoint
        .capture(&objects, &repositories, "gitlink", 2)
        .await?;
    assert_eq!(initial.changed_paths(&changed)?, vec!["submodule"]);
    let diff = checkpoint_diff(
        &objects,
        &repositories.reads,
        &{
            let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
                forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
                    workers: 1,
                    jobs: 1,
                }),
            ));
            forge_diff::engine::DiffEngine::new(
                std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
                syntax.clone(),
                syntax.pool(),
            )
        },
        &initial,
        &changed,
    )
    .await?;
    assert!(
        diff.contains("-Subproject commit 1725b6e1be1f349e0250000824d92d3dc2193e64"),
        "{diff}"
    );
    assert!(
        diff.contains("+Subproject commit 2725b6e1be1f349e0250000824d92d3dc2193e64"),
        "{diff}"
    );
    let restore = RestorePreview::prepare_in_repository(
        &objects,
        repository.path(),
        &changed,
        &initial,
        repository_id(repository.path())?,
    )
    .unwrap_err();
    assert!(
        restore
            .to_string()
            .contains("submodule restore is unavailable"),
        "{restore:#}"
    );
    assert!(repository.path().join("submodule").is_dir());
    Ok(())
}

/// Compare the same bytes across a checkpoint and its committed baseline.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn checkpoint_equivalence_survives_committing_unchanged_worktree()
-> forge_checkpoint::error::Result<()> {
    let repository = repository();
    let data = Arc::new(tempfile::tempdir()?);
    let objects = ObjectStore::with_lease(Lease(Arc::clone(&data)))?;
    let repositories = Arc::new(RepositoryStore::default());
    let checkpoint = GitCheckpoint::new(repository.path());
    fs::write(repository.path().join("tracked.txt"), "verified content\n")?;
    let dirty = checkpoint
        .capture(&objects, &repositories, "checks", 1)
        .await?;
    forge_git::test_support::stage_and_commit(
        repository.path(),
        &["tracked.txt"],
        "verified content",
    );
    let committed = checkpoint
        .capture(&objects, &repositories, "checks", 3)
        .await?;
    assert!(dirty.changed_paths(&committed)?.is_empty());
    let syntax_engine = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
        forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
            workers: 1,
            jobs: 1,
        }),
    ));
    let engine = forge_diff::engine::DiffEngine::new(
        std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
        syntax_engine.clone(),
        syntax_engine.pool(),
    );
    assert_eq!(
        checkpoint_diff(&objects, &repositories.reads, &engine, &dirty, &committed).await?,
        "",
        "committing identical bytes produced a phantom edit"
    );
    fs::write(repository.path().join("tracked.txt"), "changed content\n")?;
    let changed = checkpoint
        .capture(&objects, &repositories, "checks", 4)
        .await?;
    assert_eq!(committed.changed_paths(&changed)?, ["tracked.txt"]);
    Ok(())
}

/// Preserve line endings and the missing final newline across edits and deletion.
#[tokio::test]
async fn checkpoint_diff_preserves_exact_line_endings() -> Result<()> {
    let repository = repository();
    let data = Arc::new(tempfile::tempdir()?);
    let objects = ObjectStore::with_lease(Lease(data))?;
    let repositories = Arc::new(RepositoryStore::default());
    let checkpoint = GitCheckpoint::new(repository.path());
    let path = repository.path().join("forecast.txt");
    fs::write(&path, "east\r\nrain\r\n")?;
    let before = checkpoint.capture(&objects, &repositories, "weather", 1).await?;
    fs::write(&path, "east\r\nsun")?;
    let after = checkpoint.capture(&objects, &repositories, "weather", 2).await?;
    fs::remove_file(&path)?;
    let deleted = checkpoint.capture(&objects, &repositories, "weather", 3).await?;

    let pool = Arc::new(forge_syntax::workers::AnalysisPool::new(
        forge_syntax::workers::PoolLimits { workers: 1, jobs: 1 },
    ));
    let syntax = forge_syntax::syntax::SourceAnalysis::new(pool.clone());
    let cache = Arc::new(forge_diff::cache::AnalysisStore::new(Default::default()));
    let engine = forge_diff::engine::DiffEngine::new(cache, syntax, pool);
    let edit = checkpoint_diff(&objects, &repositories.reads, &engine, &before, &after).await?;
    assert!(edit.ends_with("@@ -1,2 +1,2 @@\n east\r\n-rain\r\n+sun\n\\ No newline at end of file\n"), "{edit}");
    let removal = checkpoint_diff(&objects, &repositories.reads, &engine, &after, &deleted).await?;
    assert!(removal.ends_with("+++ /dev/null\n@@ -1,2 +0,0 @@\n-east\r\n-sun\n\\ No newline at end of file\n"), "{removal}");
    Ok(())
}

/// Keep changes to file existence even when there are no lines to compare.
#[tokio::test]
async fn checkpoint_diff_preserves_empty_file_additions_and_deletions() -> Result<()> {
    let repository = repository();
    let data = Arc::new(tempfile::tempdir()?);
    let objects = ObjectStore::with_lease(Lease(Arc::clone(&data)))?;
    let repositories = Arc::new(RepositoryStore::default());
    let checkpoint = GitCheckpoint::new(repository.path());
    let before = checkpoint
        .capture(&objects, &repositories, "empty", 1)
        .await?;
    fs::write(repository.path().join("empty.txt"), "")?;
    let after = checkpoint
        .capture(&objects, &repositories, "empty", 2)
        .await?;
    let syntax_engine = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
        forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
            workers: 1,
            jobs: 1,
        }),
    ));
    let engine = forge_diff::engine::DiffEngine::new(
        std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
        syntax_engine.clone(),
        syntax_engine.pool(),
    );
    let addition = checkpoint_diff(&objects, &repositories.reads, &engine, &before, &after).await?;
    let deletion = checkpoint_diff(&objects, &repositories.reads, &engine, &after, &before).await?;
    assert!(addition.contains("new file mode 100644\n"), "{addition}");
    assert!(
        deletion.contains("deleted file mode 100644\n"),
        "{deletion}"
    );
    assert!(!addition.contains("@@") && !deletion.contains("@@"));
    Ok(())
}

/// Keep an executable-bit change on identical bytes as an explicit metadata change.
#[cfg(unix)]
#[tokio::test]
async fn checkpoint_diff_preserves_mode_only_changes() -> Result<()> {
    use std::os::unix::fs::PermissionsExt;

    let repository = repository();
    let data = Arc::new(tempfile::tempdir()?);
    let objects = ObjectStore::with_lease(Lease(Arc::clone(&data)))?;
    let repositories = Arc::new(RepositoryStore::default());
    let checkpoint = GitCheckpoint::new(repository.path());
    let before = checkpoint
        .capture(&objects, &repositories, "mode", 1)
        .await?;
    fs::set_permissions(
        repository.path().join("tracked.txt"),
        fs::Permissions::from_mode(0o755),
    )?;
    let after = checkpoint
        .capture(&objects, &repositories, "mode", 2)
        .await?;
    let syntax_engine = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
        forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
            workers: 1,
            jobs: 1,
        }),
    ));
    let engine = forge_diff::engine::DiffEngine::new(
        std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
        syntax_engine.clone(),
        syntax_engine.pool(),
    );
    let diff = checkpoint_diff(&objects, &repositories.reads, &engine, &before, &after).await?;
    assert!(
        diff.contains("old mode 100644\nnew mode 100755\n"),
        "{diff}"
    );
    assert!(!diff.contains("@@"));
    Ok(())
}

#[cfg(unix)]
#[tokio::test]
async fn raw_path_and_symlink_checkpoint_does_not_follow_external_content() {
    use std::os::unix::{ffi::OsStrExt, fs::symlink};
    let repository = repository();
    let root = repository.path();
    #[cfg(target_os = "macos")]
    let name = std::ffi::OsStr::from_bytes(b"raw-\xce\xbb");
    #[cfg(not(target_os = "macos"))]
    let name = std::ffi::OsStr::from_bytes(b"raw-\xff");
    fs::write(root.join(name), b"exact").unwrap();
    symlink("/outside/never-read", root.join("link")).unwrap();
    let data = Arc::new(tempfile::tempdir().unwrap());
    let objects = ObjectStore::with_lease(Lease(Arc::clone(&data))).unwrap();
    let captured = GitCheckpoint::new(root)
        .capture(
            &objects,
            &Arc::new(RepositoryStore::default()),
            "session",
            0,
        )
        .await
        .unwrap();
    let key = forge_git::checkpoint::path_key(name.as_bytes());
    assert_eq!(captured.read(&objects, &key).unwrap().unwrap(), b"exact");
    assert_eq!(
        captured.read(&objects, "link").unwrap().unwrap(),
        b"/outside/never-read"
    );
}

#[tokio::test]
async fn directory_replacement_does_not_capture_through_a_link() -> Result<()> {
    let workspace = CheckpointWorkspace::new();
    let root = workspace.directory.path();
    fs::create_dir(root.join("old"))?;
    fs::write(root.join("old/file"), "original")?;
    forge_git::test_support::stage_and_commit(root, &["old/file"], "directory");
    fs::rename(root.join("old"), root.join("new"))?;
    #[cfg(windows)]
    std::os::windows::fs::symlink_dir("new", root.join("old"))?;
    #[cfg(unix)]
    std::os::unix::fs::symlink("new", root.join("old"))?;
    let record = workspace.capture(1).await;
    assert_eq!(record.read(&workspace.store, "old/file")?, None);
    assert_eq!(record.read(&workspace.store, "old")?, Some(b"new".to_vec()));
    assert_eq!(
        record.read(&workspace.store, "new/file")?,
        Some(b"original".to_vec())
    );
    Ok(())
}

#[cfg(windows)]
#[tokio::test]
async fn restore_preserves_windows_link_kind_with_identical_dangling_targets() -> Result<()> {
    use std::os::windows::fs::{FileTypeExt, symlink_dir, symlink_file};

    let workspace = CheckpointWorkspace::new();
    let root = workspace.directory.path();
    let link = root.join("link");
    symlink_dir("absent", &link)?;
    let directory = workspace.capture(1).await;
    fs::remove_dir(&link)?;
    symlink_file("absent", &link)?;
    let file = workspace.capture(2).await;
    assert_ne!(directory.id, file.id);
    assert_eq!(directory.changed_paths(&file)?, ["link"]);
    assert_eq!(directory.captured_changes(&file)?, ["link"]);

    let mut preview = RestorePreview::prepare_in_repository(
        &workspace.store,
        root,
        &file,
        &directory,
        repository_id(root)?,
    )?;
    for directory_link in [true, false] {
        assert_eq!(preview.path.len(), 1);
        preview.save(&workspace.store)?;
        let saved = RestorePreview::load(&workspace.store, &preview.session_id, &preview.id)?;
        let journal = GitCheckpoint::new(root)
            .apply_preview(
                workspace.repositories.clone(),
                workspace.store.clone(),
                saved,
                false,
            )
            .await?;
        let kind = fs::symlink_metadata(&link)?.file_type();
        assert_eq!(kind.is_symlink_dir(), directory_link);
        assert_eq!(kind.is_symlink_file(), !directory_link);
        assert_eq!(fs::read_link(&link)?, Path::new("absent"));
        assert!(!root.join("absent").exists());
        preview = journal.reverse(&workspace.store)?;
    }
    Ok(())
}

#[cfg(windows)]
#[tokio::test]
async fn tracked_link_kind_invalidates_checkpoint_reuse() -> Result<()> {
    use std::os::windows::fs::{symlink_dir, symlink_file};
    let workspace = CheckpointWorkspace::new();
    let root = workspace.directory.path();
    let link = root.join("tracked-link");
    git(root, &["config", "core.symlinks", "true"]);
    symlink_dir("absent", &link)?;
    git(root, &["add", "tracked-link"]);
    git(root, &["commit", "-qm", "track link"]);
    let directory = workspace.capture(1).await;
    assert!(directory.file.iter().any(|file| file.directory_link));
    fs::remove_dir(&link)?;
    symlink_file("absent", &link)?;
    let file = workspace.capture(2).await;
    assert_eq!(directory.captured_changes(&file)?, ["tracked-link"]);
    Ok(())
}

#[cfg(windows)]
#[test]
fn folder_checkpoint_stores_only_the_directory_link() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let data = Arc::new(tempfile::tempdir()?);
    let objects = ObjectStore::with_lease(Lease(data.clone()))?;
    let target = tempfile::tempdir()?;
    fs::write(target.path().join("outside"), "untouched")?;
    std::os::windows::fs::symlink_dir(target.path(), workspace.path().join("link"))?;
    let record = forge_checkpoint::capture_directory(
        workspace.path(),
        data.path(),
        &objects,
        "folder".into(),
        1,
    )?;
    assert_eq!(record.file.len(), 1);
    assert!(record.file[0].directory_link);
    Ok(())
}
