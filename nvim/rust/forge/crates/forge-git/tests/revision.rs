use forge_git::test_support as support;

use forge_git::{
    RepositoryPath,
    repository::RepositoryState,
    revision::{
        RevisionOrigin,
        call_diff::Snapshot,
        comparison::{ComparisonObservation, ComparisonRequest, observe},
        resolve_file,
    },
    store::RepositoryStore,
};
use std::{fs, path::Path, sync::Arc};
use support::git;

#[tokio::test]
async fn status_calls_track_project_configuration_and_skip_unrelated_json() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    support::init_repository(root);
    fs::create_dir(root.join("web")).unwrap();
    fs::write(root.join("web/tsconfig.app.json"), "{}").unwrap();
    support::stage_and_commit(root, &["web/tsconfig.app.json"], "base");
    let config = r#"{"compilerOptions":{"strict":true}}"#;
    fs::write(root.join("web/tsconfig.app.json"), config).unwrap();
    fs::write(root.join("web/jsconfig.json"), "{}").unwrap();
    fs::write(root.join("web/settings.json"), "{}").unwrap();
    let store = Arc::new(RepositoryStore::default());
    let repository = store.open(root.join("web")).await.unwrap().unwrap();
    let snapshot = Snapshot::status(store, repository).await.unwrap();
    assert_eq!(snapshot.root().canonicalize().unwrap(), root.canonicalize().unwrap());
    let path = "web/tsconfig.app.json";
    assert_ne!(snapshot.base[path], snapshot.index[path]);
    let current = snapshot.read(snapshot.index[path]).await.unwrap();
    assert_eq!(current.text(), config);
    assert!(snapshot.index.contains_key("web/jsconfig.json"));
    assert!(!snapshot.index.contains_key("web/settings.json"));
    fs::remove_file(root.join(path)).unwrap();
    assert!(snapshot.verify().await.is_err());
}

#[tokio::test]
async fn branch_and_commit_calls_pin_manifests_and_locks_outside_file_scope() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    support::init_repository(root);
    fs::create_dir(root.join("app")).unwrap();
    let paths = [
        "main.ts", "Cargo.toml", "Cargo.lock", "app/package.json", "app/package-lock.json",
        "app/npm-shrinkwrap.json", "app/pnpm-lock.yaml", "app/yarn.lock",
    ];
    let stage = |value: &str| {
        for path in paths {
            fs::write(root.join(path), value).unwrap();
        }
        support::stage(root, &paths);
    };
    stage("before");
    let base = support::commit_index(root, "base");
    stage("after");
    let (store, repository, observation) = branch_review(root).await;
    let branch = capture(store.clone(), repository.clone(), &observation).await.unwrap();
    let head = support::commit_index(root, "updated");
    let commits = Snapshot::commits(store, repository, base, head).await.unwrap();
    for path in paths {
        assert_ne!(branch.base[path], branch.index[path]);
        assert_eq!(commits.base[path], branch.base[path]);
        assert_eq!(commits.index[path], branch.index[path]);
    }
}

#[tokio::test]
async fn status_calls_pin_working_sources_over_the_index_and_detect_later_edits() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    support::init_repository(root);
    fs::write(root.join("main.ts"), "before()").unwrap();
    support::stage_and_commit(root, &["main.ts"], "base");
    fs::write(root.join("main.ts"), "staged()").unwrap();
    fs::write(root.join("added.ts"), "added()").unwrap();
    support::stage(root, &["main.ts", "added.ts"]);
    fs::write(root.join("main.ts"), "working()").unwrap();
    fs::write(root.join("new.ts"), "untracked()").unwrap();
    let store = Arc::new(RepositoryStore::default());
    let repository = store.open(root.to_path_buf()).await.unwrap().unwrap();
    let snapshot = Snapshot::status(store, repository).await.unwrap();
    fs::write(root.join("main.ts"), "editedLater()").unwrap();
    assert!(snapshot.verify().await.is_err());
    let old = snapshot.read(snapshot.base["main.ts"]).await.unwrap();
    assert_eq!(old.text(), "before()");
    for (path, expected) in [
        ("main.ts", "working()"),
        ("added.ts", "added()"),
        ("new.ts", "untracked()"),
    ] {
        assert_eq!(snapshot.read(snapshot.index[path]).await.unwrap().text(), expected);
    }
}

#[tokio::test]
async fn status_calls_capture_untracked_sources_in_an_unborn_checkout() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    support::init_repository(root);
    fs::write(root.join("caller.ts"), "run()").unwrap();
    fs::write(root.join("image.bin"), [0u8, 1]).unwrap();
    let store = Arc::new(RepositoryStore::default());
    let repository = store.open(root.to_path_buf()).await.unwrap().unwrap();
    let snapshot = Snapshot::status(store, repository).await.unwrap();
    assert!(snapshot.base.is_empty());
    assert!(snapshot.index.contains_key("caller.ts"));
    assert!(!snapshot.index.contains_key("image.bin"));
    assert!(snapshot.diagnostics.is_empty());
    snapshot.verify().await.unwrap();
    fs::remove_file(root.join("caller.ts")).unwrap();
    assert!(snapshot.verify().await.is_err());
}

#[tokio::test]
async fn commit_calls_follow_exact_moves_and_ignore_checkout_changes() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    support::init_repository(root);
    fs::write(root.join("old.ts"), "run()").unwrap();
    let base = support::stage_and_commit(root, &["old.ts"], "base");
    support::move_tracked(root, "old.ts", "new.ts");
    let head = support::commit_index(root, "move");
    let store = Arc::new(RepositoryStore::default());
    let repository = store.open(root.to_path_buf()).await.unwrap().unwrap();
    let snapshot = Snapshot::commits(store, repository, base, head).await.unwrap();
    fs::write(root.join("new.ts"), "other()").unwrap();
    support::stage_and_commit(root, &["new.ts"], "later");
    snapshot.verify().await.unwrap();
    assert_eq!(snapshot.renames["old.ts"], "new.ts");
    assert_eq!(snapshot.base["old.ts"], snapshot.index["new.ts"]);
    let source = snapshot.read(snapshot.index["new.ts"]).await.unwrap();
    assert_eq!(source.text(), "run()");
}

#[tokio::test]
async fn call_snapshot_keeps_dependencies_and_renames_outside_the_selected_file() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    support::init_repository(root);
    fs::create_dir(root.join("src")).unwrap();
    fs::write(root.join("src/old.ts"), "export function run() {}").unwrap();
    fs::write(root.join("main.ts"), "run()").unwrap();
    support::stage_and_commit(root, &["src/old.ts", "main.ts"], "base");
    support::move_tracked(root, "src/old.ts", "src/new.ts");
    fs::write(root.join("main.ts"), "other()").unwrap();
    support::stage(root, &["main.ts"]);
    let (store, repository, observation) = branch_review(root).await;
    assert_eq!(observation.path.len(), 1);
    assert_eq!(observation.renames["src/old.ts"], "src/new.ts");
    let snapshot = capture(store, repository, &observation).await.unwrap();
    assert_eq!(snapshot.base["src/old.ts"], snapshot.index["src/new.ts"]);
    fs::write(root.join("main.ts"), "unstaged()").unwrap();
    snapshot.verify().await.unwrap();
    let old = snapshot.read(snapshot.base["main.ts"]).await.unwrap();
    let new = snapshot.read(snapshot.index["main.ts"]).await.unwrap();
    assert_eq!(old.text(), "run()");
    assert_eq!(new.text(), "other()");
}

#[tokio::test]
async fn call_snapshot_rejects_a_stale_index_and_preserves_the_captured_blob() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    support::init_repository(root);
    fs::write(root.join("main.ts"), "original()").unwrap();
    support::stage_and_commit(root, &["main.ts"], "base");
    let (store, repository, observation) = branch_review(root).await;
    let snapshot = capture(Arc::clone(&store), Arc::clone(&repository), &observation)
        .await
        .unwrap();
    fs::write(root.join("main.ts"), "changed()").unwrap();
    support::stage(root, &["main.ts"]);
    assert!(snapshot.verify().await.is_err());
    assert!(capture(store, repository, &observation).await.is_err());
    let source = snapshot.read(snapshot.index["main.ts"]).await.unwrap();
    assert_eq!(source.text(), "original()");
}

#[tokio::test]
async fn call_snapshot_excludes_unmerged_paths_and_rejects_a_different_checkout() {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    support::init_repository(root);
    fs::write(root.join("main.ts"), "original()").unwrap();
    support::stage_and_commit(root, &["main.ts"], "base");
    support::create_branch(root, "other");
    support::stage_conflict(root, "main.ts", b"original()", b"ours()", b"theirs()");
    let (store, repository, observation) = branch_review(root).await;
    let snapshot = capture(store, repository, &observation).await.unwrap();
    assert!(!snapshot.index.contains_key("main.ts"));
    assert!(!snapshot.base.contains_key("main.ts"));
    assert_eq!(snapshot.diagnostics, ["Unmerged index path main.ts"]);
    snapshot.verify().await.unwrap();
    support::set_head_branch(root, "other");
    assert!(snapshot.verify().await.is_err());
}

async fn branch_review(
    root: &Path,
) -> (Arc<RepositoryStore>, Arc<RepositoryState>, ComparisonObservation) {
    let store = Arc::new(RepositoryStore::default());
    let repository = store.open(root.to_path_buf()).await.unwrap().unwrap();
    let request = ComparisonRequest {
        reference: "HEAD".into(),
        head: None,
        worktree: true,
        path: Some(RepositoryPath::new(b"main.ts".to_vec()).unwrap()),
    };
    let observation = observe(&store, Arc::clone(&repository), request)
        .await
        .unwrap()
        .value;
    (store, repository, observation)
}

async fn capture(
    store: Arc<RepositoryStore>,
    repository: Arc<RepositoryState>,
    observation: &ComparisonObservation,
) -> forge_git::error::Result<Snapshot> {
    Snapshot::capture(
        store,
        repository,
        observation.commit,
        observation.index_stamp.clone().unwrap(),
        observation.checkout.clone().unwrap(),
    )
    .await
}

#[tokio::test]
async fn file_revision_resolves_commit_and_index_without_starting_git() {
    let fixture = tempfile::tempdir().unwrap();
    let root = fixture.path();
    git(root, &["init", "--quiet"]);
    git(root, &["config", "user.email", "fixture@example.test"]);
    git(root, &["config", "user.name", "Fixture"]);
    fs::create_dir(root.join("nested")).unwrap();
    fs::write(root.join("nested/file.txt"), b"committed\n").unwrap();
    git(root, &["add", "nested/file.txt"]);
    git(root, &["commit", "--quiet", "-m", "initial"]);
    let original = git(root, &["rev-parse", "HEAD:nested/file.txt"]);
    fs::write(root.join("nested/file.txt"), b"staged\n").unwrap();
    git(root, &["add", "nested/file.txt"]);
    let staged = git(root, &["rev-parse", ":0:nested/file.txt"]);

    let store = RepositoryStore::default();
    let repository = store.open(root.to_path_buf()).await.unwrap().unwrap();
    let path = RepositoryPath::new(b"nested/file.txt".to_vec()).unwrap();
    let commit = resolve_file(&store, repository.clone(), "HEAD".into(), path.clone())
        .await
        .unwrap()
        .value;
    assert!(matches!(commit.origin, RevisionOrigin::Commit(_)));
    assert_eq!(commit.blob.to_string().as_bytes(), original.trim_ascii());
    let index = resolve_file(&store, repository.clone(), ":0".into(), path.clone())
        .await
        .unwrap()
        .value;
    assert!(matches!(index.origin, RevisionOrigin::Index));
    assert_eq!(index.blob.to_string().as_bytes(), staged.trim_ascii());
    let missing = resolve_file(
        &store,
        repository,
        "HEAD".into(),
        RepositoryPath::new(b"missing.txt".to_vec()).unwrap(),
    )
    .await
    .err()
    .unwrap();
    assert!(missing.to_string().contains("revision file is unavailable"));
}
