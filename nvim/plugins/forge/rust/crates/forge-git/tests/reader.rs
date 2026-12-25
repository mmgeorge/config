use forge_git::test_support as support;

use forge_git::{
    snapshot::{HeadState, PathState, WorktreeStamp},
    store::RepositoryStore,
};
use support::{init_repository, stage, stage_and_commit};

#[tokio::test]
async fn status_scans_read_unborn_then_born_head_and_distinct_sources() {
    let fixture = tempfile::tempdir().unwrap();
    let root = fixture.path();
    init_repository(root);
    let store = RepositoryStore::default();
    let repository = store.open(root.to_path_buf()).await.unwrap().unwrap();
    let unborn = repository.status_with_counts(&store).await.unwrap();
    assert!(
        matches!(&unborn.head, HeadState::Unborn { reference } if reference == b"refs/heads/main")
    );
    assert!(unborn.index.index.is_none());
    assert!(unborn.path.is_empty());
    std::fs::write(root.join("tracked"), "base\n").unwrap();
    stage_and_commit(root, &["tracked"], "base");
    std::fs::write(root.join("tracked"), "staged\n").unwrap();
    stage(root, &["tracked"]);
    std::fs::write(root.join("tracked"), "unstaged contents\n").unwrap();
    let (snapshot, paths) = tokio::join!(
        repository.status_with_counts(&store),
        repository.status_paths(&store),
    );
    let snapshot = snapshot.unwrap();
    let paths = paths.unwrap();
    assert_eq!(snapshot.generation, paths.generation);
    assert_eq!(snapshot.head, paths.head);
    assert_eq!(snapshot.path.len(), paths.path.len());
    assert_eq!(paths.timing.line_stats_detail.source_reads, 0);
    assert!(
        matches!(&snapshot.head, HeadState::Attached { reference, .. } if reference == b"refs/heads/main")
    );
    assert!(snapshot.index.index.is_some());
    assert_eq!(snapshot.path.len(), 1);
    let PathState::Tracked { head, index, .. } = &snapshot.path[0].change.state else {
        panic!()
    };
    assert_ne!(head.object, index.object);
    let WorktreeStamp::File(metadata) = &snapshot.path[0].worktree else {
        panic!()
    };
    assert_eq!(metadata.length, 18);
}
