use forge_git::test_support as support;

use std::sync::Arc;

use forge_git::{snapshot::LineStats, store::RepositoryStore};
use forge_syntax::workers::WorkPriority;
use support::{
    commit_index, init_repository, move_tracked, set_config, set_identity, stage, stage_all,
};

fn fixture() -> tempfile::TempDir {
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    init_repository(root);
    set_config(root, "core", "autocrlf", "false");
    set_config(root, "core", "safecrlf", "false");
    set_identity(root);
    for name in ["staged", "unstaged", "both", "deleted", "renamed"] {
        std::fs::write(root.join(name), "original\n").unwrap();
    }
    stage_all(root);
    commit_index(root, "base");
    directory
}

fn changed_sides() -> tempfile::TempDir {
    let directory = fixture();
    let root = directory.path();
    for name in ["staged", "both"] {
        std::fs::write(root.join(name), "original\nstaged\n").unwrap();
        stage(root, &[name]);
    }
    std::fs::write(root.join("both"), "original\nstaged\nworktree\n").unwrap();
    std::fs::write(root.join("unstaged"), "original\nworktree\n").unwrap();
    std::fs::remove_file(root.join("deleted")).unwrap();
    move_tracked(root, "renamed", "destination");
    std::fs::write(root.join("untracked"), "first\r\nlast").unwrap();
    directory
}

#[tokio::test]
async fn counts_only_changed_sides_and_reuses_them_without_reading_sources() {
    let directory = changed_sides();
    let root = directory.path();
    let store = RepositoryStore::default();
    let repository = store.open(root.to_path_buf()).await.unwrap().unwrap();
    let snapshot = repository.status_with_counts(&store).await.unwrap();
    let timing = &snapshot.timing;
    let find = |name: &str| {
        snapshot
            .path
            .iter()
            .find(|path| path.change.path.raw() == name.as_bytes())
            .unwrap()
    };
    let added = LineStats::Exact {
        added: 1,
        deleted: 0,
    };
    assert_eq!(find("staged").change.staged_stats, added);
    assert_eq!(find("staged").change.unstaged_stats, LineStats::Unknown);
    assert_eq!(find("unstaged").change.unstaged_stats, added);
    assert_eq!(find("unstaged").change.staged_stats, LineStats::Unknown);
    assert_eq!(find("both").change.staged_stats, added);
    assert_eq!(find("both").change.unstaged_stats, added);
    assert_eq!(
        find("deleted").change.unstaged_stats,
        LineStats::Exact {
            added: 0,
            deleted: 1
        }
    );
    assert_eq!(
        find("destination").change.staged_stats,
        LineStats::Exact {
            added: 0,
            deleted: 0
        }
    );
    assert_eq!(
        find("untracked").change.unstaged_stats,
        LineStats::Exact {
            added: 2,
            deleted: 0
        }
    );
    assert_eq!(timing.line_stats_detail.unchanged_side_pairs, 0);
    assert_eq!(timing.line_stats_detail.source_reads, 12);
    let repeated = repository.status_with_counts(&store).await.unwrap().timing;
    assert_eq!(repeated.line_stats_detail.compared_pairs, 0);
    assert_eq!(repeated.line_stats_detail.fast_count_pairs, 0);
    assert_eq!(repeated.line_stats_detail.cache_hits, 7);
    assert_eq!(repeated.line_stats_detail.count_cache_hits, 7);
    assert_eq!(repeated.line_stats_detail.source_reads, 0);
}

#[tokio::test]
async fn display_reuses_the_worktree_analysis_until_the_source_changes() {
    let directory = fixture();
    let root = directory.path();
    std::fs::write(root.join("both"), "original\nstaged\n").unwrap();
    stage(root, &["both"]);
    std::fs::write(root.join("both"), "original\nstaged\nworktree\n").unwrap();
    let store = RepositoryStore::default();
    let repository = store.open(root.to_path_buf()).await.unwrap().unwrap();
    let snapshot = repository.status_with_counts(&store).await.unwrap();
    let both = snapshot
        .path
        .iter()
        .find(|path| path.change.path.raw() == b"both")
        .unwrap();
    let prepared = both.analysis[0].as_ref().unwrap();
    let retained = prepared.load(&repository, &store).await.unwrap().unwrap();
    assert_eq!(
        retained.source().new_side().bytes(),
        b"original\nstaged\nworktree\n"
    );
    let syntax_engine = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits { workers: 1, jobs: 1 })));
    let engine = forge_diff::engine::DiffEngine::new(Arc::clone(&store.analysis), syntax_engine.clone(), syntax_engine.pool(), 1);
    let displayed = retained.source().clone().prepare(&engine, [None, None]).analyze_one(WorkPriority::Visible)
        .await
        .unwrap();
    assert!(std::ptr::eq(&*retained, &*displayed));
    std::fs::write(root.join("both"), "changed after snapshot\n").unwrap();
    assert!(prepared.load(&repository, &store).await.unwrap().is_none());
}

#[tokio::test]
async fn recreation_and_repository_invalidation_retire_prepared_analysis() {
    let directory = changed_sides();
    let root = directory.path();
    let store = RepositoryStore::default();
    let repository = store.open(root.to_path_buf()).await.unwrap().unwrap();
    let snapshot = repository.status_with_counts(&store).await.unwrap();
    let find = |name: &str| {
        snapshot
            .path
            .iter()
            .find(|path| path.change.path.raw() == name.as_bytes())
            .unwrap()
    };
    std::fs::write(root.join("deleted"), "recreated\n").unwrap();
    assert!(
        find("deleted").analysis[0]
            .as_ref()
            .unwrap()
            .load(&repository, &store)
            .await
            .unwrap()
            .is_none()
    );
    repository.invalidate().unwrap();
    assert!(
        find("staged").analysis[1]
            .as_ref()
            .unwrap()
            .load(&repository, &store)
            .await
            .unwrap()
            .is_none()
    );
}

/// Skip LFS before source acquisition, even if a previous count cached the same objects.
#[tokio::test]
async fn lfs_attributes_skip_cached_counts_and_all_source_reads() {
    let directory = fixture();
    let root = directory.path();
    std::fs::write(root.join("both"), "staged change\n").unwrap();
    stage(root, &["both"]);
    std::fs::write(root.join("both"), "hydrated worktree edit\n").unwrap();
    std::fs::write(root.join("untracked"), b"\0binary asset").unwrap();
    let store = RepositoryStore::default();
    let repository = store.open(root.to_owned()).await.unwrap().unwrap();
    let before = repository.status_with_counts(&store).await.unwrap().timing;
    assert!(before.line_stats_detail.source_reads > 0);

    std::fs::create_dir_all(root.join(".git/info")).unwrap();
    std::fs::write(
        root.join(".git/info/attributes"),
        "both filter=lfs -text\nuntracked filter=lfs -text\n",
    )
    .unwrap();
    let snapshot = repository.status_with_counts(&store).await.unwrap();
    let timing = &snapshot.timing;
    assert_eq!(snapshot.path.len(), 2);
    assert_eq!(timing.line_stats_detail.source_reads, 0);
    assert_eq!(timing.line_stats_detail.skipped_pairs, 3);
    assert!(snapshot.path.iter().all(|file| {
        file.change.staged_stats == LineStats::Lfs
            && file.change.unstaged_stats == LineStats::Lfs
            && file.analysis.iter().all(Option::is_none)
    }));
}

#[tokio::test]
async fn retained_worktree_analysis_rejects_changed_configuration_attributes_and_index() {
    for change in ["configuration", "attributes", "index"] {
        let directory = fixture();
        let root = directory.path();
        std::fs::write(root.join("unstaged"), "original\nnew\n").unwrap();
        let store = RepositoryStore::default();
        let repository = store.open(root.to_path_buf()).await.unwrap().unwrap();
        let snapshot = repository.status_with_counts(&store).await.unwrap();
        let prepared = snapshot.path[0].analysis[0].as_ref().unwrap();
        assert!(prepared.load(&repository, &store).await.unwrap().is_some());
        match change {
            "configuration" => {
                set_config(root, "core", "autocrlf", "true");
            }
            "attributes" => {
                std::fs::write(root.join(".git/info/attributes"), "unstaged -text\n").unwrap();
            }
            "index" => {
                stage(root, &["unstaged"]);
            }
            _ => unreachable!(),
        }
        assert!(
            prepared.load(&repository, &store).await.unwrap().is_none(),
            "{change}"
        );
    }
}
