use forge_git::test_support as support;

use forge_git::{snapshot::LineStats, store::RepositoryStore};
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
    assert_eq!(timing.line_stats_detail.source_reads, 12);
    let repeated = repository.status_with_counts(&store).await.unwrap().timing;
    assert_eq!(repeated.line_stats_detail.compared_pairs, 0);
    assert_eq!(repeated.line_stats_detail.fast_count_pairs, 0);
    assert_eq!(repeated.line_stats_detail.count_cache_hits, 7);
    assert_eq!(repeated.line_stats_detail.source_reads, 0);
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
        file.change.staged_stats == LineStats::Lfs && file.change.unstaged_stats == LineStats::Lfs
    }));
}
