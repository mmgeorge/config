use std::{sync::Arc, time::Duration};

use forge_buffer::{
    identity::{DocumentId, InputSequence, ViewId},
    patch::BufferSnapshot,
};
use forge_diff::engine::DiffEngine;
use forge_git::{store::RepositoryStore, writer::GitWriteService};

use forge_git::test_support::{init_repository, set_config, set_identity, stage_and_commit};

use crate::protocol::StatusFile;
use crate::{BodyState, StatusInput, StatusLocation, StatusSection, StatusService, StatusSnapshot};

pub(crate) async fn fixture() -> (
    tempfile::TempDir,
    StatusService,
    Arc<DiffEngine>,
    Arc<GitWriteService>,
) {
    let directory = tempfile::tempdir().unwrap();
    init_repository(directory.path());
    set_identity(directory.path());
    set_config(directory.path(), "core", "autocrlf", "false");
    std::fs::write(directory.path().join("sample.txt"), "old\n").unwrap();
    stage_and_commit(directory.path(), &["sample.txt"], "initial");
    std::fs::write(directory.path().join("sample.txt"), "new\n").unwrap();
    // The edit keeps the committed size, so a write within the commit's second leaves stat data
    // identical at whole-second precision and status can report the file clean. Moving its mtime
    // a full hour makes the modification visible to stat comparison on every run.
    std::fs::OpenOptions::new()
        .write(true)
        .open(directory.path().join("sample.txt"))
        .unwrap()
        .set_modified(std::time::SystemTime::now() + Duration::from_secs(3600))
        .unwrap();
    let store = Arc::new(RepositoryStore::default());
    let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
        forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
            workers: 4,
            jobs: 4,
        }),
    ));
    let diff = forge_diff::engine::DiffEngine::new(
        Arc::clone(&store.analysis),
        syntax.clone(),
        syntax.pool(),
    );
    let writer = Arc::new(GitWriteService::new(Arc::clone(&store)));
    let service = StatusService::new(store, Arc::clone(&diff), syntax, Arc::clone(&writer));
    (directory, service, diff, writer)
}

fn file<'a>(
    snapshot: &'a StatusSnapshot,
    filename: &str,
    section: Option<StatusSection>,
) -> &'a StatusFile {
    snapshot
        .file
        .iter()
        .find(|file| file.path == filename && section.is_none_or(|section| file.section == section))
        .unwrap()
}

fn captured(
    snapshot: &StatusSnapshot,
    location: StatusLocation,
    sequence: u64,
    action: &str,
) -> StatusInput {
    StatusInput {
        document: snapshot.document.clone(),
        revision: snapshot.revision,
        view: ViewId("window".into()),
        sequence: InputSequence(sequence),
        action: action.into(),
        location,
    }
}

pub(crate) fn input(
    snapshot: &StatusSnapshot,
    filename: &str,
    sequence: u64,
    action: &str,
) -> StatusInput {
    captured(
        snapshot,
        StatusLocation::File {
            id: file(snapshot, filename, None).id,
        },
        sequence,
        action,
    )
}

fn rows(body: &BufferSnapshot) -> Vec<&str> {
    body.block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect()
}

/// Keep genuine object-read failures terminal instead of repeatedly demanding the same broken source.
#[tokio::test]
async fn corrupt_body_source_remains_a_visible_terminal_failure() {
    let (directory, service, _, _) = fixture().await;
    let (snapshot, _) = service
        .open_with_view(
            DocumentId("failed-body".into()),
            directory.path().to_owned(),
            Default::default(),
        )
        .await
        .unwrap();
    let document_handle = service.get(&snapshot.document).unwrap();
    let (repository, object) = {
        let document = document_handle.lock().await;
        let record = &document.file.values().next().unwrap().record;
        let forge_git::snapshot::PathState::Tracked { index, .. } = &record.state else {
            panic!("fixture source must be tracked");
        };
        (Arc::clone(&document.repository), index.object.to_string())
    };
    let object_path = directory
        .path()
        .join(".git/objects")
        .join(&object[..2])
        .join(&object[2..]);
    let original = std::fs::read(&object_path).unwrap();
    std::fs::remove_file(&object_path).unwrap();
    std::fs::write(&object_path, b"invalid object").unwrap();
    repository.invalidate().unwrap();

    let failed = service
        .demand(input(&snapshot, "sample.txt", 1, "demand"))
        .await
        .unwrap();
    let BodyState::Failed(diagnostic) = &failed.state else {
        panic!("corrupt content must remain a failure: {:?}", failed.state);
    };
    assert!(!failed.more);
    assert_eq!(
        rows(failed.snapshot.as_ref().unwrap()),
        vec![diagnostic.as_str()]
    );
    std::fs::write(&object_path, original).unwrap();
    let retained = service
        .demand(input(&snapshot, "sample.txt", 2, "demand"))
        .await
        .unwrap();
    assert_eq!(retained.state, failed.state);
    assert!(!retained.more);
}

#[cfg(unix)]
#[tokio::test]
async fn symlinked_worktree_preserves_local_deleted_files_and_ignored_identity() {
    let (directory, service, _, _) = fixture().await;
    let storage = tempfile::tempdir().unwrap();
    let alias = storage.path().join("worktree-link");
    std::os::unix::fs::symlink(directory.path(), &alias).unwrap();
    let selected = vec![forge_git::RepositoryPath::new(b"sample.txt".to_vec()).unwrap()];
    crate::ignored::update(
        storage.path(),
        directory.path(),
        &Default::default(),
        &selected,
        true,
    )
    .unwrap();
    assert_eq!(
        crate::ignored::load(Some(storage.path()), &alias).unwrap(),
        selected.into_iter().collect(),
    );
    for deleted in [false, true] {
        if deleted {
            std::fs::remove_file(directory.path().join("sample.txt")).unwrap();
        }
        let snapshot = service
            .open_local_with_view(
                DocumentId(format!("linked-local-{deleted}")),
                alias.join("sample.txt"),
                Default::default(),
            )
            .await
            .unwrap();
        assert_eq!(snapshot.file.len(), 1);
        assert!(service.close(&snapshot.document));
    }
}

#[tokio::test]
async fn ignored_changes_preserve_git_file_labels() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    std::fs::remove_file(root.join("sample.txt")).unwrap();
    std::fs::write(root.join("new.txt"), "added\n").unwrap();
    let storage = tempfile::tempdir().unwrap();
    let paths = ["sample.txt", "new.txt"]
        .map(|path| forge_git::RepositoryPath::new(path.as_bytes().to_vec()).unwrap());
    crate::ignored::update(storage.path(), root, &Default::default(), &paths, true).unwrap();
    service
        .configure_ignored_directory(storage.path().to_owned())
        .unwrap();
    let (snapshot, _) = service
        .open_with_view(
            DocumentId("ignored-labels".into()),
            root.to_owned(),
            Default::default(),
        )
        .await
        .unwrap();
    for (path, change, label) in [
        ("sample.txt", "deleted", "Deleted"),
        ("new.txt", "added", "New"),
    ] {
        let record = file(&snapshot, path, Some(StatusSection::Ignored));
        assert_eq!(record.change, change, "{path}");
        assert_eq!(record.header[0].text, label, "{path}");
    }
}

#[tokio::test]
async fn stale_ignore_rejects_changed_sources_and_does_not_relax_discard() {
    let (directory, service, _, _) = fixture().await;
    let storage = tempfile::tempdir().unwrap();
    service
        .configure_ignored_directory(storage.path().to_owned())
        .unwrap();
    let (opened, _) = service
        .open_with_view(
            DocumentId("changed-ignore".into()),
            directory.path().to_owned(),
            Default::default(),
        )
        .await
        .unwrap();
    let ignore = input(&opened, "sample.txt", 1, "ignore");
    let discard = input(&opened, "sample.txt", 2, "discard");
    std::fs::write(
        directory.path().join("sample.txt"),
        "changed after capture\n",
    )
    .unwrap();
    service.refresh(&opened.document).await.unwrap();
    let error = match service.act(ignore, None).await {
        Err(error) => error,
        Ok(_) => panic!("changed source must not be silently ignored"),
    };
    assert!(
        error
            .to_string()
            .contains("selected file changed during refresh"),
        "{error}"
    );
    let error = match service.act(discard, None).await {
        Err(error) => error,
        Ok(_) => panic!("stale discard must remain rejected"),
    };
    assert!(error.to_string().contains("stale revision"), "{error}");
    assert!(
        crate::ignored::load(Some(storage.path()), directory.path())
            .unwrap()
            .is_empty()
    );
    assert_eq!(
        std::fs::read(directory.path().join("sample.txt")).unwrap(),
        b"changed after capture\n"
    );
}
