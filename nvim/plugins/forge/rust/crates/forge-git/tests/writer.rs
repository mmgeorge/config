use forge_diff::edit::{EditDirection, EditSelection};
use forge_diff::source::DocumentPair;
use forge_git::{
    RepositoryPath,
    mutation::{MutationScope, OperationId},
    repository::RepositoryState,
    store::RepositoryStore,
    test_support::{
        commit_index, git, head_commit, init_repository, set_config, set_identity, stage,
        stage_and_commit,
    },
    write_queue::OperationState,
    writer::{
        DiscardSource, GitWriteAction, GitWriteService, PatchDirection, PatchTarget, WriteOutcome,
        WriteTargetState,
    },
};
use std::{
    collections::HashSet,
    sync::{Arc, Mutex, OnceLock},
};

/// Collect the operation ID of each `forge::record` event under its event name.
#[derive(Default)]
struct RecordedEvents(Mutex<Vec<RecordedEvent>>);

#[derive(Default)]
struct RecordedEvent {
    name: String,
    operation: Option<u64>,
}

impl RecordedEvents {
    /// Install a process-wide subscriber because Git writes run on worker threads.
    fn install() -> &'static Self {
        static EVENTS: OnceLock<&'static RecordedEvents> = OnceLock::new();
        EVENTS.get_or_init(|| {
            let events: &'static RecordedEvents = Box::leak(Box::default());
            tracing::subscriber::set_global_default(events).unwrap();
            events
        })
    }

    fn count(&self, name: &str) -> usize {
        self.matching(|event| event.name == name)
    }

    /// Count the commands that changed the repository for one write.
    fn write_commands(&self, operation: OperationId) -> usize {
        self.matching(|event| {
            event.name == "git.write.command" && event.operation == Some(operation.value())
        })
    }

    fn matching(&self, matches: impl Fn(&RecordedEvent) -> bool) -> usize {
        let events = self.0.lock().unwrap();
        events.iter().filter(|event| matches(event)).count()
    }
}

impl tracing::Subscriber for &'static RecordedEvents {
    fn enabled(&self, metadata: &tracing::Metadata<'_>) -> bool {
        metadata.target() == "forge::record"
    }

    fn new_span(&self, _: &tracing::span::Attributes<'_>) -> tracing::span::Id {
        tracing::span::Id::from_u64(1)
    }

    fn record(&self, _: &tracing::span::Id, _: &tracing::span::Record<'_>) {}

    fn record_follows_from(&self, _: &tracing::span::Id, _: &tracing::span::Id) {}

    fn event(&self, event: &tracing::Event<'_>) {
        let mut recorded = RecordedEvent::default();
        event.record(&mut recorded);
        self.0.lock().unwrap().push(recorded);
    }

    fn enter(&self, _: &tracing::span::Id) {}

    fn exit(&self, _: &tracing::span::Id) {}
}

impl tracing::field::Visit for RecordedEvent {
    fn record_str(&mut self, field: &tracing::field::Field, value: &str) {
        if field.name() == "event_name" {
            self.name = value.into();
        }
    }

    fn record_u64(&mut self, field: &tracing::field::Field, value: u64) {
        if field.name() == "operation_id" {
            self.operation = Some(value);
        }
    }

    fn record_debug(&mut self, _: &tracing::field::Field, _: &dyn std::fmt::Debug) {}
}

async fn fixture() -> (
    tempfile::TempDir,
    Arc<RepositoryStore>,
    Arc<RepositoryState>,
    GitWriteService,
) {
    let directory = tempfile::tempdir().unwrap();
    init_repository(directory.path());
    set_identity(directory.path());
    set_config(directory.path(), "core", "autocrlf", "false");
    std::fs::write(directory.path().join("sample.txt"), "original\n").unwrap();
    stage_and_commit(directory.path(), &["sample.txt"], "initial");
    let store = Arc::new(RepositoryStore::default());
    let repository = store
        .open(directory.path().to_owned())
        .await
        .unwrap()
        .unwrap();
    let service = GitWriteService::new(Arc::clone(&store));
    (directory, store, repository, service)
}

fn path(name: &str) -> RepositoryPath {
    RepositoryPath::new(name.as_bytes().to_vec()).unwrap()
}

async fn run(
    service: &GitWriteService,
    repository: &Arc<RepositoryState>,
    action: GitWriteAction,
) -> Arc<WriteOutcome> {
    let intent = service
        .reserve_with_preconditions(Arc::clone(repository), action)
        .await
        .unwrap();
    service.submit(intent).unwrap().finish().await.unwrap()
}

#[tokio::test]
async fn commit_captures_index_after_earlier_staging() {
    let (directory, store, repository, service) = fixture().await;
    std::fs::write(
        directory.path().join("sample.txt"),
        "staged before commit capture\n",
    )
    .unwrap();
    let staged = service
        .reserve(
            Arc::clone(&repository),
            GitWriteAction::Stage {
                path: vec![path("sample.txt")],
            },
        )
        .unwrap();
    let capturing = service.reserve_with_preconditions(
        Arc::clone(&repository),
        GitWriteAction::Commit {
            message: "commit after optimistic stage".into(),
        },
    );
    tokio::pin!(capturing);
    let waiting = std::future::poll_fn(|context| {
        std::task::Poll::Ready(std::future::Future::poll(capturing.as_mut(), context).is_pending())
    })
    .await;
    assert!(
        waiting,
        "commit captured the index before earlier staging completed"
    );
    let outcome = service.submit(staged).unwrap().finish().await.unwrap();
    assert!(
        outcome
            .target
            .iter()
            .all(|target| target.state == WriteTargetState::Completed)
    );
    let intent = capturing.await.unwrap();
    let committed = service.submit(intent).unwrap().finish().await.unwrap();
    assert!(
        committed
            .target
            .iter()
            .all(|target| target.state == WriteTargetState::Completed),
        "{committed:?}"
    );
    assert_eq!(store.writes.state(committed.operation), None);
    assert_eq!(
        git(directory.path(), &["show", "HEAD:sample.txt"]),
        b"staged before commit capture\n"
    );
}

#[tokio::test]
async fn unverified_outcome_blocks_writes_until_read_only_reconciliation() {
    let (directory, store, repository, service) = fixture().await;
    let scope = MutationScope::Index(repository.identity.worktree.clone().unwrap());
    let operation = store.writes.admit(vec![scope.clone()]).unwrap();
    store
        .writes
        .start(operation)
        .unwrap()
        .unwrap()
        .finish_quarantined();
    store.writes.cancel(operation);
    assert_eq!(
        store.writes.state(operation),
        Some(OperationState::Quarantined)
    );
    assert!(
        service
            .reserve(
                Arc::clone(&repository),
                GitWriteAction::Stage {
                    path: vec![path("sample.txt")]
                }
            )
            .is_err()
    );
    service.reconcile(&repository).await.unwrap();
    assert!(store.writes.quarantined(&[scope]).is_empty());
    std::fs::write(
        directory.path().join("sample.txt"),
        "after reconciliation\n",
    )
    .unwrap();
    let outcome = run(
        &service,
        &repository,
        GitWriteAction::Stage {
            path: vec![path("sample.txt")],
        },
    )
    .await;
    assert!(
        outcome
            .target
            .iter()
            .all(|target| target.state == WriteTargetState::Completed)
    );
    assert_eq!(
        git(directory.path(), &["show", ":sample.txt"]),
        b"after reconciliation\n"
    );
}

/// Keep a large literal selection in one Git command and reconcile every selected path.
#[tokio::test]
async fn large_stage_and_unstage_use_one_command_per_selection() {
    let (directory, _, repository, service) = fixture().await;
    let events = RecordedEvents::install();
    let mut names: Vec<_> = (0..512).map(|id| format!("file-{id}")).collect();
    names.push("[x].txt".into());
    for name in &names {
        std::fs::write(directory.path().join(name), "selected\n").unwrap();
    }
    std::fs::write(directory.path().join("x.txt"), "not selected\n").unwrap();
    let selected: Vec<_> = names.iter().map(|name| path(name)).collect();
    let expected: HashSet<_> = selected.iter().collect();
    for action in [
        GitWriteAction::Stage {
            path: selected.clone(),
        },
        GitWriteAction::Unstage {
            path: selected.clone(),
        },
    ] {
        let stage = matches!(action, GitWriteAction::Stage { .. });
        let outcome = run(&service, &repository, action).await;
        assert_eq!(outcome.target.len(), selected.len());
        assert!(
            outcome
                .target
                .iter()
                .all(|target| target.state == WriteTargetState::Completed)
        );
        let settled_paths = &outcome.settled.as_ref().unwrap().path;
        assert_eq!(
            settled_paths
                .iter()
                .map(|entry| &entry.change.path)
                .collect::<HashSet<_>>(),
            expected
        );
        let staged = git(directory.path(), &["diff", "--cached", "--name-only", "-z"]);
        let staged: HashSet<_> = staged
            .split(|b| *b == 0)
            .filter(|name| !name.is_empty())
            .collect();
        if stage {
            assert_eq!(staged, selected.iter().map(RepositoryPath::raw).collect());
        } else {
            assert!(staged.is_empty());
        }
        assert_eq!(events.write_commands(outcome.operation), 1);
    }
}

/// Capture the index and HEAD once, then recheck the selected index entry just before `git apply`.
#[tokio::test]
async fn staging_one_line_captures_its_preconditions_once() {
    let (directory, _store, repository, service) = fixture().await;
    let events = RecordedEvents::install();
    let (old, new) = ("one\ntwo\nthree\n", "ONE\ntwo\nTHREE\n");
    std::fs::write(directory.path().join("sample.txt"), old).unwrap();
    stage(directory.path(), &["sample.txt"]);
    std::fs::write(directory.path().join("sample.txt"), new).unwrap();
    let intent = service
        .reserve(
            Arc::clone(&repository),
            GitWriteAction::Patch {
                direction: PatchDirection::Index {
                    before_exists: true,
                    after_exists: true,
                },
                target: patch_target(old, new, "ONE\ntwo\nthree\n", false),
            },
        )
        .unwrap();
    let before = events.count("git.process.started");
    let outcome = service.submit(intent).unwrap().finish().await.unwrap();
    assert_eq!(
        outcome.target[0].state,
        WriteTargetState::Completed,
        "{outcome:?}"
    );
    assert_eq!(events.count("git.process.started") - before, 5);
    assert_eq!(events.write_commands(outcome.operation), 1);
    assert_eq!(
        git(directory.path(), &["show", ":sample.txt"]),
        b"ONE\ntwo\nthree\n"
    );
}

#[tokio::test]
async fn whole_file_stage_completes_when_index_deletion_follows_source_capture() {
    let (directory, _, repository, service) = fixture().await;
    std::fs::write(directory.path().join("neighbor.txt"), "neighbor\n").unwrap();
    std::fs::remove_file(directory.path().join("sample.txt")).unwrap();
    let intent = service
        .reserve_with_preconditions(
            Arc::clone(&repository),
            GitWriteAction::Stage {
                path: vec![path("sample.txt"), path("neighbor.txt")],
            },
        )
        .await
        .unwrap();
    stage(directory.path(), &["sample.txt"]);
    let outcome = service.submit(intent).unwrap().finish().await.unwrap();
    assert!(
        outcome
            .target
            .iter()
            .all(|target| target.state == WriteTargetState::Completed),
        "{outcome:?}"
    );
    assert_eq!(
        git(directory.path(), &["diff", "--cached", "--name-status"]),
        b"A\tneighbor.txt\nD\tsample.txt\n"
    );
}

#[tokio::test]
async fn untracked_discard_deletes_only_captured_file() {
    let (directory, _, repository, service) = fixture().await;
    std::fs::write(directory.path().join("untracked.txt"), "discard\n").unwrap();
    let outcome = run(
        &service,
        &repository,
        GitWriteAction::Discard {
            source: DiscardSource::Index,
            path: vec![path("untracked.txt")],
        },
    )
    .await;
    assert_eq!(outcome.target[0].state, WriteTargetState::Completed);
    assert!(!directory.path().join("untracked.txt").exists());
    assert!(directory.path().join("sample.txt").exists());
}

#[tokio::test]
async fn failed_path_group_reconciles_every_target_without_claiming_partial_success() {
    let (directory, _, repository, service) = fixture().await;
    std::fs::write(directory.path().join("sample.txt"), "changed\n").unwrap();
    std::fs::write(directory.path().join(".gitignore"), "ignored.txt\n").unwrap();
    std::fs::write(directory.path().join("ignored.txt"), "ignored\n").unwrap();
    std::fs::write(directory.path().join("last.txt"), "last\n").unwrap();
    let outcome = run(
        &service,
        &repository,
        GitWriteAction::Stage {
            path: vec![path("sample.txt"), path("ignored.txt"), path("last.txt")],
        },
    )
    .await;
    assert!(
        outcome
            .target
            .iter()
            .all(|target| target.state == WriteTargetState::OutcomeUnknown)
    );
    assert!(outcome.settled.is_some());
    assert_eq!(
        git(directory.path(), &["show", ":sample.txt"]),
        b"changed\n"
    );
    assert_eq!(git(directory.path(), &["show", ":last.txt"]), b"last\n");
}

#[tokio::test]
async fn commit_captures_message_and_rejects_changed_staged_input() {
    let (directory, _, repository, service) = fixture().await;
    std::fs::write(directory.path().join("sample.txt"), "changed\n").unwrap();
    stage(directory.path(), &["sample.txt"]);
    let intent = service
        .reserve_with_preconditions(
            Arc::clone(&repository),
            GitWriteAction::Commit {
                message: "captured message\n\nbody\n".into(),
            },
        )
        .await
        .unwrap();
    std::fs::write(directory.path().join("sample.txt"), "new staged\n").unwrap();
    stage(directory.path(), &["sample.txt"]);
    let rejected = service.submit(intent).unwrap().finish().await.unwrap();
    assert_eq!(rejected.target[0].state, WriteTargetState::Rejected);
    let completed = run(
        &service,
        &repository,
        GitWriteAction::Commit {
            message: "captured message\n\nbody\n".into(),
        },
    )
    .await;
    assert_eq!(completed.target[0].state, WriteTargetState::Completed);
    assert_eq!(
        git(directory.path(), &["log", "-1", "--format=%B"]),
        b"captured message\n\nbody\n\n"
    );
}

#[tokio::test]
async fn publish_branch_rejects_head_changed_before_prepare() {
    let (directory, _, repository, service) = fixture().await;
    let captured = head_commit(directory.path()).to_string();
    commit_index(directory.path(), "after generation");
    let result = service
        .reserve_with_preconditions(
            Arc::clone(&repository),
            GitWriteAction::PublishBranch {
                name: "main".into(),
                expected_head: Some(captured),
            },
        )
        .await;
    let failure = match result {
        Ok(_) => panic!("stale generated HEAD was accepted"),
        Err(failure) => failure,
    };
    assert!(format!("{failure:#}").contains("publish HEAD changed after generation capture"));
}

#[tokio::test]
async fn whole_file_stage_accepts_large_sources_and_later_edits() {
    let (directory, _, repository, service) = fixture().await;
    let large = vec![b'x'; 9 * 1024 * 1024];
    std::fs::write(directory.path().join("large.bin"), &large).unwrap();
    let intent = service
        .reserve_with_preconditions(
            Arc::clone(&repository),
            GitWriteAction::Batch {
                action: vec![
                    GitWriteAction::Stage {
                        path: vec![path("large.bin")],
                    },
                    GitWriteAction::Stage {
                        path: vec![path("sample.txt")],
                    },
                ],
            },
        )
        .await
        .unwrap();
    std::fs::write(directory.path().join("sample.txt"), b"new index\n").unwrap();
    stage(directory.path(), &["sample.txt"]);
    std::fs::write(directory.path().join("sample.txt"), b"execution contents\n").unwrap();
    let outcome = service.submit(intent).unwrap().finish().await.unwrap();
    assert!(
        outcome
            .target
            .iter()
            .all(|target| target.state == WriteTargetState::Completed),
        "{outcome:?}"
    );
    assert_eq!(git(directory.path(), &["show", ":large.bin"]), large);
    assert_eq!(
        git(directory.path(), &["show", ":sample.txt"]),
        b"execution contents\n"
    );
}

fn patch_target(old: &str, new: &str, replacement: &str, reverse: bool) -> PatchTarget {
    use forge_syntax::source::{Representation, SourceVersion};
    let source = |text: &str| {
        SourceVersion::new(text.as_bytes().to_vec(), Representation::GitCanonical).unwrap()
    };
    let payload = (if reverse {
        DocumentPair::Both(source(replacement), source(new))
    } else {
        DocumentPair::Both(source(old), source(replacement))
    })
    .exact();
    let edit = EditSelection::capture(
        &payload,
        &payload
            .hunks()
            .iter()
            .map(|hunk| hunk.id)
            .collect::<Vec<_>>(),
        if reverse {
            EditDirection::Reverse
        } else {
            EditDirection::Forward
        },
    )
    .unwrap();
    PatchTarget {
        path: path("sample.txt"),
        source: DocumentPair::Both(source(old), source(new)),
        edit: Box::new(edit),
    }
}

#[tokio::test]
async fn patch_rejects_an_edit_against_the_wrong_side() {
    let (_directory, _, repository, service) = fixture().await;
    let old = "one\ntwo\nthree\nfour\nfive\n";
    let new = "ONE\ntwo\nthree\nfour\nFIVE\n";
    let target = patch_target(old, new, "ONE\ntwo\nthree\nfour\nfive\n", false);
    let error = service
        .reserve_with_preconditions(
            Arc::clone(&repository),
            GitWriteAction::Patch {
                direction: PatchDirection::Discard,
                target,
            },
        )
        .await
        .err()
        .unwrap();
    assert!(error.to_string().contains("source changed"), "{error:#}");
}

#[tokio::test]
async fn scoped_discard_validates_excluded_source_bytes_before_writing() {
    let (directory, _, repository, service) = fixture().await;
    let old = "public_before\nprivate_before\n";
    let new = "public_after\nprivate_after\n";
    std::fs::write(directory.path().join("sample.txt"), old).unwrap();
    stage(directory.path(), &["sample.txt"]);
    std::fs::write(directory.path().join("sample.txt"), new).unwrap();
    let target = patch_target(old, new, "public_before\nprivate_after\n", true);
    let intent = service
        .reserve_with_preconditions(
            Arc::clone(&repository),
            GitWriteAction::Patch {
                direction: PatchDirection::Discard,
                target,
            },
        )
        .await
        .unwrap();
    let external = "public_after\nprivate_external\n";
    std::fs::write(directory.path().join("sample.txt"), external).unwrap();
    let outcome = service.submit(intent).unwrap().finish().await.unwrap();
    assert_eq!(outcome.target[0].state, WriteTargetState::Rejected);
    assert_eq!(
        std::fs::read(directory.path().join("sample.txt")).unwrap(),
        external.as_bytes()
    );
    assert_eq!(
        git(directory.path(), &["show", ":sample.txt"]),
        old.as_bytes()
    );
}

#[tokio::test]
async fn directory_replacement_round_trips_through_selected_and_section_writes() {
    for link in [false, true] {
        let (directory, _store, repository, service) = fixture().await;
        let root = directory.path();
        set_config(root, "core", "symlinks", "true");
        std::fs::create_dir(root.join("old")).unwrap();
        std::fs::write(root.join("old/file"), "original").unwrap();
        stage_and_commit(root, &["old/file"], "directory");
        std::fs::rename(root.join("old"), root.join("new")).unwrap();
        let replace = || {
            if link {
                #[cfg(windows)]
                std::os::windows::fs::symlink_dir("new", root.join("old")).unwrap();
                #[cfg(unix)]
                std::os::unix::fs::symlink("new", root.join("old")).unwrap();
            } else {
                std::fs::write(root.join("old"), "replacement").unwrap();
            }
        };
        replace();
        let paths = vec![path("old"), path("old/file")];
        assert!(
            service
                .reserve_with_preconditions(
                    Arc::clone(&repository),
                    GitWriteAction::Stage {
                        path: vec![path("old")],
                    }
                )
                .await
                .is_err()
        );
        assert!(
            service
                .reserve_with_preconditions(
                    Arc::clone(&repository),
                    GitWriteAction::Discard {
                        path: vec![path("old/file")],
                        source: DiscardSource::Index,
                    }
                )
                .await
                .is_err()
        );
        let mut all = paths.clone();
        all.push(path("new/file"));
        for action in [
            GitWriteAction::Stage {
                path: paths.clone(),
            },
            GitWriteAction::Unstage {
                path: paths.clone(),
            },
            GitWriteAction::StageAll { path: all.clone() },
            GitWriteAction::UnstageAll { path: all },
            GitWriteAction::Discard {
                path: paths.iter().rev().cloned().collect(),
                source: DiscardSource::Index,
            },
        ] {
            let stage = matches!(
                action,
                GitWriteAction::Stage { .. } | GitWriteAction::StageAll { .. }
            );
            let outcome = run(&service, &repository, action).await;
            assert!(
                outcome
                    .target
                    .iter()
                    .all(|t| t.state == WriteTargetState::Completed),
                "{:?}",
                outcome.target
            );
            if stage {
                for name in ["old", "old/file"] {
                    assert!(
                        service
                            .reserve_with_preconditions(
                                Arc::clone(&repository),
                                GitWriteAction::Unstage {
                                    path: vec![path(name)],
                                }
                            )
                            .await
                            .is_err()
                    );
                }
            }
            assert_eq!(
                git(root, &["ls-files", "old"]),
                if stage {
                    b"old\n".as_slice()
                } else {
                    b"old/file\n"
                }
            );
            assert_eq!(std::fs::read(root.join("new/file")).unwrap(), b"original");
        }
        assert_eq!(std::fs::read(root.join("old/file")).unwrap(), b"original");
        std::fs::rename(root.join("old"), root.join("saved")).unwrap();
        replace();
        git(root, &["add", "--", "old"]);
        let outcome = run(
            &service,
            &repository,
            GitWriteAction::Discard {
                path: paths,
                source: DiscardSource::Head,
            },
        )
        .await;
        assert!(
            outcome
                .target
                .iter()
                .all(|t| t.state == WriteTargetState::Completed),
            "{:?}",
            outcome.target
        );
        assert_eq!(std::fs::read(root.join("old/file")).unwrap(), b"original");
        assert_eq!(git(root, &["ls-files", "old"]), b"old/file\n");
    }
}
