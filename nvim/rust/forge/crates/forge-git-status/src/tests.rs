use std::{future::Future, sync::Arc, time::Duration};

use forge_buffer::{
    block::TextPosition,
    identity::{DocumentId, InputSequence, ViewId},
    patch::BufferSnapshot,
};
use forge_diff::engine::DiffEngine;
use forge_git::{store::RepositoryStore, writer::GitWriteService};
use forge_syntax::syntax::SourceAnalysis;

use forge_git::test_support::{
    head_commit, init_repository, lfs_pointer, set_config, set_identity, stage, stage_and_commit,
};

use crate::protocol::{StatusFile, StatusStatistics};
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
    let diff = DiffEngine::with_cache(Arc::clone(&store.analysis), 4);
    let syntax = SourceAnalysis::new(diff.analysis_pool());
    let writer = Arc::new(GitWriteService::new(Arc::clone(&store)));
    let service = StatusService::new(store, Arc::clone(&diff), syntax, Arc::clone(&writer));
    (directory, service, diff, writer)
}

/// Publish only the selected path when moving it into a populated section.
#[tokio::test]
async fn writes_to_large_sections_emit_only_affected_handles() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let names: Vec<_> = (0..256).map(|i| format!("other-{i:03}.txt")).collect();
    for name in &names {
        std::fs::write(root.join(name), "other\n").unwrap();
    }
    stage(root, &names.iter().map(String::as_str).collect::<Vec<_>>());
    let doc = DocumentId("sparse-writes".into());
    let mut snapshot = service.open(doc.clone(), root.to_owned()).await.unwrap();
    let mut events = service.subscribe_updates();
    for (sequence, action) in [(1, "stage"), (2, "unstage")] {
        let crate::service::StatusAction::Accepted(accepted, ticket) = service
            .act(input(&snapshot, "sample.txt", sequence, action), None)
            .await
            .unwrap()
        else {
            panic!("missing prediction")
        };
        let delta = &accepted.update.delta;
        assert_eq!(delta.removed.len(), 1);
        assert_eq!(delta.file.len(), 1);
        assert_eq!(delta.file[0].path, "sample.txt");
        assert!(delta.section.is_empty());
        assert_eq!(
            delta
                .section_edit
                .iter()
                .map(|edit| edit.file.len())
                .sum::<usize>(),
            1
        );
        ticket.finish().await.unwrap();
        let trace = serde_json::to_value(service.store.writes.trace(None)).unwrap();
        for (phase, metric) in [
            ("status_prediction", "admission_before_prediction"),
            ("accepted", "reconcile_paths"),
            ("settling_paths", "group_validation"),
            ("settling_paths", "bulk_git_command"),
            ("paths_observed", "settlement_read"),
            ("settled", "projection"),
        ] {
            assert!(
                trace["events"].as_array().unwrap().iter().any(|entry| {
                    entry["operation_id"] == accepted.operation_id
                        && entry["phase"] == phase
                        && entry["timing_us"][metric].is_number()
                }),
                "missing {phase}:{metric}"
            );
        }
        loop {
            let event = events.try_recv().expect("missing settlement");
            if event.phase == "settled" && event.operation_id == accepted.operation_id {
                assert!(
                    event
                        .delta
                        .file
                        .iter()
                        .all(|file| file.path == "sample.txt")
                );
                assert!(event.delta.section.is_empty());
                assert!(
                    event
                        .delta
                        .section_edit
                        .iter()
                        .all(|edit| edit.file.len() <= 1)
                );
                break;
            }
        }
        snapshot = service.snapshot(&doc).await.unwrap();
    }
    let crate::service::StatusAction::Write(ticket) = service
        .act(input(&snapshot, "sample.txt", 3, "discard"), None)
        .await
        .unwrap()
    else {
        panic!("missing discard ticket")
    };
    let outcome = ticket.finish().await.unwrap();
    let delta = service
        .discard_settlement(&doc, snapshot.revision, &outcome)
        .await
        .unwrap()
        .expect("verified discard");
    assert_eq!(delta.removed, vec![file(&snapshot, "sample.txt", None).id]);
    assert!(delta.file.is_empty() && delta.section.is_empty());
    assert_eq!(delta.section_edit.len(), 1);
    assert!(
        service
            .discard_settlement(&doc, snapshot.revision, &outcome)
            .await
            .unwrap()
            .is_none()
    );
    let settled = service.snapshot(&doc).await.unwrap();
    assert_eq!(settled.file.len(), names.len());
    assert_eq!(std::fs::read(root.join("sample.txt")).unwrap(), b"old\n");
}

/// Apply contiguous dense splices in their base section coordinates and preserve neighboring rows.
#[tokio::test]
async fn dense_section_moves_publish_contiguous_splices() {
    let (directory, service, _, _) = fixture().await;
    for i in 0..128 {
        std::fs::write(directory.path().join(format!("{i:03}.txt")), "change\n").unwrap();
    }
    let id = DocumentId("dense-move".into());
    let mut snapshot = service
        .open(id.clone(), directory.path().to_owned())
        .await
        .unwrap();
    for (sequence, section, action) in [
        (1, StatusSection::Unstaged, "stage"),
        (2, StatusSection::Staged, "unstage"),
    ] {
        let crate::service::StatusAction::Accepted(accepted, ticket) = service
            .act(
                captured(
                    &snapshot,
                    StatusLocation::Section { section },
                    sequence,
                    action,
                ),
                None,
            )
            .await
            .unwrap()
        else {
            panic!("missing prediction")
        };
        let next = service.snapshot(&id).await.unwrap();
        assert!(accepted.update.delta.file.is_empty());
        assert_eq!(accepted.update.delta.moved.len(), snapshot.file.len());
        for &(old, new, to) in &accepted.update.delta.moved {
            let previous = snapshot.file.iter().find(|f| f.id == old).unwrap();
            let current = next.file.iter().find(|f| f.id == new).unwrap();
            assert_eq!(previous.path, current.path);
            assert_eq!((current.generation, current.section), (1, to));
        }
        let mut membership: std::collections::HashMap<_, _> = snapshot
            .section
            .iter()
            .map(|s| (s.kind, s.file.clone()))
            .collect();
        for edit in accepted.update.delta.section_edit.iter().rev() {
            membership.entry(edit.kind).or_default().splice(
                edit.start..edit.start + edit.removed,
                edit.file.iter().copied(),
            );
        }
        assert_eq!(accepted.update.delta.section_edit.len(), 2);
        membership.retain(|_, ids| !ids.is_empty());
        assert_eq!(
            membership,
            next.section
                .iter()
                .map(|s| (s.kind, s.file.clone()))
                .collect()
        );
        let outcome = ticket.finish().await.unwrap();
        assert!(outcome.settlement_diagnostic.is_none());
        snapshot = service.snapshot(&id).await.unwrap();
    }
}

/// Move a mixed section in both directions with a pointer-only checkout.
#[tokio::test]
async fn mixed_lfs_section_unstages_and_stages_whole_files() {
    use forge_git::test_support::git;
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let asset = "asset.ts";
    let (old, _) = lfs_pointer(&root.join(".git/lfs"), b"old payload\n");
    let payload = b"changed payload\n";
    let (new, object) = lfs_pointer(&root.join(".git/lfs"), payload);
    std::fs::remove_file(object).unwrap();
    std::fs::write(root.join(".gitattributes"), "*.ts filter=lfs -text\n").unwrap();
    std::fs::write(root.join(asset), &old).unwrap();
    stage_and_commit(root, &[".gitattributes", asset], "LFS baseline");
    std::fs::write(root.join(asset), &new).unwrap();
    stage(root, &[asset, "sample.txt"]);
    set_config(root, "lfs", "storage", "lfs");

    let id = DocumentId("lfs-section".into());
    let mut snapshot = service.open(id.clone(), root.to_owned()).await.unwrap();
    for (sequence, section, action, expected_pointer, expected_text) in [
        (1, StatusSection::Staged, "unstage", &old, b"old\n"),
        (2, StatusSection::Unstaged, "stage", &new, b"new\n"),
    ] {
        let _ = file(&snapshot, asset, Some(section));
        let _ = file(&snapshot, "sample.txt", Some(section));
        let outcome = service
            .input(captured(
                &snapshot,
                StatusLocation::Section { section },
                sequence,
                action,
            ))
            .await
            .unwrap()
            .finish()
            .await
            .unwrap();
        assert!(outcome.settlement_diagnostic.is_none(), "{outcome:?}");
        let trace = serde_json::to_value(service.store.writes.trace(None)).unwrap();
        assert!(
            trace["events"].as_array().unwrap().iter().any(|entry| {
                entry["operation_id"] == outcome.operation.value()
                    && entry["phase"] == "root_pathspec"
            }),
            "{trace}"
        );
        assert!(
            outcome.target.len() == 2
                && outcome
                    .target
                    .iter()
                    .all(|target| target.completion
                        == forge_git::writer::TargetCompletion::Completed),
            "{outcome:?}"
        );
        assert_eq!(
            git(root, &["show", ":asset.ts"]),
            expected_pointer.as_bytes()
        );
        assert_eq!(git(root, &["show", ":sample.txt"]), expected_text);
        assert_eq!(std::fs::read(root.join(asset)).unwrap(), new.as_bytes());
        snapshot = service.snapshot(&id).await.unwrap();
    }
}

/// Keep an original section literal if a new untracked file appears before the write.
#[tokio::test]
async fn changed_section_membership_keeps_new_files_out_of_stage() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let snapshot = service
        .open(DocumentId("growing-section".into()), root.to_owned())
        .await
        .unwrap();
    std::fs::write(root.join("late.txt"), "not selected\n").unwrap();
    let outcome = service
        .input(captured(
            &snapshot,
            StatusLocation::Section {
                section: StatusSection::Unstaged,
            },
            1,
            "stage",
        ))
        .await
        .unwrap()
        .finish()
        .await
        .unwrap();
    assert!(outcome.settlement_diagnostic.is_none());
    assert_eq!(
        forge_git::test_support::git(root, &["diff", "--cached", "--name-only"]),
        b"sample.txt\n"
    );
    let trace = serde_json::to_value(service.store.writes.trace(None)).unwrap();
    assert!(
        !trace["events"]
            .as_array()
            .unwrap()
            .iter()
            .any(|event| event["phase"] == "root_pathspec")
    );
}

/// Preserve Unstage All across replay, narrowing the Git command if the index gained a neighbor.
#[tokio::test]
async fn queued_unstage_all_checks_root_coverage_at_execution() {
    use forge_git::{RepositoryPath, test_support::git, writer::GitWriteAction};
    for late_file in [false, true] {
        let (directory, service, _, writer) = fixture().await;
        let root = directory.path();
        let id = DocumentId("queued-all".into());
        let initial = service.open(id.clone(), root.to_owned()).await.unwrap();
        let repository = service.store.open(root.to_owned()).await.unwrap().unwrap();
        // Hold queue order until both keystrokes have been accepted against the prediction.
        let blocker = writer
            .reserve(
                repository,
                GitWriteAction::Stage {
                    path: vec![RepositoryPath::new(b"sample.txt".to_vec()).unwrap()],
                },
            )
            .unwrap();
        let stage_ticket = service
            .input(captured(
                &initial,
                StatusLocation::Section {
                    section: StatusSection::Unstaged,
                },
                1,
                "stage",
            ))
            .await
            .unwrap();
        let predicted = service.snapshot(&id).await.unwrap();
        assert_eq!(predicted.pending.len(), 1);
        let unstage_ticket = service
            .input(captured(
                &predicted,
                StatusLocation::Section {
                    section: StatusSection::Staged,
                },
                2,
                "unstage",
            ))
            .await
            .unwrap();
        if late_file {
            std::fs::write(root.join("late.txt"), "staged separately\n").unwrap();
            stage(root, &["late.txt"]);
        }
        drop(blocker);
        stage_ticket.finish().await.unwrap();
        let outcome = unstage_ticket.finish().await.unwrap();
        assert!(outcome.settlement_diagnostic.is_none(), "{outcome:?}");
        assert_eq!(outcome.target.len(), 1);
        assert_eq!(
            outcome.target[0].completion,
            forge_git::writer::TargetCompletion::Completed
        );
        let trace = serde_json::to_value(service.store.writes.trace(None)).unwrap();
        let events: Vec<_> = trace["events"]
            .as_array()
            .unwrap()
            .iter()
            .filter(|entry| entry["operation_id"] == outcome.operation.value())
            .collect();
        assert!(
            events
                .iter()
                .any(|entry| entry["operation"] == "unstage_all")
        );
        assert_eq!(
            events.iter().any(|entry| entry["phase"] == "root_pathspec"),
            !late_file
        );
        assert_eq!(
            git(root, &["diff", "--cached", "--name-only"]),
            if late_file { "late.txt\n" } else { "" }.as_bytes()
        );
    }
}

/// Stage one new LFS file and unstage only that file, without altering either worktree file.
#[tokio::test]
async fn individual_lfs_file_stages_and_unstages_without_touching_its_neighbor() {
    use forge_git::test_support::git;
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let storage = root.join(".git/lfs");
    let payload = b"hydrated\0asset\n";
    let (pointer, object) = lfs_pointer(&storage, payload);
    std::fs::remove_file(object).unwrap();
    std::fs::write(root.join(".gitattributes"), "*.bin filter=lfs -text\n").unwrap();
    stage_and_commit(root, &[".gitattributes"], "track LFS assets");
    // Exercise the real clean filter when installed. Pointer-only checkouts need no driver.
    let has_driver = std::process::Command::new("git-lfs")
        .arg("version")
        .output()
        .is_ok_and(|output| output.status.success());
    let worktree = if has_driver {
        set_config(root, "lfs", "storage", "lfs");
        set_config(
            root,
            "filter \"lfs\"",
            "process",
            "git-lfs filter-process --skip",
        );
        set_config(root, "filter \"lfs\"", "required", "true");
        payload.as_slice()
    } else {
        pointer.as_bytes()
    };
    std::fs::write(root.join("selected.bin"), worktree).unwrap();
    std::fs::write(root.join("neighbor.bin"), &pointer).unwrap();
    stage(root, &["neighbor.bin"]);
    let id = DocumentId("individual-lfs".into());
    let mut snapshot = service.open(id.clone(), root.to_owned()).await.unwrap();
    for (sequence, action, section, expected) in [
        (
            1,
            "stage",
            StatusSection::Untracked,
            "neighbor.bin\nselected.bin\n",
        ),
        (2, "unstage", StatusSection::Staged, "neighbor.bin\n"),
    ] {
        let selected = file(&snapshot, "selected.bin", Some(section));
        let outcome = service
            .input(captured(
                &snapshot,
                StatusLocation::File { id: selected.id },
                sequence,
                action,
            ))
            .await
            .unwrap()
            .finish()
            .await
            .unwrap();
        assert!(
            outcome.settlement_diagnostic.is_none()
                && outcome.target.len() == 1
                && outcome.target[0].completion == forge_git::writer::TargetCompletion::Completed,
            "{outcome:?}"
        );
        assert_eq!(
            git(root, &["diff", "--cached", "--name-only"]),
            expected.as_bytes()
        );
        if action == "stage" {
            assert_eq!(git(root, &["show", ":selected.bin"]), pointer.as_bytes());
        }
        assert_eq!(git(root, &["show", ":neighbor.bin"]), pointer.as_bytes());
        assert_eq!(std::fs::read(root.join("selected.bin")).unwrap(), worktree);
        assert_eq!(
            std::fs::read(root.join("neighbor.bin")).unwrap(),
            pointer.as_bytes()
        );
        snapshot = service.snapshot(&id).await.unwrap();
    }
}

/// Keep hydrated LFS payloads out of the body and reject discard and body-row writes.
#[tokio::test]
async fn hydrated_lfs_has_no_diff_or_line_actions() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let (old, _) = lfs_pointer(&root.join(".git/lfs"), b"export const value = 1;\n");
    std::fs::write(root.join(".gitattributes"), "*.ts filter=lfs -text\n").unwrap();
    std::fs::write(root.join("sample.spec.ts"), &old).unwrap();
    stage_and_commit(root, &[".gitattributes", "sample.spec.ts"], "LFS source");
    set_config(root, "filter \"lfs\"", "process", "");
    set_config(root, "filter \"lfs\"", "clean", "");
    set_config(root, "filter \"lfs\"", "required", "true");
    {
        let content = "export const value = 2;\n";
        std::fs::write(root.join("sample.spec.ts"), content).unwrap();
        let snapshot = service
            .open(DocumentId("lfs-text".into()), root.to_owned())
            .await
            .unwrap();
        set_config(
            root,
            "filter \"lfs\"",
            "process",
            "forge-test-filter-must-not-run",
        );
        let index = std::fs::read(root.join(".git/index")).unwrap();
        let delivery = service
            .demand(input(&snapshot, "sample.spec.ts", 2, "demand"))
            .await
            .unwrap();
        assert!(
            matches!(&delivery.state, BodyState::Unavailable(reason) if reason.contains("Git LFS"))
        );
        assert!(!delivery.more && delivery.file_record.is_none());
        let loaded = delivery.snapshot.as_ref().unwrap();
        assert_eq!(rows(loaded), ["Git LFS file: no diff or line counts"]);
        let mut hunk = input(&snapshot, "sample.spec.ts", 3, "stage");
        hunk.location = body_location(
            file(&snapshot, "sample.spec.ts", None),
            loaded,
            &loaded.block[0],
            0,
        );
        assert!(service.act(hunk, None).await.is_err());
        let error = service
            .act(input(&snapshot, "sample.spec.ts", 4, "discard"), None)
            .await
            .err()
            .expect("discard must still reject LFS files");
        assert!(error.to_string().contains("LFS"), "{error:#}");
        assert_eq!(
            std::fs::read_to_string(root.join("sample.spec.ts")).unwrap(),
            content
        );
        assert_eq!(std::fs::read(root.join(".git/index")).unwrap(), index);
    }
}

/// Skip staged pointers and hydrated worktree content without suppressing ordinary counts.
#[tokio::test]
async fn lfs_count_page_keeps_both_sides_unknown() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let (old, _) = lfs_pointer(&root.join(".git/lfs"), b"old text\n");
    let (new, _) = lfs_pointer(&root.join(".git/lfs"), b"new text\n");
    std::fs::write(root.join(".gitattributes"), "*.ts filter=lfs -text\n").unwrap();
    std::fs::write(root.join("source.ts"), old).unwrap();
    stage_and_commit(root, &[".gitattributes", "source.ts"], "LFS baseline");
    std::fs::write(root.join("source.ts"), new).unwrap();
    stage(root, &["source.ts"]);
    std::fs::write(root.join("source.ts"), "new text\n").unwrap();
    set_config(
        root,
        "filter \"lfs\"",
        "process",
        "forge-test-filter-must-not-run",
    );
    set_config(root, "filter \"lfs\"", "required", "true");
    let snapshot = service
        .open(DocumentId("staged-lfs".into()), root.to_owned())
        .await
        .unwrap();
    let targets = [
        file(&snapshot, "source.ts", Some(StatusSection::Staged)),
        file(&snapshot, "source.ts", Some(StatusSection::Unstaged)),
        file(&snapshot, "sample.txt", Some(StatusSection::Unstaged)),
    ]
    .map(|file| crate::protocol::CountTarget {
        id: file.id,
        generation: file.generation,
    });
    let page = service
        .line_counts(&snapshot.document, targets.to_vec())
        .await
        .unwrap();
    assert_eq!(
        page.iter().map(|count| &count.stats).collect::<Vec<_>>(),
        [
            &StatusStatistics::Unknown,
            &StatusStatistics::Unknown,
            &StatusStatistics::Exact {
                added: 1,
                deleted: 1
            },
        ]
    );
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

async fn body(
    service: &StatusService,
    snapshot: &StatusSnapshot,
    file: &StatusFile,
) -> BufferSnapshot {
    service
        .body_snapshot(&snapshot.document, file.id, file.generation)
        .await
        .unwrap()
        .snapshot
        .unwrap()
}

fn body_location(
    file: &StatusFile,
    body: &BufferSnapshot,
    block: &forge_buffer::block::BufferBlock,
    row: usize,
) -> StatusLocation {
    let position = TextPosition { row, column: 0 };
    StatusLocation::Body {
        file: file.id,
        generation: file.generation,
        revision: body.revision,
        block: block.id.clone(),
        position,
        target: block.target_at(position).cloned(),
    }
}

fn rows(body: &BufferSnapshot) -> Vec<&str> {
    body.block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect()
}

#[tokio::test]
async fn opening_publishes_all_headers_without_bodies_then_demand_adds_exact_rows() {
    let (directory, service, diff, _) = fixture().await;
    let (snapshot, timing) = service
        .open_with_timing(DocumentId("status".into()), directory.path().to_owned())
        .await
        .unwrap();
    assert_eq!(snapshot.file.len(), 1);
    assert_eq!(timing.file_count, snapshot.file.len());
    assert_eq!(diff.usage().active_jobs, 0);
    let record = file(&snapshot, "sample.txt", None);
    assert_eq!(record.change, "modified");
    assert_eq!(record.stats, StatusStatistics::Unknown);
    assert_eq!(timing.repository_observation.line_stats_source_reads, 0);
    let target = crate::protocol::CountTarget {
        id: record.id,
        generation: record.generation,
    };
    let count = service
        .line_counts(&snapshot.document, vec![target])
        .await
        .unwrap();
    assert_eq!(
        count[0].stats,
        StatusStatistics::Exact {
            added: 1,
            deleted: 1
        }
    );
    assert!(
        service
            .line_counts(&snapshot.document, vec![target; 101])
            .await
            .is_err()
    );
    assert_eq!(
        service.snapshot(&snapshot.document).await.unwrap(),
        snapshot
    );
    assert!(
        service
            .body_snapshot(&snapshot.document, record.id, record.generation)
            .await
            .unwrap()
            .snapshot
            .is_none()
    );
    let encoded = serde_json::to_value(&snapshot).unwrap();
    assert!(encoded.get("block").is_none());
    assert!(encoded["context"].get("config_source").is_none());
    assert!(encoded["file"][0].get("metadata").is_none());
    let delivery = service
        .demand(input(&snapshot, "sample.txt", 1, "demand"))
        .await
        .unwrap();
    assert_eq!(delivery.state, BodyState::Ready);
    assert!(delivery.patch.is_none());
    assert_eq!(
        rows(&delivery.snapshot.unwrap()),
        vec!["@@ +1 -1", "old", "new"]
    );
    let loaded = service.snapshot(&snapshot.document).await.unwrap();
    assert_eq!(loaded.file[0].stats, count[0].stats);
    assert_eq!(loaded.file[0].generation, record.generation);
    let warm = service
        .demand(input(&snapshot, "sample.txt", 2, "demand"))
        .await
        .unwrap();
    assert!(warm.patch.is_none() && warm.snapshot.is_none());
}

#[tokio::test]
async fn count_pages_separate_staged_and_worktree_sources_and_reject_stale_handles() {
    use crate::protocol::CountTarget;
    let (directory, service, _, _) = fixture().await;
    let path = directory.path().join("sample.txt");
    std::fs::write(&path, "one\ntwo\n").unwrap();
    stage(directory.path(), &["sample.txt"]);
    std::fs::write(&path, "one\ntwo\nthree\n").unwrap();
    let (inventory, timing) = service
        .open_with_timing(DocumentId("counts".into()), directory.path().to_owned())
        .await
        .unwrap();
    assert_eq!(timing.repository_observation.line_stats_source_reads, 0);
    let target = |section| {
        let file = file(&inventory, "sample.txt", Some(section));
        CountTarget {
            id: file.id,
            generation: file.generation,
        }
    };
    let staged = target(StatusSection::Staged);
    let unstaged = target(StatusSection::Unstaged);
    let page = service
        .line_counts(&inventory.document, vec![staged, unstaged])
        .await
        .unwrap();
    assert_eq!(
        page[0].stats,
        StatusStatistics::Exact {
            added: 2,
            deleted: 1
        }
    );
    assert_eq!(
        page[1].stats,
        StatusStatistics::Exact {
            added: 1,
            deleted: 0
        }
    );

    std::fs::write(&path, "replacement\n").unwrap();
    let stale = service
        .line_counts(&inventory.document, vec![unstaged])
        .await
        .unwrap();
    assert_eq!(stale[0].stats, StatusStatistics::Unknown);
    service.refresh(&inventory.document).await.unwrap();
    let page = service
        .line_counts(&inventory.document, vec![staged, unstaged])
        .await
        .unwrap();
    assert_eq!(page.len(), 1);
    assert_eq!(page[0].target.id, staged.id);
}

#[tokio::test]
async fn collapsed_stage_move_keeps_requested_counts() {
    use crate::protocol::CountTarget;

    let exact = StatusStatistics::Exact {
        added: 1,
        deleted: 1,
    };
    for whole_section in [false, true] {
        let (directory, service, _, _) = fixture().await;
        let id = DocumentId("stage-counts".into());
        let snapshot = service
            .open(id.clone(), directory.path().to_owned())
            .await
            .unwrap();
        let unstaged = file(&snapshot, "sample.txt", Some(StatusSection::Unstaged));
        let counts = service
            .line_counts(
                &id,
                vec![CountTarget {
                    id: unstaged.id,
                    generation: unstaged.generation,
                }],
            )
            .await
            .unwrap();
        assert_eq!(counts[0].stats, exact);
        assert_eq!(
            service.snapshot(&id).await.unwrap().revision,
            snapshot.revision
        );
        let location = if whole_section {
            StatusLocation::Section {
                section: StatusSection::Unstaged,
            }
        } else {
            StatusLocation::File { id: unstaged.id }
        };
        let crate::service::StatusAction::Accepted(accepted, ticket) = service
            .act(captured(&snapshot, location, 1, "stage"), None)
            .await
            .unwrap()
        else {
            panic!("missing stage prediction");
        };
        let outcome = ticket.finish().await.unwrap();
        assert!(outcome.settlement_diagnostic.is_none());
        let predicted = accepted
            .update
            .delta
            .file
            .iter()
            .find(|file| file.path == "sample.txt" && file.section == StatusSection::Staged)
            .map_or(StatusStatistics::Unknown, |file| file.stats);
        assert_eq!(predicted, exact);
        let settled = service.snapshot(&id).await.unwrap();
        assert_eq!(
            file(&settled, "sample.txt", Some(StatusSection::Staged)).stats,
            exact
        );
        service.refresh(&id).await.unwrap();
        let refreshed = service.snapshot(&id).await.unwrap();
        assert_eq!(
            file(&refreshed, "sample.txt", Some(StatusSection::Staged)).stats,
            exact
        );
    }
}

#[tokio::test]
async fn collapsed_stage_move_expires_counts_when_git_stages_different_bytes() {
    use crate::protocol::CountTarget;
    use forge_git::{RepositoryPath, writer::GitWriteAction};

    let (directory, service, _, writer) = fixture().await;
    let root = directory.path();
    let id = DocumentId("changed-stage-counts".into());
    let snapshot = service.open(id.clone(), root.to_owned()).await.unwrap();
    let unstaged = file(&snapshot, "sample.txt", Some(StatusSection::Unstaged));
    let counts = service
        .line_counts(
            &id,
            vec![CountTarget {
                id: unstaged.id,
                generation: unstaged.generation,
            }],
        )
        .await
        .unwrap();
    assert_eq!(
        counts[0].stats,
        StatusStatistics::Exact {
            added: 1,
            deleted: 1
        }
    );

    let repository = service.store.open(root.to_owned()).await.unwrap().unwrap();
    let blocker = writer
        .reserve(
            repository,
            GitWriteAction::Stage {
                path: vec![RepositoryPath::new(b"sample.txt".to_vec()).unwrap()],
            },
        )
        .unwrap();
    let ticket = service
        .input(input(&snapshot, "sample.txt", 1, "stage"))
        .await
        .unwrap();
    let predicted = service.snapshot(&id).await.unwrap();
    assert_eq!(
        file(&predicted, "sample.txt", Some(StatusSection::Staged)).stats,
        counts[0].stats
    );
    std::fs::write(root.join("sample.txt"), "new\nsecond line\n").unwrap();
    drop(blocker);
    let outcome = ticket.finish().await.unwrap();
    assert!(outcome.settlement_diagnostic.is_none());

    let settled = service.snapshot(&id).await.unwrap();
    let staged = file(&settled, "sample.txt", Some(StatusSection::Staged));
    assert_eq!(staged.stats, StatusStatistics::Unknown);
    let counts = service
        .line_counts(
            &id,
            vec![CountTarget {
                id: staged.id,
                generation: staged.generation,
            }],
        )
        .await
        .unwrap();
    assert_eq!(
        counts[0].stats,
        StatusStatistics::Exact {
            added: 2,
            deleted: 1
        }
    );
}

#[tokio::test]
async fn changed_file_refresh_retires_old_body_before_reloading() {
    let (directory, service, _, _) = fixture().await;
    let snapshot = service
        .open(DocumentId("status".into()), directory.path().to_owned())
        .await
        .unwrap();
    let loaded = service
        .demand(input(&snapshot, "sample.txt", 1, "demand"))
        .await
        .unwrap()
        .snapshot
        .unwrap();
    let stale = body_location(&snapshot.file[0], &loaded, &loaded.block[1], 0);
    std::fs::write(directory.path().join("sample.txt"), "newer content\n").unwrap();
    let delta = service.refresh(&snapshot.document).await.unwrap().unwrap();
    assert_eq!(delta.file[0].id, snapshot.file[0].id);
    assert_eq!(delta.file[0].generation, snapshot.file[0].generation + 1);
    let current = service.snapshot(&snapshot.document).await.unwrap();
    assert!(
        service
            .open_target(captured(&current, stale, 2, "open"))
            .await
            .is_err()
    );
    assert!(
        service
            .body_snapshot(
                &current.document,
                snapshot.file[0].id,
                snapshot.file[0].generation
            )
            .await
            .is_err()
    );
    let loaded = service
        .demand(input(&current, "sample.txt", 3, "demand"))
        .await
        .unwrap()
        .snapshot
        .unwrap();
    assert!(rows(&loaded).contains(&"newer content"));
}

/// Keep file generations stable across a refresh when no path changed, including paths whose
/// worktree side has no text to read.
#[tokio::test]
async fn unchanged_refresh_keeps_generations_of_deleted_and_binary_paths() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    std::fs::write(root.join("removed.txt"), "tracked\n").unwrap();
    stage_and_commit(root, &["removed.txt"], "tracked file");
    std::fs::remove_file(root.join("removed.txt")).unwrap();
    std::fs::write(root.join("image.bin"), [0_u8, 159, 146, 150, 0, 1]).unwrap();
    let snapshot = service
        .open(DocumentId("unchanged".into()), root.to_owned())
        .await
        .unwrap();
    assert_eq!(snapshot.file.len(), 3);
    for _ in 0..2 {
        assert!(
            service.refresh(&snapshot.document).await.unwrap().is_none(),
            "an unchanged refresh reported changed files"
        );
    }
    assert_eq!(
        service.snapshot(&snapshot.document).await.unwrap(),
        snapshot
    );
}

/// Retry both cached-analysis validation and fresh content reads after repository invalidation.
#[test]
fn invalidated_body_demand_remains_retryable_after_unchanged_refresh() {
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .max_blocking_threads(1)
        .build()
        .unwrap();
    runtime.block_on(async {
        for cached_analysis in [true, false] {
            let (directory, service, _, _) = fixture().await;
            let id = DocumentId("retry-body".into());
            let snapshot = if cached_analysis {
                service
                    .open_local(id, directory.path().join("sample.txt"))
                    .await
                    .unwrap()
            } else {
                service.open(id, directory.path().to_owned()).await.unwrap()
            };
            let owner = service.get(&snapshot.document).unwrap();
            let repository = Arc::clone(&owner.lock().await.repository);
            if !cached_analysis {
                repository.invalidate().unwrap();
            }

            // Hold the only blocking worker until demand has captured its repository generation.
            let (started, waiting) = tokio::sync::oneshot::channel();
            let (release, held) = std::sync::mpsc::channel();
            let blocker = tokio::task::spawn_blocking(move || {
                started.send(()).unwrap();
                held.recv().unwrap();
            });
            waiting.await.unwrap();
            let mut pending = Box::pin(service.demand(input(&snapshot, "sample.txt", 1, "demand")));
            std::future::poll_fn(|context| {
                assert!(pending.as_mut().poll(context).is_pending());
                std::task::Poll::Ready(())
            })
            .await;
            repository.invalidate().unwrap();
            release.send(()).unwrap();
            blocker.await.unwrap();

            let deferred = pending.await.unwrap();
            assert_eq!(deferred.state, BodyState::Deferred);
            assert!(deferred.more);
            assert!(deferred.snapshot.is_none() && deferred.patch.is_none());
            assert!(service.refresh(&snapshot.document).await.unwrap().is_none());
            let loaded = service
                .demand(input(&snapshot, "sample.txt", 2, "demand"))
                .await
                .unwrap();
            assert_eq!(loaded.state, BodyState::Ready);
            assert!(!loaded.more);
            assert_eq!(
                rows(&loaded.snapshot.unwrap()),
                vec!["@@ +1 -1", "old", "new"]
            );
        }
    });
}

/// Keep genuine object-read failures terminal instead of repeatedly demanding the same broken source.
#[tokio::test]
async fn corrupt_body_source_remains_a_visible_terminal_failure() {
    let (directory, service, _, _) = fixture().await;
    let snapshot = service
        .open(
            DocumentId("failed-body".into()),
            directory.path().to_owned(),
        )
        .await
        .unwrap();
    let owner = service.get(&snapshot.document).unwrap();
    let (repository, object) = {
        let document = owner.lock().await;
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

#[tokio::test]
async fn body_continuation_is_bounded_and_loaded_blocks_remain() {
    let (directory, service, _, _) = fixture().await;
    std::fs::write(directory.path().join("added.txt"), "line\n".repeat(1000)).unwrap();
    let snapshot = service
        .open(DocumentId("status".into()), directory.path().to_owned())
        .await
        .unwrap();
    let mut first = None;
    for sequence in 1..=8 {
        let delivery = service
            .demand(input(&snapshot, "added.txt", sequence, "demand"))
            .await
            .unwrap();
        if sequence == 1 {
            let snapshot = delivery.snapshot.unwrap();
            assert!(rows(&snapshot).len() <= 129);
            first = Some(snapshot.block[1].clone());
        } else {
            let patch = delivery.patch.unwrap();
            patch.validate().unwrap();
            assert!(
                patch
                    .text_edit
                    .iter()
                    .map(|edit| edit.text.row_count())
                    .sum::<usize>()
                    <= 129
            );
            assert!(delivery.snapshot.is_none());
        }
        assert_eq!(delivery.more, sequence < 8);
    }
    let loaded = body(&service, &snapshot, file(&snapshot, "added.txt", None)).await;
    assert_eq!(rows(&loaded).len(), 1001);
    // The projection renders every source row as its own block, so all eight continuation chunks
    // remain loaded exactly when the body holds one source block per added line.
    assert_eq!(
        loaded
            .block
            .iter()
            .filter(|block| block.id.0.contains(":source:"))
            .count(),
        1000
    );
    assert_eq!(loaded.block[1], first.unwrap());
    assert_eq!(
        loaded.block[0].metadata.fold[0].end.block,
        loaded.block.last().unwrap().id
    );
    assert_eq!(
        service.snapshot(&snapshot.document).await.unwrap().revision,
        snapshot.revision
    );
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
            .open_local(
                DocumentId(format!("linked-local-{deleted}")),
                alias.join("sample.txt"),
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
    let snapshot = service
        .open(DocumentId("ignored-labels".into()), root.to_owned())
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
    let opened = service
        .open(
            DocumentId("changed-ignore".into()),
            directory.path().to_owned(),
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

async fn semantic_status_fixture(
    staged: bool,
) -> (
    tempfile::TempDir,
    StatusService,
    StatusSnapshot,
    String,
    String,
) {
    let (directory, service, _, _) = fixture().await;
    let old = "pub fn visible() { before(); }\nfn hidden() { private_before(); }\n".to_owned();
    let new = old.replace("before", "after");
    std::fs::write(directory.path().join("sample.rs"), &old).unwrap();
    stage_and_commit(directory.path(), &["sample.rs"], "semantic baseline");
    std::fs::write(directory.path().join("sample.rs"), &new).unwrap();
    if staged {
        stage(directory.path(), &["sample.rs"]);
    }
    let opened = service
        .open(
            DocumentId(format!("semantic-status-{staged}")),
            directory.path().to_owned(),
        )
        .await
        .unwrap();
    (directory, service, opened, old, new)
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn linked_status_diff_controls_publish_matching_bodies_and_protocol_fixture() {
    use forge_diff::visibility::DiffVisibility;
    use forge_diff_view::view::DiffPresentation;
    let (directory, service, initial, _, _) = semantic_status_fixture(false).await;
    let revision = head_commit(directory.path()).to_string();
    let child_initial = service
        .open_comparison(
            DocumentId(format!("{}:commit:{revision}", initial.document.0)),
            directory.path().to_owned(),
            forge_git::revision::comparison::ComparisonRequest {
                reference: revision,
                head: None,
                worktree: false,
                path: None,
            },
            initial.diff_view,
        )
        .await
        .unwrap();
    let mut updates = service.subscribe_updates();
    let parent_full = service
        .demand(input(&initial, "sample.rs", 1, "demand"))
        .await
        .unwrap();
    assert!(matches!(
        updates.try_recv(),
        Err(tokio::sync::broadcast::error::TryRecvError::Empty)
    ));
    assert_eq!(
        parent_full.file_record.as_ref().unwrap().id,
        parent_full.file
    );
    let child_full = service
        .demand(input(&child_initial, "sample.rs", 1, "demand"))
        .await
        .unwrap();
    let current = service.snapshot(&initial.document).await.unwrap();
    let semantic = service
        .change_diff_views(
            input(&current, "sample.rs", 2, "toggle_presentation"),
            vec![child_initial.document.clone()],
        )
        .await
        .unwrap();
    assert_eq!(semantic.len(), 2);
    assert!(semantic.iter().all(|update| {
        update
            .delta
            .diff_view
            .is_some_and(|options| options.presentation == DiffPresentation::Semantic)
    }));
    for update in &semantic {
        let snapshot = service.snapshot(&update.document).await.unwrap();
        assert_eq!(update.delta.next, snapshot.revision);
        assert_eq!(update.delta.next, update.delta.base.next().unwrap());
        assert!(update.delta.file.is_empty());
        assert!(update.delta.section_edit.is_empty());
        assert!(update.delta.head.is_none());
        assert!(update.delta.context.is_none());
    }
    let current = service.snapshot(&initial.document).await.unwrap();
    let selected = file(&current, "sample.rs", None);
    let loaded = body(&service, &current, selected).await;
    let heading = loaded
        .block
        .iter()
        .find(|block| {
            block
                .text
                .row(0)
                .is_some_and(|row| row.contains("pub fn visible()"))
        })
        .unwrap();
    let mut expand = input(&current, "sample.rs", 3, "source_expand");
    expand.location = body_location(selected, &loaded, heading, 0);
    let expanded = service.source_section(expand).await.unwrap();
    let public = service
        .change_diff_views(
            input(&current, "sample.rs", 4, "toggle_visibility"),
            vec![child_initial.document.clone()],
        )
        .await
        .unwrap();
    for document in [&initial.document, &child_initial.document] {
        let snapshot = service.snapshot(document).await.unwrap();
        assert_eq!(snapshot.diff_view.visibility, DiffVisibility::Public);
        let text =
            rows(&body(&service, &snapshot, file(&snapshot, "sample.rs", None)).await).join("\n");
        assert!(
            !text.contains("private_") && !text.contains("hidden"),
            "{text}"
        );
    }
    let current = service.snapshot(&initial.document).await.unwrap();
    let inherited = service
        .open_comparison(
            DocumentId("inherited-controls".into()),
            directory.path().to_owned(),
            forge_git::revision::comparison::ComparisonRequest {
                reference: "HEAD".into(),
                head: None,
                worktree: false,
                path: None,
            },
            current.diff_view,
        )
        .await
        .unwrap();
    assert_eq!(inherited.diff_view, current.diff_view);
    let inherited_body = service
        .demand(input(&inherited, "sample.rs", 1, "demand"))
        .await
        .unwrap()
        .snapshot
        .unwrap();
    assert!(
        inherited_body
            .block
            .iter()
            .any(|block| !block.metadata.section.is_empty())
    );
    assert!(!rows(&inherited_body).join("\n").contains("hidden"));
    assert!(service.close(&inherited.document));
    let public_full = service
        .change_diff_views(
            input(&current, "sample.rs", 5, "toggle_presentation"),
            vec![child_initial.document.clone()],
        )
        .await
        .unwrap();
    let current = service.snapshot(&initial.document).await.unwrap();
    let all_full = service
        .change_diff_views(
            input(&current, "sample.rs", 6, "toggle_visibility"),
            vec![child_initial.document.clone()],
        )
        .await
        .unwrap();
    for document in [&initial.document, &child_initial.document] {
        let snapshot = service.snapshot(document).await.unwrap();
        assert_eq!(snapshot.diff_view, Default::default());
        let text =
            rows(&body(&service, &snapshot, file(&snapshot, "sample.rs", None)).await).join("\n");
        assert!(text.contains("private_"), "{text}");
    }
    let current = service.snapshot(&initial.document).await.unwrap();
    assert!(
        service
            .change_diff_views(
                input(&current, "sample.rs", 7, "toggle_visibility"),
                vec![DocumentId("missing-related".into())]
            )
            .await
            .is_err()
    );
    assert_eq!(
        service.snapshot(&initial.document).await.unwrap().diff_view,
        current.diff_view
    );
    let fixture = serde_json::json!({
        "initial": initial, "child_initial": child_initial, "full": [parent_full, child_full],
        "semantic": semantic, "expanded": expanded, "public": public, "public_full": public_full, "all_full": all_full,
    });
    forge_protocol_fixtures::assert_matches_recording("status-semantic.json", &fixture);
}
