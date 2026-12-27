mod context;
mod discard_lines;
mod file_filter;
mod rename_references;
mod restore_index;
mod worktree;

#[tokio::test]
async fn untracked_lua_table_shows_added_rows_on_first_demand() {
    let (directory, service, _, _) = fixture().await;
    let entry = "  { crop = \"corn\", soil = \"clay\" },\n";
    let source = format!("return {{\n{}}}\n", entry.repeat(726));
    fs::write(directory.path().join("garden.lua"), source).unwrap();
    let snapshot = service
        .open(DocumentId("garden".into()), directory.path().to_owned())
        .await
        .unwrap();
    let record = file(&snapshot, "garden.lua", None);
    let target = forge_status::protocol::CountTarget {
        id: record.id,
        generation: record.generation,
    };
    let counts = service
        .line_counts(&snapshot.document, vec![target])
        .await
        .unwrap();
    assert_eq!(
        counts[0].stats,
        LineStats::Exact {
            added: 728,
            deleted: 0
        }
    );
    service
        .demand(input(&snapshot, "garden.lua", 1, "demand"))
        .await
        .unwrap();
    assert!(rows(&body(&service, &snapshot, record).await).contains(&entry.trim_end()));

    service
        .change_diff_views(input(&snapshot, "garden.lua", 2, "toggle_adds"), Vec::new())
        .await
        .unwrap();
    let filtered = service.snapshot(&snapshot.document).await.unwrap();
    let mut sequence = 3;
    while service
        .demand(input(&filtered, "garden.lua", sequence, "demand"))
        .await
        .unwrap()
        .more
    {
        sequence += 1;
    }
    assert_eq!(
        rows(&body(&service, &filtered, record).await),
        ["Additions are hidden"]
    );

    service
        .change_diff_views(
            input(&filtered, "garden.lua", sequence + 1, "toggle_adds"),
            Vec::new(),
        )
        .await
        .unwrap();
    assert!(rows(&body(&service, &filtered, record).await).contains(&entry.trim_end()));
}

#[tokio::test]
async fn rust_extraction_round_trips_both_hunks_and_rejects_stale_toggles() {
    use forge_git::test_support::{git, stage_and_commit};
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let gap = "    keep();\n".repeat(16);
    let old = format!(
        "fn dispatch(order: &Order) {{\n    let total = {{\n        let count = order.items.len();\n        count > order.limit\n    }};\n    use_value(total);\n{gap}}}\n"
    );
    let only_call=old.replace("    let total = {\n        let count = order.items.len();\n        count > order.limit\n    };","    let total = calculate(order);");
    let new = format!(
        "{only_call}\nfn calculate(order: &Order) -> bool {{\n    let count = order.items.len();\n    count > order.limit\n}}\n"
    );
    fs::write(root.join("dispatch.rs"), &old).unwrap();
    stage_and_commit(root, &["dispatch.rs"], "before");
    fs::write(root.join("dispatch.rs"), &new).unwrap();
    let id = DocumentId("rust-extraction".into());
    service
        .open_with_view(
            id.clone(),
            root.to_owned(),
            forge_diff_view::view::DiffViewOptions {
                tree_sitter_diff: true,
                ..Default::default()
            },
        )
        .await
        .unwrap();
    let mut sequence = 0;
    for (action, expected) in [("stage", &new), ("unstage", &old), ("stage", &only_call)] {
        let snapshot = service.snapshot(&id).await.unwrap();
        let record = file(&snapshot, "dispatch.rs", None);
        sequence += 1;
        service
            .demand(input(&snapshot, "dispatch.rs", sequence, "demand"))
            .await
            .unwrap();
        let loaded = body(&service, &snapshot, record).await;
        let call = loaded
            .block
            .iter()
            .find(|b| b.metadata.extraction_target.is_some())
            .expect("linked call");
        let mut location = body_location(record, &loaded, call, 0);
        if action == "unstage" {
            let helper = loaded
                .block
                .iter()
                .find(|b| {
                    Some(&b.id)
                        == call
                            .metadata
                            .extraction_target
                            .as_ref()
                            .map(|anchor| &anchor.block)
                })
                .unwrap();
            location = body_location(record, &loaded, helper, 0);
        }
        if expected == &only_call {
            sequence += 1;
            service
                .source_section(captured(
                    &snapshot,
                    location.clone(),
                    sequence,
                    "toggle_extraction",
                ))
                .await
                .unwrap();
            sequence += 1;
            assert!(
                service
                    .source_section(captured(&snapshot, location, sequence, "toggle_extraction"))
                    .await
                    .is_err()
            );
            let expanded = body(&service, &snapshot, record).await;
            let expanded_call = expanded.block.iter().find(|b| b.id == call.id).unwrap();
            assert!(rows(&expanded).contains(&"    let total = {"));
            location = body_location(record, &expanded, expanded_call, 0);
        }
        sequence += 1;
        let forge_status::StatusAction::Accepted(_, ticket) = service
            .act(captured(&snapshot, location, sequence, action), None)
            .await
            .unwrap()
        else {
            panic!("expected {action}")
        };
        ticket.finish().await.unwrap();
        assert_eq!(git(root, &["show", ":dispatch.rs"]), expected.as_bytes());
        assert_eq!(fs::read_to_string(root.join("dispatch.rs")).unwrap(), new);
    }
}
const INLINE: &str = "class Service {\n  dispatch(current: Order, waiting: Item[]) {\n    const handoffs = waiting.map((shipment) => {\n      const slot = current.slots.find(entry => entry.id === shipment.id)\n      if (!slot) throw new Error('missing slot')\n      return shipment.id\n    })\n    return handoffs\n  }\n}\n";
const EXTRACTED: &str = "class Service {\n  dispatch(current: Order, waiting: Item[]) {\n    const handoffs = this.prepareHandoffs(current, waiting)\n    return handoffs\n  }\n  private prepareHandoffs(order: Order, waiting: Item[]) {\n    const result = []\n    for (const shipment of waiting) {\n      const slot = order.slots.find(entry => entry.id === shipment.id)\n      if (!slot) throw new Error('missing slot')\n      result.push(shipment.id)\n    }\n    return result\n  }\n}\n";

#[tokio::test]
async fn inline_removals_open_the_worktree_at_the_original_position() {
    use forge_git::test_support::stage_and_commit;
    let (directory, service, _, _) = fixture().await;
    let path = directory.path().join("order.ts");
    fs::write(&path, INLINE).unwrap();
    stage_and_commit(directory.path(), &["order.ts"], "inline");
    fs::write(&path, EXTRACTED).unwrap();
    let (snapshot, _) = service
        .open_with_view(
            DocumentId("open-inline".into()),
            directory.path().to_owned(),
            forge_diff_view::view::DiffViewOptions {
                tree_sitter_diff: true,
                ..Default::default()
            },
        )
        .await
        .unwrap();
    let record = file(&snapshot, "order.ts", None);
    service
        .demand(input(&snapshot, "order.ts", 1, "demand"))
        .await
        .unwrap();
    let loaded = body(&service, &snapshot, record).await;
    for (sequence, text, old, new, column) in [
        (2, "<inline>", 2, 2, "    const handoffs = ".len()),
        (4, "current", 3, 8, "      const slot = ".len()),
    ] {
        let (block, mark) = loaded
            .block
            .iter()
            .find_map(|block| {
                block
                    .metadata
                    .gutter
                    .iter()
                    .find(|mark| mark.chunk[0].text == text)
                    .map(|mark| (block, mark))
            })
            .unwrap();
        let mut location = body_location(record, &loaded, block, 0);
        let StatusLocation::Body { position, .. } = &mut location else {
            unreachable!()
        };
        *position = mark.position;
        let removed = service
            .open_target(captured(
                &snapshot,
                location.clone(),
                sequence,
                "open_removed",
            ))
            .await
            .unwrap();
        assert_eq!(
            (removed.kind, removed.row, removed.column),
            ("open_file", old, column)
        );
        assert_eq!(
            std::fs::canonicalize(&removed.path).unwrap(),
            std::fs::canonicalize(&path).unwrap()
        );
        let current = service
            .open_target(captured(&snapshot, location, sequence + 1, "open"))
            .await
            .unwrap();
        assert_eq!(
            (current.kind, current.row, current.column),
            ("open_file", new, mark.position.column)
        );
    }
}

#[tokio::test]
async fn extraction_expands_in_place_and_keeps_the_destination_comparison() {
    use forge_git::test_support::stage_and_commit;
    let (directory, service, _, _) = fixture().await;
    let path = directory.path().join("order.ts");
    let documented = INLINE.replace(
        "    const handoffs",
        "    // Validate before dispatch.\n    const handoffs",
    );
    fs::write(&path, documented).unwrap();
    stage_and_commit(directory.path(), &["order.ts"], "inline");
    fs::write(&path, format!("{EXTRACTED}const unrelated = 1\n")).unwrap();
    let (snapshot, _) = service
        .open_with_view(
            DocumentId("extraction".into()),
            directory.path().to_owned(),
            forge_diff_view::view::DiffViewOptions {
                tree_sitter_diff: true,
                ..Default::default()
            },
        )
        .await
        .unwrap();
    let record = file(&snapshot, "order.ts", None);
    service
        .demand(input(&snapshot, "order.ts", 1, "demand"))
        .await
        .unwrap();
    for (sequence, expanded) in [(2, false), (3, true), (4, false)] {
        let loaded = body(&service, &snapshot, record).await;
        let call = loaded
            .block
            .iter()
            .find(|b| b.text.row(0) == EXTRACTED.lines().nth(2))
            .unwrap();
        assert_eq!(
            call.metadata
                .gutter
                .iter()
                .any(|mark| mark.chunk[0].text == "<inline>"),
            !expanded
        );
        assert_eq!(
            rows(&loaded).contains(&INLINE.lines().nth(2).unwrap()),
            expanded
        );
        assert_eq!(
            rows(&loaded).contains(&"    // Validate before dispatch."),
            expanded
        );
        let moved = loaded
            .block
            .iter()
            .find(|b| b.text.row(0) == EXTRACTED.lines().nth(8))
            .unwrap();
        assert!(
            moved
                .metadata
                .gutter
                .iter()
                .any(|mark| mark.chunk[0].text == "current")
        );
        assert_eq!(
            call.metadata.gutter[0].chunk[4].text,
            if expanded { "+" } else { "~" }
        );
        assert_eq!(moved.metadata.gutter[0].chunk[4].text, "~");
        let pair = loaded
            .block
            .windows(2)
            .find(|pair| {
                Some(&pair[1].id)
                    == call
                        .metadata
                        .extraction_target
                        .as_ref()
                        .map(|anchor| &anchor.block)
            })
            .unwrap();
        let (label, helper) = (&pair[0], &pair[1]);
        assert_eq!(helper.text.row(0), EXTRACTED.lines().nth(5));
        assert_eq!(helper.metadata.gutter[0].chunk[4].text, "+");
        assert_eq!(helper.metadata.gutter[0].chunk.len(), 6);
        assert_eq!(label.text.row(0), Some("↳ extracted L3–8"));
        assert_eq!(
            label
                .metadata
                .decoration
                .iter()
                .map(|d| d.capture.as_str())
                .collect::<Vec<_>>(),
            ["ForgeDiffGap", "ForgeDiffGapArrow", "ForgeDiffGapCount"]
        );
        assert!(label.metadata.source_anchor.is_none());
        assert!(label.metadata.target.is_empty());
        assert!(
            label
                .metadata
                .gutter
                .iter()
                .flat_map(|gutter| &gutter.chunk)
                .all(|chunk| chunk.text.trim().is_empty())
        );
        let target = label.metadata.extraction_target.as_ref().unwrap();
        let origin = loaded.block.iter().find(|b| b.id == target.block).unwrap();
        assert_eq!(
            origin.text.row(0),
            if expanded {
                Some("    // Validate before dispatch.")
            } else {
                EXTRACTED.lines().nth(2)
            }
        );
        assert_eq!(
            target.position.column,
            if expanded {
                0
            } else {
                "    const handoffs = ".len()
            }
        );
        if sequence < 4 {
            service
                .source_section(captured(
                    &snapshot,
                    body_location(record, &loaded, call, 0),
                    sequence,
                    "toggle_extraction",
                ))
                .await
                .unwrap();
        } else {
            let location = body_location(record, &loaded, call, 0);
            let command = captured(&snapshot, location.clone(), sequence, "stage");
            let forge_status::StatusAction::Accepted(_, ticket) = service
                .act(
                    command,
                    Some(forge_status::StatusSelection {
                        target: vec![location],
                    }),
                )
                .await
                .unwrap()
            else {
                panic!("expected stage")
            };
            ticket.finish().await.unwrap();
            assert_eq!(
                forge_git::test_support::git(directory.path(), &["show", ":order.ts"]),
                EXTRACTED.as_bytes()
            );
        }
    }
}

#[tokio::test]
async fn delimiter_only_hunk_stages_with_emphasis_disabled() {
    use forge_git::test_support::{git, stage_and_commit};
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    std::fs::write(root.join("send.ts"), "send(item)\n").unwrap();
    stage_and_commit(root, &["send.ts"], "before");
    std::fs::write(root.join("send.ts"), "send(item,)\n").unwrap();
    let (snapshot, _) = service
        .open_with_view(
            DocumentId("delimiter".into()),
            root.to_owned(),
            forge_diff_view::view::DiffViewOptions {
                tree_sitter_diff: true,
                hide_delimiter_changes: true,
                ..Default::default()
            },
        )
        .await
        .unwrap();
    let loaded = service
        .demand(input(&snapshot, "send.ts", 1, "demand"))
        .await
        .unwrap()
        .snapshot
        .unwrap();
    let heading = loaded
        .block
        .iter()
        .find(|block| block.text.row(0).is_some_and(|row| row.starts_with("@@")))
        .unwrap();
    let line = loaded
        .block
        .iter()
        .find(|block| block.text.row(0) == Some("send(item,)"))
        .unwrap();
    assert!(
        !line
            .metadata
            .visible_decoration
            .iter()
            .any(|mark| mark.capture == "ForgeInlineAddBg")
    );
    let location = body_location(file(&snapshot, "send.ts", None), &loaded, heading, 0);
    let forge_status::StatusAction::Accepted(_, ticket) = service
        .act(captured(&snapshot, location, 2, "stage"), None)
        .await
        .unwrap()
    else {
        panic!("expected hunk stage")
    };
    ticket.finish().await.unwrap();
    assert_eq!(git(root, &["show", ":send.ts"]), b"send(item,)\n");
}

#[tokio::test]
async fn staging_a_new_callback_line_includes_the_renamed_statement_only() {
    use forge_git::test_support::{git, stage_and_commit};
    use forge_status::StatusSelection;
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let path = root.join("order.ts");
    fs::write(
        &path,
        "const lastPickup = slots.reduce((a, b) => Math.max(a, b.date), now)\nconst other = 1\n",
    )
    .unwrap();
    stage_and_commit(root, &["order.ts"], "before");
    let statement = "const finalPickup = slots.reduce((a, b) => {\n  const pickup = calendar.lookup(b)\n  return Math.max(a, pickup.cutoff)\n}, now)\n";
    fs::write(path, format!("{statement}const other = 2\n")).unwrap();
    let (snapshot, _) = service
        .open_with_view(
            DocumentId("callback".into()),
            root.to_owned(),
            forge_diff_view::view::DiffViewOptions {
                tree_sitter_diff: true,
                ..Default::default()
            },
        )
        .await
        .unwrap();
    let loaded = service
        .demand(input(&snapshot, "order.ts", 1, "demand"))
        .await
        .unwrap()
        .snapshot
        .unwrap();
    let row = loaded
        .block
        .iter()
        .find(|block| block.text.row(0) == Some("  const pickup = calendar.lookup(b)"))
        .unwrap();
    let target = body_location(file(&snapshot, "order.ts", None), &loaded, row, 0);
    let command = captured(&snapshot, target.clone(), 2, "stage");
    let forge_status::StatusAction::Accepted(_, ticket) = service
        .act(
            command,
            Some(StatusSelection {
                target: vec![target],
            }),
        )
        .await
        .unwrap()
    else {
        panic!("expected stage")
    };
    ticket.finish().await.unwrap();
    assert_eq!(
        git(root, &["show", ":order.ts"]),
        format!("{statement}const other = 1\n").as_bytes()
    );
}

#[tokio::test]
async fn structural_selection_stages_only_the_reflowed_statement() {
    use forge_git::test_support::{git, stage_and_commit};
    use forge_status::StatusSelection;
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let old = "if (order.state === \"dispatched\") this.yard.finish(id, \"consume\")\nreturn this.publish(order, events)\n";
    let condition =
        "if (order.state === \"dispatched\") {\n  this.yard.finish(id, \"consume\")\n}\n";
    let new = format!("const snapshot = this.publish(order, events)\n{condition}return snapshot\n");
    std::fs::write(root.join("order.ts"), old).unwrap();
    stage_and_commit(root, &["order.ts"], "before");
    std::fs::write(root.join("order.ts"), new).unwrap();
    let (snapshot, _) = service
        .open_with_view(
            DocumentId("reflow".into()),
            root.to_owned(),
            forge_diff_view::view::DiffViewOptions {
                tree_sitter_diff: true,
                ..Default::default()
            },
        )
        .await
        .unwrap();
    let loaded = service
        .demand(input(&snapshot, "order.ts", 1, "demand"))
        .await
        .unwrap()
        .snapshot
        .unwrap();
    let find = |text: &str| {
        loaded
            .block
            .iter()
            .find(|block| block.text.row(0) == Some(text))
            .unwrap()
    };
    for (text, sign) in [
        ("const snapshot = this.publish(order, events)", "~"),
        ("  this.yard.finish(id, \"consume\")", " "),
        ("}", " "),
        ("return snapshot", "~"),
    ] {
        let block = find(text);
        assert_eq!(block.metadata.gutter[0].chunk[4].text, sign, "{text}");
    }
    assert!(
        find("}")
            .metadata
            .visible_decoration
            .iter()
            .any(|mark| mark.capture == "ForgeInlineAddBg"
                && mark.range.start.column == 0
                && mark.range.end.column == 1)
    );
    // The call survives at the new binding. Only its prefix and the new
    // reference are additions, independent of the selected condition.
    for (line, start, end) in [
        (
            "const snapshot = this.publish(order, events)",
            0,
            "const snapshot = ".len(),
        ),
        ("return snapshot", "return ".len(), "return snapshot".len()),
    ] {
        let block = find(line);
        let additions: Vec<_> = block
            .metadata
            .visible_decoration
            .iter()
            .filter(|mark| {
                matches!(
                    mark.capture.as_str(),
                    "ForgeInlineAddBg" | "ForgeModifyRange"
                )
            })
            .map(|mark| (mark.range.start.column, mark.range.end.column))
            .collect();
        assert_eq!(additions, [(start, end)], "{line}");
        assert!(
            !block
                .metadata
                .gutter
                .iter()
                .any(|mark| mark.chunk[0].capture == "ForgeInlineRemovedText")
        );
    }
    assert!(
        !loaded
            .block
            .iter()
            .any(|block| block.text.row(0) == Some("return this.publish(order, events)"))
    );
    let target = body_location(file(&snapshot, "order.ts", None), &loaded, find("}"), 0);
    let command = captured(&snapshot, target.clone(), 2, "stage");
    let forge_status::StatusAction::Accepted(_, ticket) = service
        .act(
            command,
            Some(StatusSelection {
                target: vec![target],
            }),
        )
        .await
        .unwrap()
    else {
        panic!("expected stage")
    };
    ticket.finish().await.unwrap();
    assert_eq!(
        git(root, &["show", ":order.ts"]),
        format!("{condition}return this.publish(order, events)\n").as_bytes()
    );
}

use std::{fs, sync::Arc, time::Duration};

use forge_buffer::{
    block::{GapDirection, GapExpansion, TextPosition},
    identity::{DocumentId, InputSequence, ViewId},
    patch::BufferSnapshot,
};
use forge_diff::engine::DiffEngine;
use forge_git::{snapshot::LineStats, store::RepositoryStore, writer::GitWriteService};
use forge_syntax::syntax::SourceAnalysis;

use forge_git::test_support::{
    add_detached_worktree, head_commit, init_repository, lfs_pointer, set_config, set_identity,
    stage, stage_and_commit,
};

use forge_status::protocol::StatusFile;
use forge_status::{
    BodyState, StatusAction, StatusInput, StatusLocation, StatusSection, StatusService,
    StatusSnapshot,
};

/// Open a working tree with the default diff preferences.
trait OpenStatus {
    async fn open(
        &self,
        id: DocumentId,
        path: std::path::PathBuf,
    ) -> forge_status::error::Result<StatusSnapshot>;
}

impl OpenStatus for StatusService {
    async fn open(
        &self,
        id: DocumentId,
        path: std::path::PathBuf,
    ) -> forge_status::error::Result<StatusSnapshot> {
        let (snapshot, _) = self.open_with_view(id, path, Default::default()).await?;
        Ok(snapshot)
    }
}

#[tokio::test]
async fn pending_write_returns_its_typed_cancellation_failure() {
    use forge_git::{GitError, RepositoryPath, mutation::OperationId, writer::GitWriteAction};

    let (directory, service, store, writer) = fixture().await;
    let root = directory.path();
    let snapshot = service
        .open(DocumentId("cancelled-stage".into()), root.to_owned())
        .await
        .unwrap();
    let repository = store.open(root.to_owned()).await.unwrap().unwrap();
    let blocker = writer
        .reserve(
            repository,
            GitWriteAction::Stage {
                path: vec![RepositoryPath::new(b"sample.txt".to_vec()).unwrap()],
            },
        )
        .unwrap();
    let StatusAction::Accepted(accepted, ticket) = service
        .act(input(&snapshot, "sample.txt", 1, "stage"), None)
        .await
        .unwrap()
    else {
        panic!("expected staging to be queued");
    };
    store
        .writes
        .cancel(OperationId::from_value(accepted.operation_id).unwrap());
    drop(blocker);

    let error = ticket.finish().await.unwrap_err();
    assert!(
        matches!(&error, forge_status::StatusError::WriteFailure { primary, secondary }
            if matches!(primary.as_ref(), GitError::Rejected(_)) && secondary.is_empty()),
        "{error:?}"
    );
}

async fn fixture() -> (
    tempfile::TempDir,
    StatusService,
    Arc<RepositoryStore>,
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
    let (service, store, writer) = status_service();
    (directory, service, store, writer)
}

fn status_service() -> (StatusService, Arc<RepositoryStore>, Arc<GitWriteService>) {
    let store = Arc::new(RepositoryStore::default());
    let pool = Arc::new(forge_syntax::workers::AnalysisPool::new(
        forge_syntax::workers::PoolLimits {
            workers: 4,
            jobs: 4,
        },
    ));
    let syntax = SourceAnalysis::new(pool.clone());
    let diff = DiffEngine::new(Arc::clone(&store.analysis), syntax.clone(), pool);
    let writer = Arc::new(GitWriteService::new(Arc::clone(&store)));
    let service = StatusService::new(
        Arc::clone(&store),
        Arc::clone(&diff),
        syntax,
        Arc::clone(&writer),
    );
    (service, store, writer)
}

#[tokio::test]
async fn status_watch_reports_external_linked_worktree_index_changes() {
    let (temp, service, _, _) = fixture().await;
    let linked = temp.path().join("linked");
    add_detached_worktree(temp.path(), &linked, head_commit(temp.path()));
    fs::write(linked.join("new.txt"), "new\n").unwrap();
    let document = DocumentId("linked-watch".into());
    service
        .open(document.clone(), linked.clone())
        .await
        .unwrap();
    let (send, mut receive) = tokio::sync::mpsc::unbounded_channel();
    service
        .watch_worktree(&document, move |error| {
            std::future::ready(send.send(error).is_ok())
        })
        .await
        .unwrap();
    assert_eq!(receive.recv().await, Some(None));
    stage(&linked, &["new.txt"]);
    assert_eq!(receive.recv().await, Some(None));
}

#[tokio::test]
async fn successive_ignores_from_one_revision_move_both_selected_paths() {
    let (directory, service, _, _) = fixture().await;
    let markers = tempfile::tempdir().unwrap();
    service
        .configure_ignored_directory(markers.path().into())
        .unwrap();
    fs::write(directory.path().join("second.txt"), "second\n").unwrap();
    let snapshot = service
        .open(DocumentId("rapid-ignore".into()), directory.path().into())
        .await
        .unwrap();
    for (sequence, name) in [(1, "sample.txt"), (2, "second.txt")] {
        let action = service
            .act(input(&snapshot, name, sequence, "ignore"), None)
            .await
            .unwrap();
        let forge_status::StatusAction::Delta(Some(delta)) = action else {
            panic!("missing marker update")
        };
        assert_eq!(delta.file.len(), 1);
        assert_eq!(delta.file[0].path, name);
        assert_eq!(delta.file[0].section, StatusSection::Ignored);
    }
    let reopened = service
        .open(DocumentId("saved-markers".into()), directory.path().into())
        .await
        .unwrap();
    assert_eq!(reopened.file.len(), 2);
    assert!(
        reopened
            .file
            .iter()
            .all(|file| file.section == StatusSection::Ignored)
    );
}

#[tokio::test]
async fn whole_stage_replaces_loaded_staged_hunks_without_recovery() {
    let (directory, service, _, _) = fixture().await;
    stage(directory.path(), &["sample.txt"]);
    fs::write(directory.path().join("sample.txt"), "final contents\n").unwrap();
    let snapshot = service
        .open(DocumentId("loaded-stage".into()), directory.path().into())
        .await
        .unwrap();
    for (sequence, section) in [(1, StatusSection::Staged), (2, StatusSection::Unstaged)] {
        let id = file(&snapshot, "sample.txt", Some(section)).id;
        service
            .demand(captured(
                &snapshot,
                StatusLocation::File { id },
                sequence,
                "demand",
            ))
            .await
            .unwrap();
    }
    let id = file(&snapshot, "sample.txt", Some(StatusSection::Unstaged)).id;
    let action = service
        .act(
            captured(&snapshot, StatusLocation::File { id }, 3, "stage"),
            None,
        )
        .await
        .unwrap();
    let forge_status::StatusAction::Accepted(accepted, ticket) = action else {
        panic!("missing prediction")
    };
    ticket.finish().await.unwrap();
    assert!(!accepted.update.resync, "{:?}", accepted.update.diagnostic);
}

#[tokio::test]
async fn absent_worktree_file_keeps_its_path_for_the_editor_to_report() {
    let (directory, service, _, _) = fixture().await;
    fs::write(directory.path().join("added.txt"), "staged contents\n").unwrap();
    stage(directory.path(), &["added.txt"]);
    fs::remove_file(directory.path().join("added.txt")).unwrap();
    let snapshot = service
        .open(DocumentId("missing-added".into()), directory.path().into())
        .await
        .unwrap();
    let id = file(&snapshot, "added.txt", Some(StatusSection::Staged)).id;
    let opened = service
        .open_target(captured(&snapshot, StatusLocation::File { id }, 1, "open"))
        .await
        .unwrap();
    assert_eq!(opened.kind, "open_file");
    assert!(opened.path.ends_with("/added.txt"));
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
        let forge_status::StatusAction::Accepted(accepted, ticket) = service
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
        assert_eq!(
            delta
                .section_edit
                .iter()
                .map(|edit| edit.file.len())
                .sum::<usize>(),
            1
        );
        ticket.finish().await.unwrap();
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
    let forge_status::StatusAction::Write(ticket) = service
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
    assert!(delta.file.is_empty());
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
        let forge_status::StatusAction::Accepted(accepted, ticket) = service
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
        (3, StatusSection::Staged, "discard", &old, b"old\n"),
    ] {
        let _ = file(&snapshot, asset, Some(section));
        let _ = file(&snapshot, "sample.txt", Some(section));
        let command = captured(
            &snapshot,
            StatusLocation::Section { section },
            sequence,
            action,
        );
        let outcome = match (action, service.act(command, None).await.unwrap()) {
            ("discard", StatusAction::Write(ticket)) => ticket.finish().await.unwrap(),
            ("stage" | "unstage", StatusAction::Accepted(_, ticket)) => {
                ticket.finish().await.unwrap()
            }
            _ => panic!("expected {action} to submit a Git write"),
        };
        assert!(outcome.failures.is_empty(), "{outcome:?}");
        assert!(outcome.settlement_diagnostic.is_none(), "{outcome:?}");
        assert!(
            outcome.target.len() == 2
                && outcome
                    .target
                    .iter()
                    .all(|target| target.state == forge_git::writer::WriteTargetState::Completed),
            "{outcome:?}"
        );
        assert_eq!(
            git(root, &["show", ":asset.ts"]),
            expected_pointer.as_bytes()
        );
        assert_eq!(git(root, &["show", ":sample.txt"]), expected_text);
        let worktree = if action == "discard" {
            git(root, &["cat-file", "--filters", "HEAD:asset.ts"])
        } else {
            new.as_bytes().to_vec()
        };
        assert_eq!(std::fs::read(root.join(asset)).unwrap(), worktree);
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
    let StatusAction::Accepted(_, ticket) = service
        .act(
            captured(
                &snapshot,
                StatusLocation::Section {
                    section: StatusSection::Unstaged,
                },
                1,
                "stage",
            ),
            None,
        )
        .await
        .unwrap()
    else {
        panic!("expected staging to be queued");
    };
    let outcome = ticket.finish().await.unwrap();
    assert!(outcome.settlement_diagnostic.is_none());
    assert_eq!(
        forge_git::test_support::git(root, &["diff", "--cached", "--name-only"]),
        b"sample.txt\n"
    );
}

/// Preserve Unstage All across replay, narrowing the Git command if the index gained a neighbor.
#[tokio::test]
async fn queued_unstage_all_checks_root_coverage_at_execution() {
    use forge_git::{RepositoryPath, test_support::git, writer::GitWriteAction};
    for late_file in [false, true] {
        let (directory, service, store, writer) = fixture().await;
        let root = directory.path();
        let id = DocumentId("queued-all".into());
        let initial = service.open(id.clone(), root.to_owned()).await.unwrap();
        let repository = store.open(root.to_owned()).await.unwrap().unwrap();
        // Hold queue order until both keystrokes have been accepted against the prediction.
        let blocker = writer
            .reserve(
                repository,
                GitWriteAction::Stage {
                    path: vec![RepositoryPath::new(b"sample.txt".to_vec()).unwrap()],
                },
            )
            .unwrap();
        let StatusAction::Accepted(_, stage_ticket) = service
            .act(
                captured(
                    &initial,
                    StatusLocation::Section {
                        section: StatusSection::Unstaged,
                    },
                    1,
                    "stage",
                ),
                None,
            )
            .await
            .unwrap()
        else {
            panic!("expected staging to be queued");
        };
        let predicted = service.snapshot(&id).await.unwrap();
        assert_eq!(predicted.pending.len(), 1);
        let StatusAction::Accepted(_, unstage_ticket) = service
            .act(
                captured(
                    &predicted,
                    StatusLocation::Section {
                        section: StatusSection::Staged,
                    },
                    2,
                    "unstage",
                ),
                None,
            )
            .await
            .unwrap()
        else {
            panic!("expected unstaging to be queued");
        };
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
            outcome.target[0].state,
            forge_git::writer::WriteTargetState::Completed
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
        let command = captured(
            &snapshot,
            StatusLocation::File { id: selected.id },
            sequence,
            action,
        );
        let StatusAction::Accepted(_, ticket) = service.act(command, None).await.unwrap() else {
            panic!("expected {action} to be queued");
        };
        let outcome = ticket.finish().await.unwrap();
        assert!(
            outcome.settlement_diagnostic.is_none()
                && outcome.target.len() == 1
                && outcome.target[0].state == forge_git::writer::WriteTargetState::Completed,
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

/// Display local LFS text without enabling line writes or running a clean filter.
#[tokio::test]
async fn hydrated_lfs_displays_payload_diff_without_line_writes() {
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
        let update = service
            .demand(input(&snapshot, "sample.spec.ts", 2, "demand"))
            .await
            .unwrap();
        let loaded = update.snapshot.as_ref().unwrap();
        let text = rows(loaded).join("\n");
        assert!(
            text.contains("value = 2") && !text.contains("value = 1"),
            "{text}"
        );
        let row = loaded
            .block
            .iter()
            .find(|block| block.text.row(0) == Some(content.trim_end()))
            .unwrap();
        assert!(row.metadata.gutter.iter().any(|mark| {
            mark.position.column == "export const value = ".len()
                && mark
                    .chunk
                    .iter()
                    .any(|chunk| chunk.text == "1" && chunk.capture == "ForgeInlineRemovedText")
        }));
        assert!(!text.contains("oid sha256:"));
        let location = body_location(
            file(&snapshot, "sample.spec.ts", None),
            loaded,
            &loaded.block[0],
            0,
        );
        let selection = forge_status::StatusSelection {
            target: vec![location.clone()],
        };
        for (sequence, action) in [(3, "stage"), (4, "discard")] {
            let command = captured(&snapshot, location.clone(), sequence, action);
            assert!(service.act(command, Some(selection.clone())).await.is_err());
        }
        assert_eq!(
            std::fs::read_to_string(root.join("sample.spec.ts")).unwrap(),
            content
        );
        assert_eq!(std::fs::read(root.join(".git/index")).unwrap(), index);
    }
}

#[tokio::test]
async fn separated_lfs_text_edits_unstage_together_from_a_body_row() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let gap = "unchanged\n".repeat(12);
    let (old, _) = lfs_pointer(
        &root.join(".git/lfs"),
        format!("before\n{gap}old end\n").as_bytes(),
    );
    let (new, _) = lfs_pointer(
        &root.join(".git/lfs"),
        format!("after\n{gap}new end\n").as_bytes(),
    );
    fs::write(root.join(".gitattributes"), "*.lfs filter=lfs -text\n").unwrap();
    fs::write(root.join("source.lfs"), &old).unwrap();
    stage_and_commit(root, &[".gitattributes", "source.lfs"], "text baseline");
    fs::write(root.join("source.lfs"), &new).unwrap();
    stage(root, &["source.lfs"]);
    let snapshot = service
        .open(DocumentId("whole-lfs".into()), root.into())
        .await
        .unwrap();
    let file = file(&snapshot, "source.lfs", Some(StatusSection::Staged));
    let update = service
        .demand(input(&snapshot, "source.lfs", 1, "demand"))
        .await
        .unwrap();
    let body = update.snapshot.unwrap();
    assert_eq!(
        body.block
            .iter()
            .map(|block| block.metadata.fold.len())
            .sum::<usize>(),
        1
    );
    let row = body
        .block
        .iter()
        .find(|block| {
            block
                .text
                .wire_rows()
                .iter()
                .any(|text| text.contains("new end"))
        })
        .unwrap();
    let StatusAction::Accepted(_, ticket) = service
        .act(
            captured(&snapshot, body_location(file, &body, row, 0), 2, "unstage"),
            None,
        )
        .await
        .unwrap()
    else {
        panic!("expected unstaging to be queued");
    };
    ticket.finish().await.unwrap();
    assert_eq!(
        forge_git::test_support::git(root, &["show", ":source.lfs"]),
        old.as_bytes()
    );
    assert_eq!(fs::read(root.join("source.lfs")).unwrap(), new.as_bytes());
}

#[tokio::test]
async fn binary_size_summary_uses_payload_bytes_for_git_and_lfs() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let old = vec![0; 100_000];
    let (pointer, _) = lfs_pointer(&root.join(".git/lfs"), &old);
    fs::write(root.join(".gitattributes"), "*.lfs filter=lfs -text\n").unwrap();
    fs::write(root.join("plain.bin"), &old).unwrap();
    fs::write(root.join("stored.lfs"), pointer).unwrap();
    stage_and_commit(
        root,
        &[".gitattributes", "plain.bin", "stored.lfs"],
        "binary baseline",
    );
    for path in ["plain.bin", "stored.lfs"] {
        fs::write(root.join(path), vec![0; 75_000]).unwrap();
    }
    let snapshot = service
        .open(DocumentId("binary".into()), root.into())
        .await
        .unwrap();
    for (sequence, path) in [(1, "plain.bin"), (2, "stored.lfs")] {
        let body = service
            .demand(input(&snapshot, path, sequence, "demand"))
            .await
            .unwrap();
        assert_eq!(body.state, BodyState::Ready);
        assert_eq!(
            rows(body.snapshot.as_ref().unwrap()),
            ["Binary: 0.100 → 0.075 MB (−0.025 MB, −25.00%)"]
        );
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
    .map(|file| forge_status::protocol::CountTarget {
        id: file.id,
        generation: file.generation,
    });
    let page = service
        .line_counts(&snapshot.document, targets.to_vec())
        .await
        .unwrap();
    for count in &page[..2] {
        let chunks = count.suffix.as_ref().unwrap();
        assert_eq!(chunks.len(), 1);
        assert_eq!(
            (chunks[0].text.as_str(), chunks[0].capture.as_str()),
            (" lfs", "ForgeMuted")
        );
    }
    assert_eq!(
        page.iter().map(|count| &count.stats).collect::<Vec<_>>(),
        [
            &LineStats::Lfs,
            &LineStats::Lfs,
            &LineStats::Exact {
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

fn input(snapshot: &StatusSnapshot, filename: &str, sequence: u64, action: &str) -> StatusInput {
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

/// Stage and unstage both raw additions from anywhere in their displayed group.
#[tokio::test]
async fn displayed_group_selects_the_same_edits_from_each_row() {
    use forge_git::test_support::git;
    let (directory, service, _, _) = fixture().await;
    let path = directory.path();
    let content = b"first\nold\nsecond\n";
    std::fs::write(path.join("sample.txt"), content).unwrap();
    let id = DocumentId("grouped".into());
    service.open(id.clone(), path.to_owned()).await.unwrap();
    let mut sequence = 0;
    for index in [3, 1, 2, 0] {
        for action in ["stage", "unstage"] {
            let snapshot = service.snapshot(&id).await.unwrap();
            let record = file(&snapshot, "sample.txt", None);
            sequence += 1;
            service
                .demand(input(&snapshot, "sample.txt", sequence, "demand"))
                .await
                .unwrap();
            let loaded = body(&service, &snapshot, record).await;
            assert_eq!(rows(&loaded), ["@@ +2 -0", "first", "old", "second"]);
            let location = body_location(record, &loaded, &loaded.block[index], 0);
            sequence += 1;
            let forge_status::StatusAction::Accepted(accepted, ticket) = service
                .act(captured(&snapshot, location, sequence, action), None)
                .await
                .unwrap()
            else {
                panic!("expected accepted group")
            };
            let origin = accepted.update.origin.as_ref().unwrap();
            assert_eq!(origin.sequence, InputSequence(sequence));
            if sequence == 2 {
                forge_test_support::protocol::assert_matches_recording(
                    "status-origin.json",
                    origin,
                );
            }
            ticket.finish().await.unwrap();
            let expected: &[u8] = if action == "stage" { content } else { b"old\n" };
            assert_eq!(
                git(path, &["show", ":sample.txt"]),
                expected,
                "{action} from block {index}"
            );
        }
    }
}

/// Gap controls carry no Git target. Expansion leaves each heading's raw edits intact.
#[tokio::test]
async fn expanding_context_preserves_displayed_hunk_stage_and_unstage() {
    use forge_git::test_support::git;
    let (directory, service, _, _) = fixture().await;
    let path = directory.path();
    let baseline = format!(
        "pub fn sample() {{\n{}    old();\n}}\n{}pub fn other() {{ old(); }}\n",
        "    keep();\n".repeat(12),
        "\n".repeat(16)
    );
    let first = baseline.replacen("old()", "new()", 1);
    std::fs::write(path.join("sample.rs"), &baseline).unwrap();
    stage_and_commit(path, &["sample.rs"], "before omitted context");
    std::fs::write(
        path.join("sample.rs"),
        first.replace("old()", "other_new()"),
    )
    .unwrap();
    let id = DocumentId("omitted".into());
    service.open(id.clone(), path.to_owned()).await.unwrap();
    for (sequence, action, expected) in [(1, "stage", &first), (6, "unstage", &baseline)] {
        let snapshot = service.snapshot(&id).await.unwrap();
        let record = file(
            &snapshot,
            "sample.rs",
            Some(if action == "stage" {
                StatusSection::Unstaged
            } else {
                StatusSection::Staged
            }),
        );
        service
            .demand(captured(
                &snapshot,
                StatusLocation::File { id: record.id },
                sequence,
                "demand",
            ))
            .await
            .unwrap();
        let loaded = body(&service, &snapshot, record).await;
        let gap = loaded
            .block
            .iter()
            .find(|block| block.metadata.gaps.iter().any(|gap| gap.up && !gap.down))
            .unwrap_or_else(|| panic!("missing omitted context in {:?}", rows(&loaded)));
        assert!(gap.metadata.source_anchor.is_none() && gap.metadata.target.is_empty());
        let location = body_location(record, &loaded, gap, 0);
        let visual = forge_status::StatusSelection {
            target: vec![location.clone()],
        };
        let rejected = service
            .act(
                captured(&snapshot, location.clone(), sequence + 1, action),
                Some(visual),
            )
            .await
            .err()
            .expect("an omission cannot be selected as a line");
        assert!(
            rejected
                .to_string()
                .contains("selected row has no action target"),
            "{rejected}"
        );
        assert!(
            service
                .act(
                    captured(&snapshot, location.clone(), sequence + 2, action),
                    None
                )
                .await
                .is_err()
        );
        let control = &gap.metadata.gaps[0];
        service
            .expand_gap(
                captured(&snapshot, location, sequence + 3, "expand_gap"),
                GapExpansion {
                    id: control.id.clone(),
                    remaining: control.remaining,
                    direction: GapDirection::Up,
                },
            )
            .await
            .unwrap();
        let expanded = body(&service, &snapshot, record).await;
        assert!(rows(&expanded).len() > rows(&loaded).len());
        let heading = expanded
            .block
            .iter()
            .find(|block| block.text.row(0).is_some_and(|row| row.starts_with("@@")))
            .unwrap();
        let location = body_location(record, &expanded, heading, 0);
        let forge_status::StatusAction::Accepted(_, ticket) = service
            .act(captured(&snapshot, location, sequence + 4, action), None)
            .await
            .unwrap()
        else {
            panic!("expected accepted hunk after expanding context")
        };
        ticket.finish().await.unwrap();
        assert_eq!(
            git(path, &["show", ":sample.rs"]),
            expected.as_bytes(),
            "{action}"
        );
    }
}

#[tokio::test]
async fn status_gap_rejects_stale_requests_and_expands_from_both_ends() {
    let (directory, service, _, _) = fixture().await;
    let path = directory.path().join("sample.txt");
    let context = (1..=36)
        .map(|line| format!("line {line}\n"))
        .collect::<String>();
    std::fs::write(&path, format!("old top\n{context}old bottom\n")).unwrap();
    stage_and_commit(directory.path(), &["sample.txt"], "before separated edits");
    std::fs::write(path, format!("top\n{context}bottom\n")).unwrap();
    let document = DocumentId("status-gap".into());
    let snapshot = service
        .open(document.clone(), directory.path().to_owned())
        .await
        .unwrap();
    let record = file(&snapshot, "sample.txt", None);
    service
        .demand(input(&snapshot, "sample.txt", 1, "demand"))
        .await
        .unwrap();
    for (sequence, direction, remaining) in [(2, GapDirection::Down, 36), (3, GapDirection::Up, 26)]
    {
        let loaded = body(&service, &snapshot, record).await;
        let block = loaded
            .block
            .iter()
            .find(|block| !block.metadata.gaps.is_empty())
            .unwrap();
        let control = &block.metadata.gaps[0];
        assert_eq!(control.remaining, remaining);
        if sequence == 2 {
            let mut recorded = control.clone();
            recorded.id = "sample-gap".into();
            forge_test_support::protocol::assert_matches_recording("status-gap.json", &recorded);
        }
        let input = captured(
            &snapshot,
            body_location(record, &loaded, block, control.row),
            sequence,
            "expand_gap",
        );
        let gap = GapExpansion {
            id: control.id.clone(),
            remaining,
            direction,
        };
        let mut replaced = input.clone();
        if let StatusLocation::Body { generation, .. } = &mut replaced.location {
            *generation += 1;
        }
        assert!(service.expand_gap(replaced, gap.clone()).await.is_err());
        let mut stale = gap.clone();
        stale.remaining += 1;
        assert!(service.expand_gap(input.clone(), stale).await.is_err());
        let update = service
            .expand_gap(input.clone(), gap.clone())
            .await
            .unwrap();
        assert_eq!(update.patch.unwrap().base, loaded.revision);
        assert!(service.expand_gap(input, gap).await.is_err());
    }
    let expanded = body(&service, &snapshot, record).await;
    let lines = rows(&expanded)
        .into_iter()
        .filter(|text| text.starts_with("line "))
        .collect::<Vec<_>>();
    assert_eq!(
        lines,
        context
            .lines()
            .take(10)
            .chain(context.lines().skip(26))
            .collect::<Vec<_>>()
    );
    let bar = expanded
        .block
        .iter()
        .find(|block| !block.metadata.gaps.is_empty())
        .unwrap();
    let control = &bar.metadata.gaps[0];
    assert_eq!(control.remaining, 16);
    let request = captured(
        &snapshot,
        body_location(record, &expanded, bar, control.row),
        4,
        "expand_gap",
    );
    assert!(service.close(&document));
    assert!(
        service
            .expand_gap(
                request,
                GapExpansion {
                    id: control.id.clone(),
                    remaining: control.remaining,
                    direction: GapDirection::Down,
                }
            )
            .await
            .is_err()
    );
}

#[tokio::test]
async fn plain_text_value_edit_has_one_combined_target() {
    use forge_git::test_support::{git, stage_and_commit};
    use forge_status::StatusSelection;

    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let sources = forge_diff::test_support::fixture("text/changed_value");
    let original = sources.before.as_bytes();
    let revised = sources.after.as_bytes();
    fs::write(root.join("sample.txt"), original).unwrap();
    stage_and_commit(root, &["sample.txt"], "before");
    fs::write(root.join("sample.txt"), revised).unwrap();
    let snapshot = service
        .open(DocumentId("paired".into()), root.to_owned())
        .await
        .unwrap();
    let loaded = service
        .demand(input(&snapshot, "sample.txt", 1, "demand"))
        .await
        .unwrap()
        .snapshot
        .unwrap();
    let record = file(&snapshot, "sample.txt", Some(StatusSection::Unstaged));
    let changed: Vec<_> = loaded
        .block
        .iter()
        .filter(|row| {
            row.metadata
                .gutter
                .iter()
                .any(|g| g.chunk.iter().any(|chunk| chunk.text == "~"))
        })
        .collect();
    assert_eq!(changed.len(), 1);
    let combined = changed[0];
    assert_eq!(combined.text.row(0), Some("color = green"));
    assert!(!rows(&loaded).contains(&"color = blue"));
    let anchor = combined.metadata.source_anchor.as_ref().unwrap();
    assert_eq!((&anchor.before, &anchor.after), (&Some(1..2), &Some(1..2)));
    let position = TextPosition { row: 0, column: 0 };
    let original_target = combined.target_at(position).unwrap();
    assert_eq!(
        combined.metadata.replacement_target.as_ref(),
        Some(&combined.id)
    );
    service
        .source_section(captured(
            &snapshot,
            body_location(record, &loaded, combined, 0),
            2,
            "toggle_replacement",
        ))
        .await
        .unwrap();

    let split = body(&service, &snapshot, record).await;
    let pair = split
        .block
        .windows(2)
        .find(|pair| {
            pair[0].text.row(0) == Some("color = blue")
                && pair[1].text.row(0) == Some("color = green")
        })
        .expect("old and new rows in source order");
    assert_eq!(pair[1].id, combined.id);
    for row in pair {
        assert_eq!(row.metadata.replacement_target.as_ref(), Some(&combined.id));
        assert_eq!(row.target_at(position), Some(original_target));
    }
    service
        .source_section(captured(
            &snapshot,
            body_location(record, &split, &pair[1], 0),
            3,
            "toggle_replacement",
        ))
        .await
        .unwrap();
    let restored = body(&service, &snapshot, record).await;
    assert_eq!(rows(&restored), rows(&loaded));
    let row = restored
        .block
        .iter()
        .find(|row| row.id == combined.id)
        .unwrap();
    assert_eq!(row.target_at(position), Some(original_target));
    assert_eq!(row.metadata.source_anchor.as_ref(), Some(anchor));
    assert_eq!(git(root, &["show", ":sample.txt"]), original);
    let target = vec![body_location(record, &restored, row, 0)];
    let command = captured(&snapshot, target[0].clone(), 4, "stage");
    let forge_status::StatusAction::Accepted(_, ticket) = service
        .act(command, Some(StatusSelection { target }))
        .await
        .unwrap()
    else {
        panic!("expected accepted selection")
    };
    ticket.finish().await.unwrap();
    assert_eq!(git(root, &["show", ":sample.txt"]), revised);
}

#[tokio::test]
async fn selecting_displaced_edits_preserves_neighbors() {
    use forge_git::test_support::git;
    use forge_status::{StatusAction, StatusSelection};

    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let path = root.join("prepare.ts");
    let steps = (1..=10)
        .map(|number| format!("  prepareStep({number})\n"))
        .collect::<String>();
    let old = "  const fee = amount * 2";
    let new = "  const fee = amount * 30";
    let before =
        format!("export function prepare(amount: number) {{\n{old}\n{steps}  return fee\n}}\n");
    let moved =
        format!("export function prepare(amount: number) {{\n{steps}{new}\n  return fee\n}}\n");
    // Both endpoints share their display groups with edits outside the selected move.
    let worktree = moved
        .replace("prepareStep(2)", "prepareStep(200)")
        .replace("prepareStep(9)", "prepareStep(900)");
    fs::write(&path, &before).unwrap();
    stage_and_commit(root, &["prepare.ts"], "before moving fee calculation");
    fs::write(&path, &worktree).unwrap();
    let id = DocumentId("displaced-edits".into());
    service
        .open_with_view(
            id.clone(),
            root.to_owned(),
            forge_diff_view::view::DiffViewOptions {
                tree_sitter_diff: true,
                ..Default::default()
            },
        )
        .await
        .unwrap();

    let mut sequence = 0;
    for (action, section, expected) in [
        ("stage", StatusSection::Unstaged, &moved),
        ("unstage", StatusSection::Staged, &before),
    ] {
        let snapshot = service.snapshot(&id).await.unwrap();
        let record = file(&snapshot, "prepare.ts", Some(section));
        sequence += 1;
        service
            .demand(captured(
                &snapshot,
                StatusLocation::File { id: record.id },
                sequence,
                "demand",
            ))
            .await
            .unwrap();
        let mut loaded = body(&service, &snapshot, record).await;
        // A combined move exposes both raw endpoints when split.
        if let Some(combined) = loaded.block.iter().find(|block| {
            block.text.row(0) == Some(new) && block.metadata.replacement_target.is_some()
        }) {
            sequence += 1;
            service
                .source_section(captured(
                    &snapshot,
                    body_location(record, &loaded, combined, 0),
                    sequence,
                    "toggle_replacement",
                ))
                .await
                .unwrap();
            loaded = body(&service, &snapshot, record).await;
        }
        let endpoint = |text: &str| {
            let block = loaded
                .block
                .iter()
                .find(|block| block.text.row(0) == Some(text))
                .unwrap_or_else(|| panic!("missing {text} in {:?}", rows(&loaded)));
            body_location(record, &loaded, block, 0)
        };
        let removed = endpoint(old);
        let added = endpoint(new);
        let StatusLocation::Body {
            target: Some(left), ..
        } = &removed
        else {
            panic!("missing raw removal target")
        };
        let StatusLocation::Body {
            target: Some(right),
            ..
        } = &added
        else {
            panic!("missing raw addition target")
        };
        assert_ne!(left, right);

        if action == "stage" {
            let mut stale = added.clone();
            let mut mismatched = added.clone();
            if let StatusLocation::Body { generation, .. } = &mut stale {
                *generation += 1;
            }
            if let StatusLocation::Body { target, .. } = &mut mismatched {
                *target = Some(left.clone());
            }
            for unsafe_endpoint in [stale, mismatched] {
                sequence += 1;
                let selection = StatusSelection {
                    target: vec![removed.clone(), unsafe_endpoint],
                };
                let command = captured(&snapshot, removed.clone(), sequence, action);
                assert!(service.act(command, Some(selection)).await.is_err());
                assert_eq!(git(root, &["show", ":prepare.ts"]), before.as_bytes());
            }
        }
        sequence += 1;
        let command = captured(&snapshot, removed.clone(), sequence, action);
        let selection = StatusSelection {
            target: vec![removed, added],
        };
        let StatusAction::Accepted(_, ticket) =
            service.act(command, Some(selection)).await.unwrap()
        else {
            panic!("expected {action} to accept both raw edits")
        };
        ticket.finish().await.unwrap();
        assert_eq!(git(root, &["show", ":prepare.ts"]), expected.as_bytes());
        assert_eq!(git(root, &["show", ":sample.txt"]), b"old\n");
        assert_eq!(fs::read_to_string(&path).unwrap(), worktree);
    }
}

#[tokio::test]
async fn paired_rows_stage_only_the_selected_modification() {
    use forge_git::test_support::{git, stage_and_commit};
    use forge_status::StatusSelection;

    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    std::fs::write(root.join("sample.txt"), "quota = 4\n").unwrap();
    stage_and_commit(root, &["sample.txt"], "before");
    std::fs::write(root.join("sample.txt"), "announce()\nquota = 8\n").unwrap();
    let snapshot = service
        .open(DocumentId("paired".into()), root.to_owned())
        .await
        .unwrap();
    let loaded = service
        .demand(input(&snapshot, "sample.txt", 1, "demand"))
        .await
        .unwrap()
        .snapshot
        .unwrap();
    let target: Vec<_> = loaded
        .block
        .iter()
        .filter(|block| {
            block
                .metadata
                .gutter
                .iter()
                .any(|gutter| gutter.chunk.iter().any(|chunk| chunk.text == "~"))
        })
        .map(|block| body_location(&snapshot.file[0], &loaded, block, 0))
        .collect();
    assert_eq!(target.len(), 1);
    let command = captured(&snapshot, target[0].clone(), 2, "stage");
    let forge_status::StatusAction::Accepted(_, ticket) = service
        .act(command, Some(StatusSelection { target }))
        .await
        .unwrap()
    else {
        panic!("expected accepted selection")
    };
    ticket.finish().await.unwrap();
    assert_eq!(git(root, &["show", ":sample.txt"]), b"quota = 8\n");
}

/// A visual line still addresses exactly one side of a grouped edit.
#[tokio::test]
async fn visual_selection_leaves_other_group_members_in_place() {
    use forge_git::test_support::git;
    use forge_status::StatusSelection;
    let (directory, service, _, _) = fixture().await;
    let path = directory.path();
    std::fs::write(path.join("sample.txt"), b"first\nold\nsecond\n").unwrap();
    let id = DocumentId("visual".into());
    let snapshot = service.open(id.clone(), path.to_owned()).await.unwrap();
    let other = service
        .open(DocumentId("observer".into()), path.to_owned())
        .await
        .unwrap();
    let mut events = service.subscribe_updates();
    let loaded = service
        .demand(input(&snapshot, "sample.txt", 1, "demand"))
        .await
        .unwrap()
        .snapshot
        .unwrap();
    let location = body_location(&snapshot.file[0], &loaded, &loaded.block[3], 0);
    let selection = StatusSelection {
        target: vec![location.clone()],
    };
    let forge_status::StatusAction::Accepted(accepted, ticket) = service
        .act(captured(&snapshot, location, 2, "stage"), Some(selection))
        .await
        .unwrap()
    else {
        panic!("expected accepted selection")
    };
    ticket.finish().await.unwrap();
    assert_eq!(git(path, &["show", ":sample.txt"]), b"old\nsecond\n");
    let mut received_acceptance = false;
    while let Ok(event) = events.try_recv() {
        if event.operation_id == accepted.operation_id {
            assert_eq!(
                event.origin.is_some(),
                event.document == id && event.phase == "accepted"
            );
            received_acceptance |= event.document == other.document && event.phase == "accepted";
        }
    }
    assert!(received_acceptance);
}

#[tokio::test]
async fn branch_inline_jump_opens_the_worktree_for_both_sides() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let path = root.join("lantern.ts");
    let original = "const light = tune(amber);\n";
    fs::write(&path, original).unwrap();
    stage_and_commit(root, &["lantern.ts"], "initial lantern");
    let base = head_commit(root);
    fs::write(&path, "const light = tune(blue);\n").unwrap();
    stage(root, &["lantern.ts"]);
    fs::write(&path, "const light = tune(gold);\n").unwrap();
    let snapshot = service
        .open_comparison(
            DocumentId("working-token-jump".into()),
            root.to_owned(),
            forge_git::revision::comparison::ComparisonRequest {
                reference: base.to_string(),
                head: None,
                worktree: true,
                path: None,
            },
            forge_diff_view::view::DiffViewOptions {
                tree_sitter_diff: true,
                ..Default::default()
            },
        )
        .await
        .unwrap();
    let record = file(&snapshot, "lantern.ts", None);
    service
        .demand(input(&snapshot, "lantern.ts", 1, "demand"))
        .await
        .unwrap();
    let loaded = body(&service, &snapshot, record).await;
    let block = loaded
        .block
        .iter()
        .find(|block| block.text.row(0) == Some("const light = tune(gold);"))
        .unwrap();
    let mark = block
        .metadata
        .gutter
        .iter()
        .find(|g| g.chunk[0].text == "amber")
        .unwrap();
    let mut location = body_location(record, &loaded, block, 0);
    let StatusLocation::Body { position, .. } = &mut location else {
        unreachable!()
    };
    *position = mark.position;
    let deleted = service
        .open_target(captured(&snapshot, location.clone(), 2, "open_removed"))
        .await
        .unwrap();
    let current = service
        .open_target(captured(&snapshot, location, 3, "open"))
        .await
        .unwrap();
    assert_eq!(deleted.kind, "open_file");
    assert_eq!(deleted.path, current.path);
    assert_eq!(current.kind, "open_file");
    assert_eq!(
        std::fs::canonicalize(&current.path).unwrap(),
        std::fs::canonicalize(path).unwrap()
    );
}

#[tokio::test]
async fn branch_diff_opens_both_sides_in_a_changed_checkout() {
    use forge_git::revision::comparison::ComparisonRequest;
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let path = root.join("sample.txt");
    fs::write(&path, "replacement\nadded\n").unwrap();
    stage(root, &["sample.txt"]);
    let snapshot = service
        .open_comparison(
            DocumentId("branch-jump".into()),
            root.to_owned(),
            ComparisonRequest {
                reference: head_commit(root).to_string(),
                head: None,
                worktree: true,
                path: None,
            },
            Default::default(),
        )
        .await
        .unwrap();
    let record = file(&snapshot, "sample.txt", None);
    service
        .demand(input(&snapshot, "sample.txt", 1, "demand"))
        .await
        .unwrap();
    let loaded = body(&service, &snapshot, record).await;
    for (sequence, text, line) in [(2, "added", 1), (3, "old", 0), (4, "added", 1)] {
        if sequence == 4 {
            fs::write(&path, "different checkout\n").unwrap();
        }
        let block = loaded
            .block
            .iter()
            .find(|block| block.text.row(0) == Some(text))
            .unwrap();
        let target = service
            .open_target(captured(
                &snapshot,
                body_location(record, &loaded, block, 0),
                sequence,
                "open",
            ))
            .await
            .unwrap();
        assert_eq!((target.kind, target.row), ("open_file", line));
        assert_eq!(
            std::fs::canonicalize(target.path).unwrap(),
            std::fs::canonicalize(&path).unwrap()
        );
    }
}

#[tokio::test]
async fn branch_review_moves_only_selected_visual_line_without_writing_index() {
    use forge_git::revision::comparison::ComparisonRequest;
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    fs::write(root.join("sample.txt"), b"staged-only\n").unwrap();
    stage(root, &["sample.txt"]);
    fs::write(root.join("sample.txt"), b"first\nold\nsecond\n").unwrap();
    let index = fs::read(root.join(".git/index")).unwrap();
    let request = ComparisonRequest {
        reference: head_commit(root).to_string(),
        head: None,
        worktree: true,
        path: None,
    };
    let initial = service
        .open_comparison(
            DocumentId("branch-review".into()),
            root.to_owned(),
            request.clone(),
            Default::default(),
        )
        .await
        .unwrap();
    let loaded = service
        .demand(input(&initial, "sample.txt", 1, "demand"))
        .await
        .unwrap()
        .snapshot
        .unwrap();
    let (block, row) = loaded
        .block
        .iter()
        .find_map(|block| {
            let row = block
                .text
                .wire_rows()
                .into_iter()
                .position(|row| row.ends_with("first"))?;
            Some((block, row))
        })
        .unwrap();
    let location = body_location(&initial.file[0], &loaded, block, row);
    let reviewed = service
        .review(
            captured(&initial, location.clone(), 2, "viewed"),
            Some(forge_status::StatusSelection {
                target: vec![location],
            }),
        )
        .await
        .unwrap();
    assert_eq!(reviewed.file.len(), 2);
    service.close(&initial.document);
    drop(service);
    let (service, _, _) = status_service();
    let filtered = service
        .open_comparison(
            DocumentId("branch-review-file".into()),
            root.to_owned(),
            ComparisonRequest {
                path: Some(forge_git::RepositoryPath::new(b"sample.txt".to_vec()).unwrap()),
                ..request
            },
            Default::default(),
        )
        .await
        .unwrap();
    for (sequence, section, included, excluded) in [
        (1, StatusSection::Staged, "first", "second"),
        (3, StatusSection::Unstaged, "second", "first"),
    ] {
        let file = file(&filtered, "sample.txt", Some(section));
        assert!(filtered.cursor_counts);
        assert_eq!(
            load_counts(&service, &filtered.document, file).await,
            LineStats::Exact {
                added: 1,
                deleted: 0
            }
        );
        let loaded = service
            .demand(captured(
                &filtered,
                StatusLocation::File { id: file.id },
                sequence,
                "demand",
            ))
            .await
            .unwrap()
            .snapshot
            .unwrap();
        let (block, row) = loaded
            .block
            .iter()
            .find_map(|block| {
                let row = block
                    .text
                    .wire_rows()
                    .iter()
                    .position(|row| row.ends_with(included))?;
                Some((block, row))
            })
            .unwrap();
        let target = service
            .open_target(captured(
                &filtered,
                body_location(file, &loaded, block, row),
                sequence + 1,
                "open",
            ))
            .await
            .unwrap();
        assert_eq!(target.kind, "open_file");
        assert_eq!(target.row, if included == "first" { 0 } else { 2 });
        let changed_rows: Vec<_> = loaded
            .block
            .iter()
            .flat_map(|block| {
                block
                    .text
                    .wire_rows()
                    .into_iter()
                    .enumerate()
                    .filter_map(|(row, text)| {
                        block
                            .target_at(TextPosition { row, column: 0 })
                            .map(|_| text)
                    })
            })
            .collect();
        assert!(
            changed_rows.iter().any(|row| row.ends_with(included)),
            "{changed_rows:?}"
        );
        assert!(
            !changed_rows.iter().any(|row| row.ends_with(excluded)),
            "{changed_rows:?}"
        );
    }
    assert_eq!(fs::read(root.join(".git/index")).unwrap(), index);
}

#[tokio::test]
async fn branch_review_marks_unstaged_lfs_payload_without_staging_it() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let (pointer, _) = lfs_pointer(&root.join(".git/lfs"), b"original payload");
    fs::write(root.join(".gitattributes"), "*.bin filter=lfs -text\n").unwrap();
    fs::write(root.join("tile.bin"), pointer).unwrap();
    let base = stage_and_commit(root, &[".gitattributes", "tile.bin"], "asset baseline");
    set_config(root, "filter \"lfs\"", "process", "");
    set_config(root, "filter \"lfs\"", "clean", "");
    set_config(root, "filter \"lfs\"", "required", "false");
    fs::write(root.join("tile.bin"), b"\0updated payload").unwrap();
    let index = fs::read(root.join(".git/index")).unwrap();
    let request = forge_git::revision::comparison::ComparisonRequest {
        reference: base.to_string(),
        head: None,
        worktree: true,
        path: None,
    };
    let snapshot = service
        .open_comparison(
            DocumentId("lfs-review".into()),
            root.into(),
            request.clone(),
            Default::default(),
        )
        .await
        .unwrap();
    service
        .review(input(&snapshot, "tile.bin", 1, "viewed"), None)
        .await
        .unwrap();
    let reopened = service
        .open_comparison(
            DocumentId("lfs-review-reopened".into()),
            root.into(),
            request,
            Default::default(),
        )
        .await
        .unwrap();
    file(&reopened, "tile.bin", Some(StatusSection::Staged));
    assert_eq!(fs::read(root.join(".git/index")).unwrap(), index);
    fs::write(root.join("tile.bin"), b"\0another payload").unwrap();
    service.refresh(&reopened.document).await.unwrap();
    file(
        &service.snapshot(&reopened.document).await.unwrap(),
        "tile.bin",
        Some(StatusSection::Unstaged),
    );
}

#[tokio::test]
async fn branch_diff_excludes_changes_only_on_the_base_branch() {
    use forge_git::{
        revision::comparison::ComparisonRequest,
        test_support::{create_branch, reset_index_to_head, set_head_branch},
    };
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    create_branch(root, "topic");
    fs::write(root.join("upstream.txt"), "upstream\n").unwrap();
    let upstream = stage_and_commit(root, &["upstream.txt"], "upstream only");
    set_head_branch(root, "topic");
    reset_index_to_head(root);
    stage_and_commit(root, &["sample.txt"], "topic only");
    let request = ComparisonRequest {
        reference: upstream.to_string(),
        head: None,
        worktree: true,
        path: None,
    };
    let snapshot = service
        .open_comparison(
            DocumentId("diverged".into()),
            root.to_owned(),
            request,
            Default::default(),
        )
        .await
        .unwrap();
    assert_eq!(snapshot.file.len(), 1);
    assert_eq!(snapshot.file[0].path, "sample.txt");
    let restored = service
        .restore_branch_index(
            input(&snapshot, "sample.txt", 1, "restore_branch_index"),
            None,
        )
        .await
        .unwrap();
    assert!(restored.file.is_empty());
    assert_eq!(fs::read(root.join("sample.txt")).unwrap(), b"old\n");
}

#[tokio::test]
async fn branch_review_counts_net_changes_between_base_and_saved_file() {
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    let base = head_commit(root);
    stage_and_commit(root, &["sample.txt"], "branch change");
    fs::write(root.join("sample.txt"), b"new\nstaged\n").unwrap();
    stage(root, &["sample.txt"]);
    fs::write(root.join("sample.txt"), b"new\nstaged\nunstaged\n").unwrap();
    fs::write(root.join("untracked.txt"), b"untracked\n").unwrap();
    let snapshot = service
        .open_comparison(
            DocumentId("branch-index-counts".into()),
            root.to_owned(),
            forge_git::revision::comparison::ComparisonRequest {
                reference: base.to_string(),
                head: None,
                worktree: true,
                path: None,
            },
            Default::default(),
        )
        .await
        .unwrap();
    assert_eq!(snapshot.file.len(), 1);
    let unviewed = file(&snapshot, "sample.txt", Some(StatusSection::Unstaged));
    assert!(snapshot.cursor_counts);
    assert_eq!(unviewed.stats, LineStats::Unknown);
    let target = forge_status::protocol::CountTarget {
        id: unviewed.id,
        generation: unviewed.generation,
    };
    let page = service
        .line_counts(&snapshot.document, vec![target])
        .await
        .unwrap();
    forge_test_support::protocol::assert_matches_recording_with_commits(
        "branch-review-counts.json",
        &(&snapshot, &page),
        &[(&base.to_string(), 'a')],
    );
    let expected = LineStats::Exact {
        added: 3,
        deleted: 1,
    };
    assert_eq!(page[0].stats, expected);
    let movement = service
        .review(input(&snapshot, "sample.txt", 1, "viewed"), None)
        .await
        .unwrap();
    assert!(movement.removed.is_empty());
    assert_eq!(movement.file.len(), 1);
    assert_eq!(movement.file[0].id, file(&snapshot, "sample.txt", None).id);
    assert_eq!(movement.section_edit.len(), 2);
    let viewed = service.snapshot(&snapshot.document).await.unwrap();
    let marked = file(&viewed, "sample.txt", Some(StatusSection::Staged));
    assert_eq!(
        load_counts(&service, &viewed.document, marked).await,
        expected
    );
    stage(root, &["sample.txt"]);
    assert!(
        service.refresh(&viewed.document).await.unwrap().is_none(),
        "staging alone changed the review"
    );
    fs::write(root.join("sample.txt"), b"").unwrap();
    stage(root, &["sample.txt"]);
    service.refresh(&snapshot.document).await.unwrap();
    let refreshed = service.snapshot(&snapshot.document).await.unwrap();
    let deleted = file(&refreshed, "sample.txt", Some(StatusSection::Unstaged));
    assert_eq!(deleted.stats, LineStats::Unknown);
    let target = forge_status::protocol::CountTarget {
        id: deleted.id,
        generation: deleted.generation,
    };
    let filters = forge_diff_view::source_filter::SourceFilters {
        deletes: true,
        ..Default::default()
    };
    let matches = service
        .filter_files(
            &refreshed.document,
            refreshed.revision,
            vec![target],
            filters,
        )
        .await
        .unwrap();
    assert!(!matches[0].matches);
    assert_eq!(
        load_counts(&service, &refreshed.document, deleted).await,
        LineStats::Exact {
            added: 0,
            deleted: 1
        }
    );
}

#[tokio::test]
async fn branch_review_refresh_uses_current_checkout_scope() {
    use forge_git::{
        revision::comparison::ComparisonRequest,
        test_support::{create_branch, set_head_branch},
    };
    let (directory, service, _, _) = fixture().await;
    let root = directory.path();
    stage(root, &["sample.txt"]);
    create_branch(root, "other-review-branch");
    let initial = service
        .open_comparison(
            DocumentId("branch-review-checkout".into()),
            root.to_owned(),
            ComparisonRequest {
                reference: head_commit(root).to_string(),
                head: None,
                worktree: true,
                path: None,
            },
            Default::default(),
        )
        .await
        .unwrap();
    let viewed = service
        .review(input(&initial, "sample.txt", 1, "viewed"), None)
        .await
        .unwrap();
    assert_eq!(viewed.file[0].section, StatusSection::Staged);
    let viewed = service.snapshot(&initial.document).await.unwrap();
    set_head_branch(root, "other-review-branch");
    assert!(
        service
            .review(input(&viewed, "sample.txt", 2, "unviewed"), None)
            .await
            .is_err()
    );
    let delta = service.refresh(&initial.document).await.unwrap().unwrap();
    assert_eq!(
        delta.head.unwrap().checkout.as_deref(),
        Some("refs/heads/other-review-branch")
    );
    let refreshed = service.snapshot(&initial.document).await.unwrap();
    assert_eq!(refreshed.file[0].section, StatusSection::Unstaged);
}

#[tokio::test]
async fn opening_publishes_all_headers_without_bodies_then_demand_adds_exact_rows() {
    let (directory, service, _, _) = fixture().await;
    let (snapshot, timing) = service
        .open_with_view(
            DocumentId("status".into()),
            directory.path().to_owned(),
            Default::default(),
        )
        .await
        .unwrap();
    assert_eq!(snapshot.file.len(), 1);
    assert_eq!(timing.file_count, snapshot.file.len());
    let record = file(&snapshot, "sample.txt", None);
    assert_eq!(record.change, "modified");
    assert_eq!(record.stats, LineStats::Unknown);
    let wire_timing = serde_json::to_value(timing).unwrap();
    let scan = &wire_timing["repository_observation"];
    assert_eq!(scan["line_stats_source_reads"], 0);
    assert!(scan["line_stats_preparation_us"].is_number());
    assert!(wire_timing["repository_observation_ms"].is_number());
    let target = forge_status::protocol::CountTarget {
        id: record.id,
        generation: record.generation,
    };
    let count = service
        .line_counts(&snapshot.document, vec![target])
        .await
        .unwrap();
    assert_eq!(
        count[0].stats,
        LineStats::Exact {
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
    let update = service
        .demand(input(&snapshot, "sample.txt", 1, "demand"))
        .await
        .unwrap();
    assert_eq!(update.state, BodyState::Ready);
    assert!(update.patch.is_none());
    assert_eq!(
        rows(&update.snapshot.unwrap()),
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
    use forge_status::protocol::CountTarget;
    let (directory, service, _, _) = fixture().await;
    let path = directory.path().join("sample.txt");
    std::fs::write(&path, "one\ntwo\n").unwrap();
    stage(directory.path(), &["sample.txt"]);
    std::fs::write(&path, "one\ntwo\nthree\n").unwrap();
    let (inventory, timing) = service
        .open_with_view(
            DocumentId("counts".into()),
            directory.path().to_owned(),
            Default::default(),
        )
        .await
        .unwrap();
    assert_eq!(timing.repository_scan.line_stats_detail.source_reads, 0);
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
        LineStats::Exact {
            added: 2,
            deleted: 1
        }
    );
    assert_eq!(
        page[1].stats,
        LineStats::Exact {
            added: 1,
            deleted: 0
        }
    );

    std::fs::write(&path, "replacement\n").unwrap();
    let stale = service
        .line_counts(&inventory.document, vec![unstaged])
        .await
        .unwrap();
    assert_eq!(stale[0].stats, LineStats::Unknown);
    service.refresh(&inventory.document).await.unwrap();
    let page = service
        .line_counts(&inventory.document, vec![staged, unstaged])
        .await
        .unwrap();
    assert_eq!(page.len(), 1);
    assert_eq!(page[0].target.id, staged.id);
}

async fn load_counts(
    service: &StatusService,
    document: &DocumentId,
    file: &StatusFile,
) -> LineStats {
    let target = forge_status::protocol::CountTarget {
        id: file.id,
        generation: file.generation,
    };
    service.line_counts(document, vec![target]).await.unwrap()[0].stats
}

#[tokio::test]
async fn collapsed_stage_move_keeps_requested_counts() {
    let exact = LineStats::Exact {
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
        assert_eq!(load_counts(&service, &id, unstaged).await, exact);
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
        let forge_status::StatusAction::Accepted(accepted, ticket) = service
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
            .map_or(LineStats::Unknown, |file| file.stats);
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
async fn worktree_preview_includes_pending_index_without_retaining_a_document() {
    use forge_git::{RepositoryPath, writer::GitWriteAction};
    let (directory, service, store, writer) = fixture().await;
    let root = directory.path();
    let id = DocumentId("live".into());
    let snapshot = service.open(id.clone(), root.to_owned()).await.unwrap();
    let repository = store.open(root.to_owned()).await.unwrap().unwrap();
    let blocker = writer
        .reserve(
            repository,
            GitWriteAction::Stage {
                path: vec![RepositoryPath::new(b"sample.txt".to_vec()).unwrap()],
            },
        )
        .unwrap();
    let StatusAction::Accepted(_, ticket) = service
        .act(input(&snapshot, "sample.txt", 1, "stage"), None)
        .await
        .unwrap()
    else {
        panic!("expected staging to be queued");
    };
    let preview_id = DocumentId("preview".into());
    let preview = service
        .worktree_preview(preview_id.clone(), root.to_owned())
        .await
        .unwrap();
    let live = service.snapshot(&id).await.unwrap();
    assert_eq!(preview.pending, live.pending);
    assert_eq!(preview.pending.len(), 1);
    file(&preview, "sample.txt", Some(StatusSection::Staged));
    assert!(service.snapshot(&preview_id).await.is_err());
    drop(blocker);
    ticket.finish().await.unwrap();
    let reopened = service.open(preview_id, root.to_owned()).await.unwrap();
    assert!(reopened.pending.is_empty());
}

#[tokio::test]
async fn collapsed_stage_move_expires_counts_when_git_stages_different_bytes() {
    use forge_git::{RepositoryPath, writer::GitWriteAction};
    let (directory, service, store, writer) = fixture().await;
    let root = directory.path();
    let id = DocumentId("changed-stage-counts".into());
    let snapshot = service.open(id.clone(), root.to_owned()).await.unwrap();
    let unstaged = file(&snapshot, "sample.txt", Some(StatusSection::Unstaged));
    let original = load_counts(&service, &id, unstaged).await;
    assert_eq!(
        original,
        LineStats::Exact {
            added: 1,
            deleted: 1
        }
    );
    let repository = store.open(root.to_owned()).await.unwrap().unwrap();
    let blocker = writer
        .reserve(
            repository,
            GitWriteAction::Stage {
                path: vec![RepositoryPath::new(b"sample.txt".to_vec()).unwrap()],
            },
        )
        .unwrap();
    let StatusAction::Accepted(_, ticket) = service
        .act(input(&snapshot, "sample.txt", 1, "stage"), None)
        .await
        .unwrap()
    else {
        panic!("expected staging to be queued");
    };
    let predicted = service.snapshot(&id).await.unwrap();
    assert_eq!(
        file(&predicted, "sample.txt", Some(StatusSection::Staged)).stats,
        original
    );
    std::fs::write(root.join("sample.txt"), "new\nsecond line\n").unwrap();
    drop(blocker);
    let outcome = ticket.finish().await.unwrap();
    assert!(outcome.settlement_diagnostic.is_none());

    let settled = service.snapshot(&id).await.unwrap();
    let staged = file(&settled, "sample.txt", Some(StatusSection::Staged));
    assert_eq!(staged.stats, LineStats::Unknown);
    assert_eq!(
        load_counts(&service, &id, staged).await,
        LineStats::Exact {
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

#[tokio::test]
async fn body_continuation_is_bounded_and_loaded_blocks_remain() {
    let (directory, service, _, _) = fixture().await;
    let content = "line\n".repeat(130);
    std::fs::write(directory.path().join("added.txt"), &content).unwrap();
    let snapshot = service
        .open(DocumentId("status".into()), directory.path().to_owned())
        .await
        .unwrap();
    let mut first = None;
    for sequence in 1..=2 {
        let update = service
            .demand(input(&snapshot, "added.txt", sequence, "demand"))
            .await
            .unwrap();
        if sequence == 1 {
            let snapshot = update.snapshot.unwrap();
            assert_eq!(rows(&snapshot).len(), 129);
            first = Some(snapshot.block[1].clone());
        } else {
            let patch = update.patch.unwrap();
            patch.validate().unwrap();
            assert!(
                patch
                    .text_edit
                    .iter()
                    .map(|edit| edit.text.row_count())
                    .sum::<usize>()
                    <= 3
            );
            assert!(update.snapshot.is_none());
        }
        assert_eq!(update.more, sequence == 1);
    }
    let loaded = body(&service, &snapshot, file(&snapshot, "added.txt", None)).await;
    assert_eq!(rows(&loaded).len(), 131);
    assert_eq!(
        loaded
            .block
            .iter()
            .filter(|block| block.id.0.contains(":source:"))
            .count(),
        130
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
    let location = body_location(
        file(&snapshot, "added.txt", None),
        &loaded,
        loaded
            .block
            .iter()
            .rev()
            .find(|block| block.id.0.contains(":source:"))
            .unwrap(),
        0,
    );
    let forge_status::StatusAction::Accepted(_, ticket) = service
        .act(captured(&snapshot, location, 9, "stage"), None)
        .await
        .unwrap()
    else {
        panic!("last page lost its display group")
    };
    ticket.finish().await.unwrap();
    assert_eq!(
        forge_git::test_support::git(directory.path(), &["show", ":added.txt"]),
        content.as_bytes()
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
    use forge_diff::DiffVisibility;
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
    #[derive(serde::Serialize)]
    struct StatusRecording {
        initial: forge_status::StatusSnapshot,
        child_initial: forge_status::StatusSnapshot,
        full: [forge_status::FileBodyUpdate; 2],
        semantic: Vec<forge_status::StatusUpdate>,
        expanded: forge_status::FileBodyUpdate,
        public: Vec<forge_status::StatusUpdate>,
        public_full: Vec<forge_status::StatusUpdate>,
        all_full: Vec<forge_status::StatusUpdate>,
    }
    let fixture = StatusRecording {
        initial,
        child_initial,
        full: [parent_full, child_full],
        semantic,
        expanded,
        public,
        public_full,
        all_full,
    };
    forge_test_support::protocol::assert_matches_recording("status-semantic.json", &fixture);
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn comparison_inherits_semantic_visibility_from_status() {
    use forge_diff::DiffVisibility;
    use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
    let (directory, service, _, _, _) = semantic_status_fixture(false).await;
    let options = DiffViewOptions {
        filters: None,
        compact_context: false,
        tree_sitter_diff: false,
        hide_rename_references: false,
        hide_delimiter_changes: false,
        disable_extractions: false,
        presentation: DiffPresentation::Semantic,
        visibility: DiffVisibility::Public,
    };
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
            options,
        )
        .await
        .unwrap();
    assert_eq!(inherited.diff_view, options);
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
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn missing_linked_document_cannot_partially_change_visibility() {
    let (_directory, service, initial, _, _) = semantic_status_fixture(false).await;
    let current = service.snapshot(&initial.document).await.unwrap();
    assert!(
        service
            .change_diff_views(
                input(&current, "sample.rs", 1, "toggle_visibility"),
                vec![DocumentId("missing-related".into())]
            )
            .await
            .is_err()
    );
    assert_eq!(
        service.snapshot(&initial.document).await.unwrap().diff_view,
        current.diff_view
    );
}
