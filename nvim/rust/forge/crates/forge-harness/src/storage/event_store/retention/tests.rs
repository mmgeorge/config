use anyhow::Result;
use forge_provider_api::turn::TurnOutcome;
use rusqlite::{Connection, params};

use super::{FrozenPlan, prune_deleted_history, reachable};
use crate::storage::event_store::{
    schema,
    session::ForkState,
    turn::{TurnFinish, TurnOwner},
};

#[test]
fn deleting_an_unrelated_session_keeps_the_live_task_baseline() -> Result<()> {
    use crate::{
        checkpoint::{CheckpointFile, CheckpointRecord},
        storage::SqliteStore,
    };

    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open_event_history(root.path())?;
    session(&store.connection, "live-task", None, None, None)?;
    session(&store.connection, "unrelated", None, None, None)?;
    let bytes = b"files as accepted by the task";
    let baseline = CheckpointRecord {
        id: "task-baseline".into(),
        session_id: "live-task".into(),
        workspace: "/workspace/live".into(),
        head: "UNBORN".into(),
        tree: None,
        retained: None,
        file: vec![CheckpointFile {
            path: "source.rs".into(),
            object_id: store.objects.put(bytes)?,
            mode: 0o100644,
        }],
        deleted: Vec::new(),
        checkout: Default::default(),
        excluded: Default::default(),
        created_at_ms: 2,
    };
    let unrelated = CheckpointRecord {
        session_id: "unrelated".into(),
        workspace: "/workspace/unrelated".into(),
        ..baseline.clone()
    };
    let baseline_id = store.checkpoint_identity(&baseline)?;
    let unrelated_id = store.checkpoint_identity(&unrelated)?;
    let transaction = store.connection.transaction()?;
    SqliteStore::event_task_checkpoint(&transaction, &store.objects, &baseline, 2)?;
    SqliteStore::event_task_checkpoint(&transaction, &store.objects, &unrelated, 2)?;
    transaction.commit()?;
    assert!(store.load_checkpoint(&baseline_id)?.is_some());

    {
        let _owner = store.acquire_runtime_lock("unrelated")?;
        store.mark_event_session_deleted("unrelated", 3)?;
        store.sweep_event_session_deletions([("unrelated".into(), || Ok(()))])?;
    }
    let reopened = SqliteStore::open_event_history(root.path())?;
    let retained = reopened
        .load_checkpoint(&baseline_id)?
        .expect("live task keeps its baseline checkpoint");
    assert_eq!(retained.session_id, "live-task");
    assert_eq!(reopened.objects.get(&retained.file[0].object_id)?, bytes);
    assert!(reopened.load_checkpoint(&unrelated_id)?.is_none());
    Ok(())
}

#[test]
fn deleting_an_unrelated_session_keeps_the_current_goal_workspace_checkpoint() -> Result<()> {
    use crate::{
        checkpoint::CheckpointRecord,
        session::SessionStore,
        storage::{SqliteStore, test},
        task::{SessionTaskController, Task, TaskChange, TaskEvent, WorkflowSnapshot},
    };

    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open_event_history(root.path())?;
    for id in ["goal", "unrelated"] {
        store.save_session(&test::session(id, "/workspace"))?;
    }
    let controller = SessionTaskController::new(store.session_admission("goal")?)?;
    controller.change(
        &mut store,
        None,
        TaskChange::Install(Box::new(Task::goal("Finish".into(), Default::default(), 1))),
        1,
    )?;
    let current = controller.current()?.expect("live goal");
    let checkpoint = CheckpointRecord {
        id: "goal-workspace".into(),
        session_id: "goal".into(),
        workspace: "/workspace".into(),
        head: "UNBORN".into(),
        tree: None,
        retained: None,
        file: Vec::new(),
        deleted: Vec::new(),
        checkout: Default::default(),
        excluded: Default::default(),
        created_at_ms: 2,
    };
    let checkpoint_id = store.save_checkpoint(&checkpoint)?;
    controller.apply(
        &mut store,
        &current.permit(),
        TaskEvent::GoalWorkspaceObserved(checkpoint_id.clone()),
        2,
    )?;
    assert!(store.load_checkpoint(&checkpoint_id)?.is_some());

    {
        let _owner = store.acquire_runtime_lock("unrelated")?;
        store.mark_event_session_deleted("unrelated", 3)?;
        store.sweep_event_session_deletions([("unrelated".into(), || Ok(()))])?;
    }
    let reopened = SqliteStore::open_event_history(root.path())?;
    let retained = reopened
        .load_session("goal")?
        .and_then(|session| session.active_task)
        .expect("retained goal after unrelated deletion");
    assert!(matches!(&retained.workflow, WorkflowSnapshot::Goal { goal }
        if goal.observed_checkpoint.as_ref() == Some(&checkpoint_id)));
    assert!(
        reopened.load_checkpoint(&checkpoint_id)?.is_some(),
        "current goal keeps its workspace checkpoint"
    );
    Ok(())
}

#[test]
fn deletion_sweep_resumes_failed_cleanup_and_preserves_other_tombstones() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = crate::storage::SqliteStore::open_event_history(root.path())?;
    session(&store.connection, "source", None, None, None)?;
    store.connection.execute(
        "INSERT INTO exchange (id, session_id, state) VALUES ('work', 'source', 'running')",
        [],
    )?;
    let turn = TurnOwner {
        session_id: "source",
        exchange_id: "work",
        turn_id: "turn",
    };
    let transaction = store.connection.transaction()?;
    turn.request(&transaction, 1)?;
    let tool = event(&transaction, "tool_opened", Some("shared"), None)?;
    let finish = turn.finish(&transaction, 2, &interrupted())?;
    session(&transaction, "child", Some("source"), Some(finish), None)?;
    session(&transaction, "grandchild", Some("child"), Some(tool), None)?;
    let output = event(&transaction, "tool_output", Some("shared"), Some("late"))?;
    transaction.commit()?;
    store.mark_event_session_deleted("source", 4)?;
    store.mark_event_session_deleted("child", 5)?;
    store.sweep_event_session_deletions([("source".into(), || {
        anyhow::bail!("reachable source must keep its files")
    })])?;
    store.read_snapshot(|| {
        let retained = reachable(&store.connection)?;
        assert!(retained.events.contains(&output));
        assert!(retained.streams.contains("late"));
        Ok(())
    })?;

    store.mark_event_session_deleted("grandchild", 6)?;
    assert!(
        store
            .sweep_event_session_deletions([("grandchild".into(), || {
                anyhow::bail!("interrupted file cleanup")
            })])
            .is_err()
    );
    drop(store);

    let mut reopened = crate::storage::SqliteStore::open_event_history(root.path())?;
    assert_eq!(
        reopened.event_session_tombstones()?,
        ["child", "grandchild", "source"]
    );
    reopened.sweep_event_session_deletions([("grandchild".into(), || Ok(()))])?;
    assert_eq!(reopened.event_session_tombstones()?, ["child", "source"]);
    reopened.sweep_event_session_deletions(
        ["child", "source"]
            .into_iter()
            .map(|id| (id.to_owned(), || Ok(()))),
    )?;
    assert!(reopened.event_session_tombstones()?.is_empty());
    let exists: bool = reopened.connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM session_event WHERE event_id = ?1)",
        [output],
        |row| row.get(0),
    )?;
    assert!(!exists);
    Ok(())
}

#[test]
fn deletion_reclaims_only_unreachable_submitted_revision_files_after_retry() -> Result<()> {
    use std::fs;

    let root = tempfile::tempdir()?;
    let mut store = crate::storage::SqliteStore::open_event_history(root.path())?;
    let files = store.event_plan_files()?;
    session(&store.connection, "source", None, None, None)?;
    session(&store.connection, "sibling", None, None, None)?;
    store.connection.execute(
        "INSERT INTO exchange (id, session_id, state) VALUES ('work', 'source', 'running')",
        [],
    )?;
    let transaction = store.connection.transaction()?;
    let mut unreachable_event = None;
    for (owner, plan, revision, overview) in [
        ("source", "plan", 1, "Inherited revision"),
        ("source", "plan", 2, "Clipped revision"),
        ("source", "plan", 3, "Current submitted revision"),
        ("sibling", "sibling-plan", 1, "Independent revision"),
    ] {
        let mut document = crate::plan::test_fixture(plan, overview);
        document.version = revision.into();
        if revision == 1 {
            files.create_working_document(owner, plan, &document)?;
        } else {
            files.write_working_document(owner, plan, &document)?;
        }
        files.submit_document_revision(owner, plan, revision, document.version)?;
        let event: i64 = transaction.query_row(
            "INSERT INTO session_event (session_id, kind, item_id, details, occurred_at_ms)
             VALUES (?1, 'plan_revision_frozen', ?2, json_object('revision', ?3, 'document_version', ?3), 1)
             RETURNING event_id",
            params![owner, plan, revision],
            |row| row.get(0),
        )?;
        if owner == "source" && revision == 1 {
            let turn = TurnOwner {
                session_id: "source",
                exchange_id: "work",
                turn_id: "turn",
            };
            turn.request(&transaction, 1)?;
            let cutoff = turn.finish(&transaction, 2, &interrupted())?;
            session(&transaction, "child", Some("source"), Some(cutoff), None)?;
            session(
                &transaction,
                "grandchild",
                Some("child"),
                Some(cutoff),
                None,
            )?;
        }
        if owner == "source" && revision == 2 {
            unreachable_event = Some(event);
        }
    }
    transaction.execute_batch(
        "INSERT INTO plan VALUES ('plan', 'source', 'Plan', 'accepted', 3, 3, 1);
         INSERT INTO plan VALUES ('sibling-plan', 'sibling', 'Sibling', 'accepted', 1, 1, 1);",
    )?;
    transaction.commit()?;

    let working = files.working_path("source", "plan");
    let directory = working.parent().unwrap().join("revisions");
    let clipped_json = directory.join("submitted-0002.json");
    let clipped_rendered = directory.join("submitted-0002.md");
    let clipped_navigation = directory.join("submitted-0002.index.json");
    let unknown = directory.join("unrecognized");
    fs::write(&unknown, "untracked")?;
    let rendered = fs::read(&clipped_rendered)?;
    fs::remove_file(&clipped_rendered)?;
    fs::create_dir(&clipped_rendered)?;

    {
        let _owner = store.acquire_runtime_lock("source")?;
        store.mark_event_session_deleted("source", 4)?;
        let error = store
            .sweep_event_session_deletions([("source".into(), || Ok(()))])
            .unwrap_err();
        assert!(format!("{error:#}").contains("submitted revision artifact is not a regular file"));
    }
    assert!(!clipped_json.exists());
    assert!(clipped_navigation.is_file());
    assert_eq!(store.event_session_tombstones()?, ["source"]);
    drop(store);

    fs::remove_dir(&clipped_rendered)?;
    fs::write(&clipped_rendered, rendered)?;
    let mut reopened = crate::storage::SqliteStore::open_event_history(root.path())?;
    let _owner = reopened.acquire_runtime_lock("source")?;
    reopened.sweep_event_session_deletions([("source".into(), || {
        anyhow::bail!("a surviving fork still holds the source's files")
    })])?;
    for path in [clipped_json, clipped_rendered, clipped_navigation] {
        assert!(!path.exists(), "{} was not reclaimed", path.display());
    }
    assert!(unknown.is_file());
    assert_eq!(
        files.read_submitted_document("source", "plan", 1)?.overview,
        "Inherited revision"
    );
    assert_eq!(
        files.read_submitted_document("source", "plan", 3)?.overview,
        "Current submitted revision"
    );
    assert_eq!(
        files
            .read_submitted_document("sibling", "sibling-plan", 1)?
            .overview,
        "Independent revision"
    );
    let exists: bool = reopened.connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM session_event WHERE event_id = ?1)",
        [unreachable_event.unwrap()],
        |row| row.get(0),
    )?;
    assert!(!exists);
    Ok(())
}

#[test]
fn nested_fork_keeps_late_shared_tool_streams_and_referenced_history_after_deletion() -> Result<()>
{
    let mut connection = Connection::open_in_memory()?;
    schema::initialize(&mut connection, 107)?;
    connection.pragma_update(None, "foreign_keys", "ON")?;
    let transaction = connection.transaction()?;
    session(&transaction, "source", None, None, None)?;
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state) VALUES ('work', 'source', 'running');
         INSERT INTO artifact VALUES ('capture', 'object', 'manifest', 3),
           ('log', 'object', 'check-log', 4), ('unreachable', 'object', 'unused', 5);
         INSERT INTO checkpoint VALUES ('baseline', 'capture');
         INSERT INTO plan VALUES ('plan', 'source', 'Plan', 'accepted', 2, 1, 1);
         INSERT INTO \"check\" VALUES ('check', 'work', 'Unit tests', 'passed');
         INSERT INTO artifact_reference VALUES
           ('check', 'check', 'log', 0, 'log', NULL),
           ('check', 'later-check', 'log', 0, 'unreachable', NULL);
         INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms)
           VALUES ('source', 'work', 'exchange_opened', 1);
         INSERT INTO session_event (session_id, exchange_id, kind, details, occurred_at_ms)
           VALUES ('source', 'work', 'checkpoint_captured', '{\"checkpoint_id\":\"baseline\",\"role\":\"initial\"}', 1);
         INSERT INTO session_event (session_id, kind, item_id, details, occurred_at_ms)
           VALUES ('source', 'plan_revision_frozen', 'plan', '{\"revision\":1,\"document_version\":2}', 1);
         INSERT INTO session_event (session_id, exchange_id, kind, item_id, occurred_at_ms)
           VALUES ('source', 'work', 'check_admitted', 'check', 1);",
    )?;
    let turn = TurnOwner {
        session_id: "source",
        exchange_id: "work",
        turn_id: "turn",
    };
    turn.request(&transaction, 1)?;
    let shared_tool = event(&transaction, "tool_opened", Some("shared"), None)?;
    let clipped_event = event(
        &transaction,
        "message_updated",
        Some("unshared"),
        Some("clipped"),
    )?;
    let structural_cutoff = turn.finish(&transaction, 2, &interrupted())?;
    session(
        &transaction,
        "child",
        Some("source"),
        Some(structural_cutoff),
        None,
    )?;
    session(
        &transaction,
        "grandchild",
        Some("child"),
        Some(shared_tool),
        None,
    )?;
    let late_tool_output = event(&transaction, "tool_output", Some("shared"), Some("late"))?;
    let late_tool_finish = event(&transaction, "tool_finished", Some("shared"), None)?;
    let new_tool = event(&transaction, "tool_opened", Some("new"), Some("new-stream"))?;
    let rollback = event(&transaction, "exchange_rolled_back", None, None)?;
    transaction.execute(
        "UPDATE session SET deleted = 1 WHERE id IN ('source', 'child')",
        [],
    )?;

    let retained = reachable(&transaction)?;
    assert_eq!(retained, reachable(&transaction)?);
    assert_eq!(retained.sessions.len(), 3);
    assert!(retained.events.contains(&structural_cutoff));
    assert!(retained.events.contains(&late_tool_output));
    assert!(retained.events.contains(&late_tool_finish));
    for event in [clipped_event, new_tool, rollback] {
        assert!(!retained.events.contains(&event));
    }
    assert_eq!(retained.streams.into_iter().collect::<Vec<_>>(), ["late"]);
    assert_eq!(
        retained.artifacts.into_iter().collect::<Vec<_>>(),
        ["capture", "log"]
    );
    assert!(retained.checkpoints.contains("baseline"));
    assert!(retained.frozen_plans.contains(&FrozenPlan {
        session_id: "source".into(),
        plan_id: "plan".into(),
        revision: 1,
        document_version: 2,
    }));
    for stream in ["late", "clipped", "new-stream"] {
        transaction.execute(
            "INSERT INTO content_chunk (stream_id, byte_offset, character_offset, bytes) VALUES (?1, 0, 0, ?2)",
            params![stream, b"retained".as_slice()],
        )?;
    }
    prune_deleted_history(&transaction)?;
    let events = reachable(&transaction)?.events;
    assert!(events.contains(&late_tool_output));
    let kept = transaction.query_row(
        "SELECT (SELECT count(*) FROM checkpoint), (SELECT count(*) FROM artifact),
                (SELECT count(*) FROM artifact_reference)",
        [],
        |row| {
            Ok((
                row.get::<_, i64>(0)?,
                row.get::<_, i64>(1)?,
                row.get::<_, i64>(2)?,
            ))
        },
    )?;
    assert_eq!(kept, (1, 2, 1));
    let lost: String =
        transaction.query_row("SELECT stream_id FROM content_chunk", [], |row| row.get(0))?;
    assert_eq!(lost, "late");
    let removed: bool = transaction.query_row(
        "SELECT NOT EXISTS(SELECT 1 FROM session_event WHERE event_id IN (?1, ?2, ?3))",
        params![clipped_event, new_tool, rollback],
        |row| row.get(0),
    )?;
    assert!(removed);
    transaction.commit()?;
    let transaction = connection.transaction()?;
    assert!(reachable(&transaction)?.events.contains(&late_tool_output));
    transaction.execute("UPDATE session SET deleted = 1 WHERE id = 'grandchild'", [])?;
    assert_eq!(reachable(&transaction)?, Default::default());
    prune_deleted_history(&transaction)?;
    prune_deleted_history(&transaction)?;
    let count: i64 = transaction.query_row("SELECT count(*) FROM session", [], |row| row.get(0))?;
    assert_eq!(count, 0);
    let count: i64 = transaction.query_row(
        "SELECT (SELECT count(*) FROM artifact) + (SELECT count(*) FROM artifact_reference)
                + (SELECT count(*) FROM checkpoint)",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(count, 0);
    Ok(())
}

#[test]
fn waiting_fork_holds_its_source_until_the_exact_finish_can_bound_cleanup() -> Result<()> {
    let mut connection = Connection::open_in_memory()?;
    schema::initialize(&mut connection, 107)?;
    let transaction = connection.transaction()?;
    session(&transaction, "source", None, None, None)?;
    transaction.execute(
        "INSERT INTO exchange (id, session_id, state) VALUES ('work', 'source', 'running')",
        [],
    )?;
    let turn = TurnOwner {
        session_id: "source",
        exchange_id: "work",
        turn_id: "selected",
    };
    let request = turn.request(&transaction, 1)?;
    let pending = ForkState::WaitingForTurn {
        turn_id: "selected".into(),
    };
    session(
        &transaction,
        "child",
        Some("source"),
        None,
        Some(&serde_json::to_string(&pending)?),
    )?;
    transaction.execute("UPDATE session SET deleted = 1 WHERE id = 'source'", [])?;
    assert!(reachable(&transaction)?.events.contains(&request));

    let finished = turn.finish(&transaction, 2, &interrupted())?;
    let later = event(
        &transaction,
        "message_updated",
        Some("unrelated"),
        Some("later"),
    )?;
    let retained = reachable(&transaction)?;
    assert!(retained.events.contains(&request));
    assert!(retained.events.contains(&finished));
    assert!(!retained.events.contains(&later));
    Ok(())
}

fn session(
    connection: &Connection,
    id: &str,
    parent: Option<&str>,
    cutoff: Option<i64>,
    fork_state: Option<&str>,
) -> Result<()> {
    connection.execute(
        "INSERT INTO session (id, workspace_path, name, purpose, parent_id, fork_event_id,
                              fork_state, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES (?1, '/workspace', ?1, '{}', ?2, ?3, ?4, 'codex', '{}', 0, 1, 1)",
        params![id, parent, cutoff, fork_state],
    )?;
    Ok(())
}

fn event(
    connection: &Connection,
    kind: &str,
    item: Option<&str>,
    stream: Option<&str>,
) -> Result<i64> {
    Ok(connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, stream_id)
         VALUES ('source', 'work', 'turn', ?1, ?2, 2, ?3) RETURNING event_id",
        params![item, kind, stream],
        |row| row.get(0),
    )?)
}

fn interrupted() -> TurnFinish {
    TurnFinish {
        outcome: TurnOutcome::Interrupted,
        checkpoint_id: None,
        observed_duration_ms: None,
        reported_duration_ms: None,
        cause: None,
    }
}
