use anyhow::Result;
use rusqlite::{Connection, params};

use super::graph::retained_history;
use crate::{
    provider::ProviderInput,
    storage::event_store::{
        notice::{self, NoticeKind, NoticeOwner, NoticeRowWrite, PlanNotice},
        pending_messages::{self, PendingMessage},
    },
};

#[test]
fn deleting_an_unrelated_session_keeps_the_live_task_baseline() -> Result<()> {
    use crate::{
        checkpoint::{CheckpointFile, CheckpointRecord},
        storage::SqliteStore,
    };

    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    session(&store.connection, "live-task", None)?;
    session(&store.connection, "unrelated", None)?;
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
    transaction.execute(
        "INSERT INTO plan (id, session_id, title, state, draft_revision)
         VALUES ('live-plan', 'live-task', 'Live plan', 5, 1)",
        [],
    )?;
    transaction.execute(
        "INSERT INTO plan_execution
             (id, plan_id, state, created_at_ms, baseline_checkpoint_id, record_json)
         VALUES ('live-execution', 'live-plan', 'active', 2, ?1, '{}')",
        [&baseline_id],
    )?;
    transaction.commit()?;
    assert!(store.load_checkpoint(&baseline_id)?.is_some());

    {
        let _owner = store.acquire_runtime_lock("unrelated")?;
        store.mark_event_session_deleted("unrelated", 3)?;
        store.sweep_event_session_deletions([("unrelated".into(), || Ok(()))])?;
    }
    let reopened = SqliteStore::open(root.path())?;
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
    let mut store = SqliteStore::open(root.path())?;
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
    let reopened = SqliteStore::open(root.path())?;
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
    let mut store = crate::storage::SqliteStore::open(root.path())?;
    session(&store.connection, "source", None)?;
    store.connection.execute(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, opening_stream_id, opening_text_end_byte)
         VALUES (1, 'source', 1, 0, 0, 'opening', 3)",
        [],
    )?;
    let transaction = store.connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
         VALUES (1, 1, 'mock', 4, 1, 2);
         INSERT INTO content_chunk VALUES ('opening', 0, 0, x'616263');",
    )?;
    session(&transaction, "child", Some(("source", Some(1))))?;
    session(&transaction, "grandchild", Some(("child", None)))?;
    for (id, recipient) in [("dead-message", "source"), ("live-message", "grandchild")] {
        let input = PendingMessage::prepare(
            id.into(),
            recipient.into(),
            &ProviderInput::from_user_text(id),
        )?;
        pending_messages::enqueue(&transaction, &input)?;
    }
    transaction.commit()?;
    store.mark_event_session_deleted("source", 4)?;
    store.mark_event_session_deleted("child", 5)?;
    store.sweep_event_session_deletions([("source".into(), || {
        anyhow::bail!("reachable source must keep its files")
    })])?;
    let transaction = store.connection.transaction()?;
    let retained = retained_history(&transaction, &["source".into()].into())?;
    assert!(retained.exchanges.contains(&1));
    assert!(retained.streams.contains("opening"));
    let pending: String =
        transaction.query_row("SELECT id FROM pending_messages", [], |row| row.get(0))?;
    assert_eq!(pending, "live-message");
    transaction.commit()?;

    store.mark_event_session_deleted("grandchild", 6)?;
    assert!(
        store
            .sweep_event_session_deletions([("grandchild".into(), || {
                anyhow::bail!("interrupted file cleanup")
            })])
            .is_err()
    );
    drop(store);

    let mut reopened = crate::storage::SqliteStore::open(root.path())?;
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
        "SELECT EXISTS(SELECT 1 FROM content_chunk WHERE stream_id = 'opening')",
        [],
        |row| row.get(0),
    )?;
    assert!(!exists);
    Ok(())
}

#[test]
fn deletion_reclaims_only_unreachable_submitted_revision_files_after_retry() -> Result<()> {
    use std::fs;

    let root = tempfile::tempdir()?;
    let mut store = crate::storage::SqliteStore::open(root.path())?;
    let files = store.event_plan_files()?;
    session(&store.connection, "source", None)?;
    session(&store.connection, "sibling", None)?;
    let transaction = store.connection.transaction()?;
    for (owner, plan, revision, overview) in [
        ("source", "plan", 1, "Referenced revision"),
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
    }
    transaction.execute_batch(
        r#"INSERT INTO plan (id, session_id, title, state, draft_revision, submitted_revision,
                          accepted_revision, frozen_revisions_json)
         VALUES ('plan', 'source', 'Plan', 5, 3, 3, 3, '{"1":1,"2":2,"3":3}'),
                ('sibling-plan', 'sibling', 'Sibling', 5, 1, 1, 1, '{"1":1}');"#,
    )?;
    session(&transaction, "child", Some(("source", None)))?;
    notice::insert_row(
        &transaction,
        NoticeRowWrite {
            owner: NoticeOwner::Session("sibling"),
            item_id: None,
            detail_json: None,
            display_at_ms: 1,
            heading: "Submitted the first revision",
            body: None,
            kind: NoticeKind::Plan {
                activity: PlanNotice::Submitted,
                plan_id: "plan".into(),
                revision: 1,
                review: None,
            },
        },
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
    let mut reopened = crate::storage::SqliteStore::open(root.path())?;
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
        "Referenced revision"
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
    let revisions: String = reopened.connection.query_row(
        "SELECT frozen_revisions_json FROM plan WHERE id = 'plan'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&revisions)?,
        serde_json::json!({"1": 1, "3": 3})
    );
    Ok(())
}

fn session(connection: &Connection, id: &str, fork: Option<(&str, Option<i64>)>) -> Result<()> {
    connection.execute(
        "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider, settings,
                              deleted, created_at_ms, updated_at_ms)
         VALUES (?1, '.', ?1, ?2, ?3, 'mock', '{}', 0, 1, 1)",
        params![id, if fork.is_some() { 5 } else { 0 }, fork.map(|(parent, _)| parent)],
    )?;
    if let Some((_, turn_id)) = fork {
        connection.execute(
            "INSERT INTO fork (session_id, state, source_turn_id) VALUES (?1, ?2, ?3)",
            params![id, if turn_id.is_some() { 1 } else { 5 }, turn_id],
        )?;
    }
    Ok(())
}
