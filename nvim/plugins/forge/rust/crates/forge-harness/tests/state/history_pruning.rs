//! Check that reclamation never discards live history, check evidence or recoverable drafts.
#![allow(
    clippy::disallowed_methods,
    reason = "the fixture owns each history writer and checks recovery through a new connection"
)]

use super::fixtures::{draft, implementation, session};
use forge_harness::error::Result;
use forge_harness::history::{HistoryStore, prune_history, state};
use forge_harness::session::checkpoints::{CheckpointFile, CheckpointRecord};
use forge_harness::session::checks::{CheckRun, CheckState};
use forge_harness::session::timeline::TimelinePlacement;
use forge_history::artifact::record::{artifact_get, artifact_put, checkpoint_manifest};
use forge_history::objects;
use serde::Serialize;
use std::{
    fs,
    path::{Path, PathBuf},
};

#[test]
fn deletion_preserves_live_goal_and_plan_checkpoints() -> Result<()> {
    use forge_harness::session::tasks::Task;

    let root = tempfile::tempdir()?;
    let mut store = HistoryStore::open(root.path())?;
    for id in ["live-task", "goal", "unrelated"] {
        store.save_session(&session(id, "/workspace")?)?;
    }
    let objects = objects::open(root.path())?;
    let bytes = b"files as accepted by the task";
    let baseline = CheckpointRecord {
        id: "task-baseline".into(),
        session_id: "live-task".into(),
        workspace: "/workspace/live".into(),
        head: "UNBORN".into(),
        tree: None,
        retained: None,
        file: vec![CheckpointFile {
            directory_link: false,
            path: "source.rs".into(),
            object_id: objects.put(bytes)?,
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
    let baseline_id = store.save_checkpoint(&baseline)?;
    let unrelated_id = store.save_checkpoint(&unrelated)?;
    let goal_id = store.save_checkpoint(&CheckpointRecord {
        session_id: "goal".into(),
        ..baseline
    })?;
    let mut snapshot = (*Task::goal("Finish".into(), Default::default(), 1)).clone();
    let forge_harness::session::tasks::WorkflowSnapshot::Goal { goal } = &mut snapshot.workflow
    else {
        unreachable!()
    };
    goal.workspace_checkpoint = Some(goal_id.clone());
    let task = Task::try_from(snapshot)?;
    let mut connection = rusqlite::Connection::open(state::database(root.path()))?;
    let transaction = connection.transaction()?;
    forge_history::session::row::set_task(&transaction, "goal", Some(&task), 2)?;
    transaction.commit()?;
    drop(connection);
    store.save_plan(&draft("live-plan", "live-task")?)?;
    let mut execution = implementation("live-task", "live-plan")?;
    execution.baseline_checkpoint = Some(baseline_id.clone());
    store.save_plan_execution(&execution)?;
    store.delete_session("unrelated")?;
    drop(store);
    drop(objects);
    prune_history(root.path())?.expect("unowned fixture");
    let reopened = HistoryStore::open(root.path())?;
    let objects = objects::open(root.path())?;
    let retained = reopened
        .load_checkpoint(&baseline_id)?
        .expect("live task keeps its baseline checkpoint");
    assert_eq!(retained.session_id, "live-task");
    assert_eq!(objects.get(&retained.file[0].object_id)?, bytes);
    assert!(reopened.load_checkpoint(&unrelated_id)?.is_none());
    assert!(reopened.load_checkpoint(&goal_id)?.is_some());
    Ok(())
}

#[test]
fn resumes_after_interruption_between_unlinks() -> Result<()> {
    let root = tempfile::tempdir()?;
    use forge_history::retention::objects::{WorkflowObjects, reclaim_idle_objects};
    use forge_history::{Result, ensure};
    struct NoWorkflows;
    impl WorkflowObjects for NoWorkflows {
        fn task_report(_: &str) -> Result<Option<String>> {
            unreachable!()
        }
        fn visit_captures(
            _: &Path,
            _: &mut dyn FnMut() -> Result<()>,
            _: impl FnMut(&str) -> Result<()>,
        ) -> Result<()> {
            Ok(())
        }
    }
    let prune_objects = |root: &Path, check: &mut dyn FnMut() -> Result<()>| {
        reclaim_idle_objects::<NoWorkflows>(root, check, || Ok(()))
    };
    drop(HistoryStore::open(root.path())?);
    let mut database = rusqlite::Connection::open(state::database(root.path()))?;
    let objects = objects::open(root.path())?;
    let first = path(root.path(), &objects.put(b"first unreachable blob")?)?;
    let second = path(root.path(), &objects.put(b"second unreachable blob")?)?;
    let transaction = database.transaction()?;
    let retained = artifact_put(&transaction, &objects, b"registered artifact")?;
    transaction.commit()?;
    let retained_path = path(root.path(), &retained.content.object_key)?;
    drop(database);
    drop(objects);

    let error = prune_objects(root.path(), &mut || {
        ensure!(
            first.try_exists()? && second.try_exists()?,
            "maintenance lost its time budget"
        );
        Ok(())
    })
    .unwrap_err();
    assert!(
        error
            .chain_display()
            .contains("maintenance lost its time budget")
    );
    assert_ne!(first.try_exists()?, second.try_exists()?);
    assert!(retained_path.is_file());

    assert_eq!(prune_objects(root.path(), &mut || Ok(()))?, Some(1));
    assert_eq!(prune_objects(root.path(), &mut || Ok(()))?, Some(0));
    assert!(retained_path.is_file());
    assert!(!first.try_exists()? && !second.try_exists()?);
    Ok(())
}

fn path(root: &Path, id: &str) -> Result<PathBuf> {
    forge_checkpoint::object_path(&state::directory(root).join("objects/sha256"), id)
        .map_err(Into::into)
}

#[test]
fn capture_objects_survive_draft_and_amendment_recovery_until_session_deletion() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = HistoryStore::open(root.path())?;
    store.save_session(&session("session", "/workspace")?)?;
    drop(store);
    let objects = objects::open(root.path())?;
    let plans = state::directory(root.path()).join("plans/session");
    let draft = plans.join("draft/captures/src");
    let amendment = plans.join("amendments/2/draft");
    fs::create_dir_all(&draft)?;
    fs::create_dir_all(&amendment)?;
    let mut ids = Vec::new();
    #[derive(Serialize)]
    struct SavedCapture {
        path: String,
        source_digest: String,
        declaration_object_id: String,
    }
    let mut record = |name: &str| -> Result<SavedCapture> {
        let id = objects.put(name.as_bytes())?;
        ids.push(id.clone());
        Ok(SavedCapture {
            path: name.into(),
            source_digest: id.clone(),
            declaration_object_id: id,
        })
    };
    fs::write(
        draft.join("file.rs.json"),
        serde_json::to_vec(&record("src/file.rs")?)?,
    )?;
    fs::write(
        amendment.join("capture-recovery.json"),
        serde_json::to_vec(&record("extra.rs")?)?,
    )?;
    let undo = std::collections::BTreeMap::from([("old.rs", record("old.rs")?)]);
    fs::write(
        plans.join("draft/refresh-recovery.json"),
        serde_json::to_vec(&undo)?,
    )?;
    drop(objects);
    assert_eq!(prune_history(root.path())?, Some(0));
    let objects = objects::open(root.path())?;
    for id in ids {
        objects.get(&id)?;
    }
    drop(objects);
    let mut store = HistoryStore::open(root.path())?;
    store.delete_session("session")?;
    drop(store);
    assert!(plans.is_dir());
    assert_eq!(prune_history(root.path())?, Some(3));
    assert!(!plans.try_exists()?);
    Ok(())
}

#[test]
fn keeps_manifest_dependencies_and_leaves_selected_source_files_in_place() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = HistoryStore::open(root.path())?;
    let objects = objects::open(root.path())?;
    let connection = rusqlite::Connection::open(state::database(root.path()))?;
    let source = root.path().join("attachment.txt");
    fs::write(&source, b"file selected but not submitted")?;
    let file = objects.put(b"indirect checkpoint file")?;
    let checkpoint = store.save_checkpoint(&manifest(&file))?;
    let manifest_id = checkpoint_manifest(&connection, &checkpoint)?.unwrap();
    let orphan = path(root.path(), &objects.put(b"unreferenced content")?)?;
    let legacy = objects::open_version(root.path(), 106)?;
    let older_bytes = legacy.put(b"unrelated older version")?;
    let extra = orphan.parent().unwrap().join("unmanaged-file.txt");
    fs::write(&extra, b"outside the SHA object layout")?;
    let retained = artifact_get(&connection, manifest_id)?.unwrap();
    let manifest_path = path(root.path(), &retained.content.object_key)?;
    let original = fs::read(&manifest_path)?;
    fs::write(&manifest_path, b"corrupt manifest")?;
    drop(connection);
    drop(store);
    drop(objects);
    let error = prune_history(root.path()).unwrap_err();
    assert!(
        format!("{error:#}").contains("object digest mismatch")
    );
    assert!(orphan.is_file());
    fs::write(&manifest_path, original)?;

    assert_eq!(prune_history(root.path())?, Some(1));

    let objects = objects::open(root.path())?;
    assert_eq!(objects.get(&file)?, b"indirect checkpoint file");

    assert!(retained.read(&objects, None).is_ok());
    assert_eq!(fs::read(&source)?, b"file selected but not submitted");
    assert_eq!(legacy.get(&older_bytes)?, b"unrelated older version");
    assert!(extra.is_file());
    assert!(!orphan.try_exists()?);
    Ok(())
}

#[test]
fn pruning_keeps_shared_bytes_until_the_last_artifact_reference_is_removed() -> Result<()> {
    use forge_history::notice::{self, NoticeKind, NoticeLocation, NoticeRowWrite};

    let root = tempfile::tempdir()?;
    let bytes = b"body retained by two sessions";
    let mut store = HistoryStore::open(root.path())?;
    let objects = objects::open(root.path())?;
    let mut database = rusqlite::Connection::open(state::database(root.path()))?;
    let transaction = database.transaction()?;
    for (session, event_id) in [("first", 1), ("second", 2)] {
        transaction.execute(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                 deleted, created_at_ms, updated_at_ms)
             VALUES (?1, '.', ?1, 0, 'mock', '{}', 0, 1, 1)",
            [session],
        )?;
        let artifact = artifact_put(&transaction, &objects, bytes)?;
        notice::insert_row(
            &transaction,
            NoticeRowWrite {
                location: NoticeLocation::Session(session),
                item_id: None,
                detail_json: None,
                display_at_ms: event_id,
                heading: "Host file changes",
                body: None,
                kind: NoticeKind::HostFileChange(artifact.id),
            },
        )?;
    }
    transaction.commit()?;
    let path = path(
        root.path(),
        &forge_harness::session::planning::digest(bytes),
    )?;
    drop(database);
    store.delete_session("first")?;
    drop(store);
    drop(objects);
    assert_eq!(prune_history(root.path())?, Some(0));
    assert_eq!(fs::read(&path)?, bytes);

    let mut store = HistoryStore::open(root.path())?;
    store.delete_session("second")?;
    drop(store);
    assert_eq!(prune_history(root.path())?, Some(1));
    assert!(!path.try_exists()?);
    Ok(())
}

#[test]
fn keeps_check_baseline_and_session_check_artifacts_without_indexed_checkpoint_rows() -> Result<()>
{
    let root = tempfile::tempdir()?;
    let mut store = HistoryStore::open(root.path())?;
    let workspace = root.path().join("worktree");
    let objects = objects::open(root.path())?;
    let session = session("session", workspace.to_str().unwrap())?;
    store.save_session(&session)?;
    let check_root = state::directory(root.path()).join("session/checks");
    let baseline = objects.put(b"check applicability capture")?;
    let capture = objects.put(b"session check input snapshot")?;
    let orphan = path(root.path(), &objects.put(b"unreferenced content")?)?;
    fs::create_dir_all(&check_root)?;
    fs::write(check_root.join("change-baseline.json"), {
        #[derive(Serialize)]
        struct CheckBaseline {
            owner: &'static str,
            checkpoint: CheckpointRecord,
        }
        serde_json::to_vec(&CheckBaseline {
            owner: "check-owner",
            checkpoint: manifest(&baseline),
        })?
    })?;

    let mut run = check_run("session-run", TimelinePlacement::session(&session.id), &capture);
    run.commands.push(command(&capture));
    let run_directory = check_root.join(&run.id);
    fs::create_dir_all(&run_directory)?;
    fs::write(run_directory.join("record.json"), {
        #[derive(Serialize)]
        struct SavedRun {
            version: u32,
            run: CheckRun,
        }
        serde_json::to_vec(&SavedRun {
            version: state::VERSION,
            run,
        })?
    })?;
    drop(store);
    drop(objects);

    assert_eq!(prune_history(root.path())?, Some(1));

    let objects = objects::open(root.path())?;
    assert_eq!(objects.get(&baseline)?, b"check applicability capture");
    assert_eq!(objects.get(&capture)?, b"session check input snapshot");
    assert!(!orphan.try_exists()?);
    Ok(())
}

#[test]
fn pruning_preserves_check_inputs_and_setup_checkpoints() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = HistoryStore::open(root.path())?;
    store.save_session(&session("session", "workspace")?)?;
    let objects = objects::open(root.path())?;
    let mut connection = rusqlite::Connection::open(state::database(root.path()))?;
    connection.execute_batch(
        "SAVEPOINT fixture_exchange;
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
             VALUES (1, 'session', 1, 1, 0, '/workspace');
             INSERT INTO exchange_summary (exchange_id) VALUES (1);
             RELEASE fixture_exchange;",
        )?;
    let cancellation = objects.put(b"cancelled check input")?;
    let evidence = objects.put(b"check command evidence")?;
    let before = objects.put(b"setup before")?;
    let after = objects.put(b"setup after")?;
    let orphan = path(root.path(), &objects.put(b"unreferenced content")?)?;
    let mut run = check_run(
        "indexed-run",
        TimelinePlacement::Exchange {
            session_id: "session".into(),
            exchange_id: "1".into(),
            node_count: 0,
        },
        &cancellation,
    );
    let mut command = command(&evidence);
    command.context = Some(forge_exchange::checks::model::CheckCommand {
        purpose: forge_checks::CheckPurpose::Edit,
        definition_id: "prepare".into(),
        name: "Prepare".into(),
        area: "checks".into(),
        reason: "setup fixture".into(),
        matched_files: Vec::new(),
        category: forge_checks::CheckCategory::Format,
        directory: ".".into(),
        selection: forge_checks::CheckSelection::All,
        depends_on: Vec::new(),
        outcome: None,
        operation: None,
        invocation: None,
        resolved: None,
        edit_checkpoints: Some(forge_exchange::checks::model::CheckEditCheckpoints::Captured {
            before: Box::new(manifest(&before)),
            after: Box::new(manifest(&after)),
        }),
    });
    run.commands.push(command);
    assert!(
        forge_history::check::runtime::save_check_run(
            &mut connection,
            &objects,
            &run,
            None
        )?
        .is_some()
    );
    drop(connection);
    drop(store);
    drop(objects);

    assert_eq!(prune_history(root.path())?, Some(1));

    let objects = objects::open(root.path())?;
    for key in [cancellation, evidence, before, after] {
        objects.verify(&key)?;
    }
    assert!(!orphan.try_exists()?);
    Ok(())
}

fn check_run(id: &str, scope: TimelinePlacement, checkpoint: &str) -> CheckRun {
    CheckRun {
        id: id.into(),
        placement: Box::new(scope),
        revision: 1,
        context: None,
        lifecycle: Vec::new(),
        shell: Default::default(),
        executable: None,
        workspace: "workspace".into(),
        environment_digest: String::new(),
        started_at_ms: 1,
        completed_at_ms: None,
        cancelled_inputs: Some(manifest(checkpoint)),
        cancelled_run_id: None,
        state: CheckState::Pending,
        progress: Default::default(),
        planned_tests: None,
        workspace_identity: None,
        workspace_digest: Default::default(),
        commands: Vec::new(),
    }
}

fn command(checkpoint: &str) -> forge_harness::session::checks::CommandCheck {
    let mut command = forge_exchange::test_support::command_check("command");
    command.command = "fixture-command".into();
    command.evidence = Some(forge_exchange::checks::evidence::CheckEvidence {
        checkpoint: manifest(checkpoint),
        signature: "fixture".into(),
        source_identity: "fixture".into(),
    });
    command
}

fn manifest(object_id: &str) -> CheckpointRecord {
    CheckpointRecord {
        id: "capture".into(),
        session_id: "session".into(),
        workspace: "workspace".into(),
        head: "UNBORN".into(),
        tree: None,
        retained: None,
        file: vec![CheckpointFile {
            directory_link: false,
            path: "source.rs".into(),
            object_id: object_id.into(),
            mode: 0o100644,
        }],
        deleted: Vec::new(),
        checkout: Default::default(),
        excluded: Default::default(),
        created_at_ms: 2,
    }
}
