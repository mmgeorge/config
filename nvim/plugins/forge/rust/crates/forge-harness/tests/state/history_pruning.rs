//! Check that reclamation never discards live history, check evidence or
//! recoverable drafts.
#![allow(
  clippy::disallowed_methods,
  reason = "the fixture owns each history writer and checks recovery through a new connection"
)]

use {
  super::fixtures::{draft, implementation, session},
  forge_harness::{
    error::Result,
    history::{HistoryStore, prune_history, state},
    session::checkpoints::{CheckpointFile, CheckpointRecord},
  },
  forge_history::{
    artifact::record::{artifact_get, artifact_put, checkpoint_manifest},
    objects,
  },
  serde::Serialize,
  std::{
    fs,
    path::{Path, PathBuf},
  },
};

#[test]
fn pruning_reclaims_obsolete_versions_while_current_history_is_in_use() -> Result<()> {
  use forge_history::state::{StateLease, VERSION, version_directory};

  let root = tempfile::tempdir()?;
  let retired = VERSION - 2;
  let busy = VERSION - 1;
  let newer = VERSION + 1;
  drop(StateLease::open_version(root.path(), retired)?);
  let busy_owner = StateLease::open_version(root.path(), busy)?;
  drop(StateLease::open_version(root.path(), newer)?);
  let alias = root.path().join(format!("state/v0{retired}"));
  fs::create_dir(&alias)?;
  let mut store = HistoryStore::open(root.path())?;
  store.save_session(&session("observatory", "workspace")?)?;

  let report = prune_history(root.path())?;
  assert_eq!(report.removed_versions, [retired]);
  assert_eq!(report.skipped_versions, [busy]);
  assert_eq!(report.removed_objects, None);
  assert!(report.current_failure.is_none());
  assert!(!version_directory(root.path(), retired).exists());
  assert!(busy_owner.directory().is_dir());
  assert!(version_directory(root.path(), newer).is_dir());
  assert!(alias.is_dir());
  assert!(store.load_session("observatory")?.is_some());
  Ok(())
}

#[test]
fn cancelled_pruning_retains_unlocked_versions_for_retry() -> Result<()> {
  use {
    forge_harness::history::prune_history_until,
    forge_history::state::{StateLease, VERSION},
    std::sync::atomic::AtomicBool,
  };

  let root = tempfile::tempdir()?;
  let version = VERSION - 1;
  let lease = StateLease::open_version(root.path(), version)?;
  let file = lease.directory().join("notes");
  fs::write(&file, b"saved draft")?;
  drop(lease);

  let stopped = prune_history_until(root.path(), &AtomicBool::new(true))?;
  assert_eq!(stopped.skipped_versions, [version]);
  assert_eq!(fs::read(&file)?, b"saved draft");
  assert_eq!(prune_history(root.path())?.removed_versions, [version]);
  assert!(!file.try_exists()?);
  Ok(())
}

#[test]
fn pruning_can_remove_obsolete_history_when_current_history_is_invalid() -> Result<()> {
  use forge_history::state::{StateLease, VERSION, version_directory};

  let root = tempfile::tempdir()?;
  let retired = VERSION - 1;
  drop(StateLease::open_version(root.path(), retired)?);
  drop(StateLease::open(root.path())?);
  let report = prune_history(root.path())?;
  assert_eq!(report.removed_versions, [retired]);
  assert!(report.current_failure.is_some());
  assert!(!version_directory(root.path(), retired).exists());
  assert!(state::directory(root.path()).is_dir());
  Ok(())
}

#[test]
fn deletion_preserves_live_goal_and_plan_checkpoints() -> Result<()> {
  use forge_harness::task::Task;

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
  let forge_harness::task::WorkflowSnapshot::Goal { goal } = &mut snapshot.workflow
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
  prune_history(root.path())?
    .removed_objects
    .expect("unowned fixture");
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
  use forge_history::{
    Result, ensure,
    retention::objects::{WorkflowObjects, collect},
    state::IdleVersion,
  };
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
  let prune_objects = |root: &Path, check: &mut dyn FnMut() -> Result<()>| -> Result<Option<u64>> {
    let Some(lease) = IdleVersion::try_open(root, forge_history::state::VERSION)?
    else {
      return Ok(None);
    };
    collect::<NoWorkflows>(&lease, check).map(Some)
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
    ensure!(first.try_exists()? && second.try_exists()?, "maintenance lost its time budget");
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
fn capture_objects_survive_in_drafts_and_amendments_until_session_deletion() -> Result<()> {
  let root = tempfile::tempdir()?;
  let mut store = HistoryStore::open(root.path())?;
  store.save_session(&session("session", "/workspace")?)?;
  drop(store);
  let objects = objects::open(root.path())?;
  let plans = state::directory(root.path()).join("plans/session");
  let draft = plans.join("draft/captures/src");
  let amendment = plans.join("amendments/2/draft/captures");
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
  fs::write(draft.join("file.rs.json"), serde_json::to_vec(&record("src/file.rs")?)?)?;
  fs::write(amendment.join("extra.rs.json"), serde_json::to_vec(&record("extra.rs")?)?)?;
  drop(objects);
  assert_eq!(prune_history(root.path())?.removed_objects, Some(0));
  let objects = objects::open(root.path())?;
  for id in ids {
    objects.get(&id)?;
  }
  drop(objects);
  let mut store = HistoryStore::open(root.path())?;
  store.delete_session("session")?;
  drop(store);
  assert!(plans.is_dir());
  assert_eq!(prune_history(root.path())?.removed_objects, Some(2));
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
  let error = prune_history(root.path())?
    .current_failure
    .expect("current sweep error");
  assert!(error.contains("object digest mismatch"));
  assert!(orphan.is_file());
  fs::write(&manifest_path, original)?;

  assert_eq!(prune_history(root.path())?.removed_objects, Some(1));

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
    notice::insert_row(&transaction, NoticeRowWrite {
      location: NoticeLocation::Session(session),
      item_id: None,
      detail_json: None,
      display_at_ms: event_id,
      heading: "Host file changes",
      body: None,
      kind: NoticeKind::HostFileChange(artifact.id),
    })?;
  }
  transaction.commit()?;
  let path = path(root.path(), &forge_harness::plan::digest(bytes))?;
  drop(database);
  store.delete_session("first")?;
  drop(store);
  drop(objects);
  assert_eq!(prune_history(root.path())?.removed_objects, Some(0));
  assert_eq!(fs::read(&path)?, bytes);

  let mut store = HistoryStore::open(root.path())?;
  store.delete_session("second")?;
  drop(store);
  assert_eq!(prune_history(root.path())?.removed_objects, Some(1));
  assert!(!path.try_exists()?);
  Ok(())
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
