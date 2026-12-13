use std::{
    fs,
    path::{Path, PathBuf},
};

use anyhow::{Result, ensure};
use serde_json::json;

use crate::{
    checkpoint::{CheckpointFile, CheckpointRecord},
    checks::{CheckRun, CheckState},
    session::SessionStore,
    storage::{SqliteStore, state::version_directory},
    timeline::TimelineOwner,
};

use super::reclaim_idle_objects as reclaim_indexed_objects;
use artifact::record::{artifact_get, artifact_put};
use forge_harness_storage::artifact;

#[test]
fn capture_objects_survive_draft_and_amendment_recovery_until_session_deletion() -> Result<()> {
    let root = tempfile::tempdir()?;
    let store = SqliteStore::open(root.path())?;
    let plans = crate::storage::state::directory(root.path()).join("plans/session");
    let draft = plans.join("draft/captures/src");
    let amendment = plans.join("amendments/2/draft");
    fs::create_dir_all(&draft)?;
    fs::create_dir_all(&amendment)?;
    let mut ids = Vec::new();
    let mut record = |name: &str| -> Result<serde_json::Value> {
        let id = store.objects.put(name.as_bytes())?;
        ids.push(id.clone());
        Ok(json!({"path": name, "source_digest": id, "declaration_object_id": id}))
    };
    fs::write(
        draft.join("file.rs.json"),
        record("src/file.rs")?.to_string(),
    )?;
    fs::write(
        amendment.join("capture-recovery.json"),
        record("extra.rs")?.to_string(),
    )?;
    let undo = json!({"old.rs": record("old.rs")?});
    fs::write(plans.join("draft/refresh-recovery.json"), undo.to_string())?;
    drop(store);
    assert_eq!(reclaim(root.path(), &mut || Ok(()))?, Some(0));
    let objects = crate::storage::objects::open(root.path())?;
    for id in ids {
        objects.get(&id)?;
    }
    drop(objects);
    crate::plan::PlanFileStore::new(root.path(), "")?.delete_session("session")?;
    assert_eq!(reclaim(root.path(), &mut || Ok(()))?, Some(3));
    Ok(())
}

#[test]
fn keeps_manifest_dependencies_and_leaves_selected_source_files_in_place() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    let source = root.path().join("attachment.txt");
    fs::write(&source, b"file selected but not submitted")?;
    let file = store.objects.put(b"indirect checkpoint file")?;
    let checkpoint = store.save_event_checkpoint(&manifest(&file))?;
    let manifest_id =
        artifact::record::checkpoint_manifest(&store.connection, &checkpoint)?.unwrap();
    let orphan =
        crate::storage::objects::path(root.path(), &store.objects.put(b"unreferenced content")?)?;
    let legacy = crate::storage::objects::open_version(root.path(), 106)?;
    let older_bytes = legacy.put(b"unrelated older version")?;
    let extra = orphan.parent().unwrap().join("unmanaged-file.txt");
    fs::write(&extra, b"outside the SHA object layout")?;
    drop(store);

    assert_eq!(reclaim(root.path(), &mut || Ok(()))?, Some(1));

    let store = SqliteStore::open(root.path())?;
    assert_eq!(store.objects.get(&file)?, b"indirect checkpoint file");
    let retained = artifact_get(&store.connection, manifest_id)?.unwrap();
    assert!(retained.read(&store.objects, None).is_ok());
    assert_eq!(fs::read(&source)?, b"file selected but not submitted");
    assert_eq!(legacy.get(&older_bytes)?, b"unrelated older version");
    assert!(extra.is_file());
    assert!(!orphan.try_exists()?);
    Ok(())
}

#[test]
fn defers_while_an_owner_holds_the_version_lease() -> Result<()> {
    let root = tempfile::tempdir()?;
    let store = SqliteStore::open(root.path())?;
    let orphan =
        crate::storage::objects::path(root.path(), &store.objects.put(b"unreferenced content")?)?;
    assert_eq!(reclaim(root.path(), &mut || Ok(()))?, None);
    assert!(orphan.is_file());
    drop(store);

    assert_eq!(reclaim(root.path(), &mut || Ok(()))?, Some(1));
    assert!(!orphan.try_exists()?);
    Ok(())
}

#[test]
fn object_sweep_keeps_bytes_until_the_last_artifact_owner_is_deleted() -> Result<()> {
    use crate::storage::event_store::notice::{self, NoticeKind, NoticeOwner, NoticeRowWrite};

    let root = tempfile::tempdir()?;
    let bytes = b"body retained by two sessions";
    let mut store = SqliteStore::open(root.path())?;
    let transaction = store.connection.transaction()?;
    for (session, event_id) in [("first", 1), ("second", 2)] {
        transaction.execute(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                 deleted, created_at_ms, updated_at_ms)
             VALUES (?1, '.', ?1, 0, 'mock', '{}', 0, 1, 1)",
            [session],
        )?;
        let artifact = artifact_put(&transaction, &store.objects, bytes)?;
        notice::insert_row(
            &transaction,
            NoticeRowWrite {
                owner: NoticeOwner::Session(session),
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
    let path = crate::storage::objects::path(root.path(), &crate::plan::digest(bytes))?;
    store.mark_event_session_deleted("first", 3)?;
    store.sweep_event_session_deletions([("first".into(), || Ok(()))])?;
    let remaining: i64 =
        store
            .connection
            .query_row("SELECT count(*) FROM artifact", [], |row| row.get(0))?;
    assert_eq!(remaining, 1);
    drop(store);
    assert_eq!(reclaim(root.path(), &mut || Ok(()))?, Some(0));
    assert_eq!(fs::read(&path)?, bytes);

    let mut store = SqliteStore::open(root.path())?;
    store.mark_event_session_deleted("second", 4)?;
    store.sweep_event_session_deletions([("second".into(), || Ok(()))])?;
    drop(store);
    assert_eq!(reclaim(root.path(), &mut || Ok(()))?, Some(1));
    assert!(!path.try_exists()?);
    Ok(())
}

#[test]
fn preserves_every_blob_if_a_manifest_cannot_be_marked() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    let file = store.objects.put(b"indirect checkpoint file")?;
    let checkpoint = store.save_event_checkpoint(&manifest(&file))?;
    let manifest_id =
        artifact::record::checkpoint_manifest(&store.connection, &checkpoint)?.unwrap();
    let retained = artifact_get(&store.connection, manifest_id)?.unwrap();
    let path = crate::storage::objects::path(root.path(), &retained.content.object_key)?;
    let original = fs::read(&path)?;
    fs::write(&path, b"corrupt manifest")?;
    let orphan =
        crate::storage::objects::path(root.path(), &store.objects.put(b"unreferenced content")?)?;
    drop(store);

    let error = reclaim(root.path(), &mut || Ok(())).unwrap_err();
    assert!(format!("{error:#}").contains("object digest mismatch"));
    assert!(orphan.is_file());

    fs::write(&path, original)?;
    assert_eq!(reclaim(root.path(), &mut || Ok(()))?, Some(1));
    assert!(!orphan.try_exists()?);
    Ok(())
}

#[test]
fn resumes_after_interruption_between_unlinks() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    let first =
        crate::storage::objects::path(root.path(), &store.objects.put(b"first unreachable blob")?)?;
    let second = crate::storage::objects::path(
        root.path(),
        &store.objects.put(b"second unreachable blob")?,
    )?;
    let transaction = store.connection.transaction()?;
    let retained = artifact_put(&transaction, &store.objects, b"registered artifact")?;
    transaction.commit()?;
    let retained_path = crate::storage::objects::path(root.path(), &retained.content.object_key)?;
    drop(store);

    let error = reclaim(root.path(), &mut || {
        ensure!(
            first.try_exists()? && second.try_exists()?,
            "maintenance lost its time budget"
        );
        Ok(())
    })
    .unwrap_err();
    assert!(format!("{error:#}").contains("maintenance lost its time budget"));
    assert_ne!(first.try_exists()?, second.try_exists()?);
    assert!(retained_path.is_file());

    assert_eq!(reclaim(root.path(), &mut || Ok(()))?, Some(1));
    assert_eq!(reclaim(root.path(), &mut || Ok(()))?, Some(0));
    assert!(retained_path.is_file());
    assert!(!first.try_exists()? && !second.try_exists()?);
    Ok(())
}

#[test]
fn yields_to_waiting_admission_before_deleting_or_completing() -> Result<()> {
    let root = tempfile::tempdir()?;
    let store = SqliteStore::open(root.path())?;
    let orphan =
        crate::storage::objects::path(root.path(), &store.objects.put(b"unreferenced content")?)?;
    drop(store);

    let mut admission = None;
    let completed = reclaim_indexed_objects(
        root.path(),
        &mut || {
            assert!(admission.is_none());
            let gate = version_lock_file(root.path().join("state-schema.lock"))?;
            gate.try_lock()?;
            let first_open = version_lock_file(
                root.path()
                    .join("locks")
                    .join(format!("v{}.lock", crate::storage::state::VERSION)),
            )?;
            assert!(matches!(
                first_open.try_lock_shared(),
                Err(fs::TryLockError::WouldBlock)
            ));
            admission = Some((gate, first_open));
            Ok(())
        },
        || anyhow::bail!("a preempted pass must leave pending work"),
    )?;
    assert_eq!(completed, None);
    assert!(orphan.is_file());
    let (_gate, pending) = admission
        .take()
        .expect("foreground requested state admission");
    pending.try_lock_shared()?;
    Ok(())
}

#[test]
fn completion_retires_pending_work_under_the_version_lease() -> Result<()> {
    let root = tempfile::tempdir()?;
    let store = SqliteStore::open(root.path())?;
    let orphan =
        crate::storage::objects::path(root.path(), &store.objects.put(b"unreferenced content")?)?;
    let pending = version_directory(root.path(), crate::storage::state::VERSION).join("pending");
    fs::write(&pending, b"pending object reclamation")?;
    drop(store);

    let completed = reclaim_indexed_objects(root.path(), &mut || Ok(()), || {
        let version = version_lock_file(
            root.path()
                .join("locks")
                .join(format!("v{}.lock", crate::storage::state::VERSION)),
        )?;
        assert!(matches!(
            version.try_lock_shared(),
            Err(fs::TryLockError::WouldBlock)
        ));
        assert!(!orphan.try_exists()?);
        fs::remove_file(&pending)?;
        Ok(())
    })?;
    assert_eq!(completed, Some(1));
    assert!(!pending.try_exists()?);
    Ok(())
}

#[test]
fn keeps_check_baseline_and_session_check_artifacts_without_indexed_checkpoint_rows() -> Result<()>
{
    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    let workspace = root.path().join("worktree");
    let session = crate::storage::test::session("session", workspace.to_str().unwrap());
    store.save_session(&session)?;
    let check_root =
        version_directory(root.path(), crate::storage::state::VERSION).join("session/checks");
    let baseline = store.objects.put(b"check applicability capture")?;
    let capture = store.objects.put(b"session check input snapshot")?;
    let orphan =
        crate::storage::objects::path(root.path(), &store.objects.put(b"unreferenced content")?)?;
    fs::create_dir_all(&check_root)?;
    fs::write(
        check_root.join("change-baseline.json"),
        serde_json::to_vec(&json!({"owner":"check-owner","checkpoint":manifest(&baseline)}))?,
    )?;

    let mut run = check_run("session-run", TimelineOwner::session(&session.id), &capture);
    run.commands
        .push(command(&capture, PathBuf::from("unused"))?);
    let run_directory = check_root.join(&run.id);
    fs::create_dir_all(&run_directory)?;
    fs::write(
        run_directory.join("record.json"),
        crate::codec::to_vec(&json!({
            "version": crate::storage::state::VERSION, "run": run,
        }))?,
    )?;
    drop(store);

    assert_eq!(reclaim(root.path(), &mut || Ok(()))?, Some(1));
    let store = SqliteStore::open(root.path())?;
    assert_eq!(
        store.objects.get(&baseline)?,
        b"check applicability capture"
    );
    assert_eq!(
        store.objects.get(&capture)?,
        b"session check input snapshot"
    );
    assert!(!orphan.try_exists()?);
    Ok(())
}

#[test]
fn keeps_indexed_check_inputs_and_preparation_snapshots() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    store.save_session(&crate::storage::test::session("session", "workspace"))?;
    store.connection.execute(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (1, 'session', 1, 1, 0)",
        [],
    )?;
    let cancellation = store.objects.put(b"cancelled check input")?;
    let evidence = store.objects.put(b"check command evidence")?;
    let before = store.objects.put(b"preparation before")?;
    let after = store.objects.put(b"preparation after")?;
    let orphan =
        crate::storage::objects::path(root.path(), &store.objects.put(b"unreferenced content")?)?;
    let mut run = check_run(
        "indexed-run",
        TimelineOwner::Exchange {
            session_id: "session".into(),
            exchange_id: "1".into(),
            node_count: 0,
        },
        &cancellation,
    );
    let mut command = crate::codec::to_value(command(&evidence, PathBuf::new())?)?;
    command["context"] = json!({
        "purpose": "prepare", "definition_id": "prepare", "name": "Prepare", "area": "checks",
        "reason": "preparation fixture", "matched_files": [], "category": "format", "directory": ".",
        "selection": crate::checks::CheckSelection::All, "depends_on": [],
        "preparation": { "state": "captured", "before": manifest(&before), "after": manifest(&after) }
    });
    run.commands.push(crate::codec::from_value(command)?);
    assert!(store.event_check_write(&run, None)?.is_some());
    drop(store);

    assert_eq!(reclaim(root.path(), &mut || Ok(()))?, Some(1));
    let store = SqliteStore::open(root.path())?;
    for key in [cancellation, evidence, before, after] {
        store.objects.verify(&key)?;
    }
    assert!(!orphan.try_exists()?);
    Ok(())
}

fn check_run(id: &str, owner: TimelineOwner, checkpoint: &str) -> CheckRun {
    CheckRun {
        id: id.into(),
        owner: Box::new(owner),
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

fn command(checkpoint: &str, output: PathBuf) -> Result<crate::checks::CommandCheck> {
    Ok(crate::codec::from_value(json!({
        "id": "command", "command": "fixture-command", "state": "pending",
        "stdout": "", "stderr": "", "output": output, "output_bytes": 0, "preview": "",
        "evidence": { "checkpoint": manifest(checkpoint), "signature": "fixture", "source_identity": "fixture" },
    }))?)
}

fn reclaim(root: &Path, check: &mut dyn FnMut() -> Result<()>) -> Result<Option<u64>> {
    reclaim_indexed_objects(root, check, || Ok(()))
}

fn version_lock_file(path: impl AsRef<Path>) -> Result<fs::File> {
    Ok(fs::OpenOptions::new().read(true).write(true).open(path)?)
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
