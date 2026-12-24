use super::*;

impl SessionTasks {
    pub(crate) fn test_goal() -> (tempfile::TempDir, HistoryStore, Arc<Self>) {
        let root = tempfile::tempdir().unwrap();
        let mut store = HistoryStore::open(root.path()).unwrap();
        let session = crate::session::SessionInfo {
            name: "Test".into(),
            provider: "mock".into(),
            provider_label: String::new(),
            model: "mock".into(),
            effort: String::new(),
            created_at_ms: 0,
            updated_at_ms: 0,
            ..crate::history::test::session("session", "workspace")
        };
        store.save_session(&session).unwrap();
        let tasks = Arc::new(
            Self::new(store.session_cache(&session.id).unwrap(), Default::default()).unwrap(),
        );
        tasks.start_test_task(&mut store, Task::goal("Finish".into(), Default::default(), 1), 1).unwrap();
        (root, store, tasks)
    }

    pub(crate) fn start_test_task(
        &self,
        store: &mut HistoryStore,
        next: Task,
        now_ms: i64,
    ) -> Result<Task> {
        let current = self.current()?;
        let fence = TaskFence::Revision(current.as_ref().map(|task| &task.revision));
        store.commit_task(self.session_cache.session_id(), fence, now_ms, |active| {
            let mut records = TaskRecords::default();
            let task = self.replace_task(active, next, now_ms, None, &mut records)?;
            Ok((task.clone(), records))
        })
    }
}

/// Reject task and artifact publication when an equal-version working document changed.
#[test]
fn changed_document_prevents_task_commit() -> Result<()> {
    let (root, mut store, tasks) = SessionTasks::test_goal();
    let artifact = crate::session::planning::fixture_plan("document-plan", "Design the change");
    let task = tasks.start_test_task(&mut store, Task::plan(artifact.clone(), 2)?, 2)?;
    let files = crate::session::planning::PlanFileStore::new(root.path(), root.path()).unwrap();
    let original = crate::session::planning::test_fixture("document-plan", "original");
    files.create_working_document("session", "document-plan", &original)?;
    let mut intervening = original.clone();
    intervening.overview = "new content at the same version".into();
    files.write_working_document_if_unchanged(
        "session",
        "document-plan",
        &original,
        &intervening,
    )?;
    let stale = files.write_working_document_if_unchanged(
        "session",
        "document-plan",
        &original,
        &original,
    );
    assert!(matches!(
        stale.unwrap_err().kind(),
        crate::error::HarnessError::WorkingDocumentChangedError(_)
    ));
    let mut updated = artifact.clone();
    updated.model_revision = 1;
    let mut exchange = crate::history::test::running_exchange("document-exchange");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    exchange.check_setup = Some(crate::session::checks::CheckSetupState::Discovery);
    let error = tasks
        .apply_with_plan_document(
            &mut store,
            &task.permit(),
            files.guard_working_document(&original),
            super::super::TaskEvent::PlanArtifactUpdated(Box::new(updated.clone())),
            crate::history::TaskRecords {
                borrowed_exchange: Some(&exchange),
                ..Default::default()
            },
            3,
        )
        .unwrap_err();
    assert!(matches!(
        error.kind(),
        crate::error::HarnessError::WorkingDocumentChangedError(_)
    ));
    assert_eq!(store.load_plan("document-plan")?.unwrap().model_revision, 0);
    assert_eq!(tasks.current()?.unwrap().revision, task.revision);
    assert_eq!(
        store.load_exchange(&exchange.id)?.unwrap().check_setup,
        None
    );

    tasks.apply_with_plan_document(
        &mut store,
        &task.permit(),
        files.guard_working_document(&intervening),
        super::super::TaskEvent::PlanArtifactUpdated(Box::new(updated)),
        crate::history::TaskRecords {
            borrowed_exchange: Some(&exchange),
            ..Default::default()
        },
        4,
    )?;
    assert_eq!(store.load_plan("document-plan")?.unwrap().model_revision, 1);
    assert_eq!(
        store.load_exchange(&exchange.id)?.unwrap().check_setup,
        Some(crate::session::checks::CheckSetupState::Discovery)
    );
    Ok(())
}

/// A Stop that pauses the task before the session records provider acceptance still
/// records that acceptance on the entry.
///
/// The pause rotated the observation fence the receipt was bound to, so the acknowledgement
/// was dropped and the entry stayed pending beside an accepted receipt. The next resume then
/// reused the entry's input identity, delivery completed it as already accepted without
/// running a turn, and every later resume failed the same way.
#[test]
fn entry_acceptance_after_pause_is_recorded() -> Result<()> {
    let (_root, mut store, tasks) = SessionTasks::test_goal();
    let session_id = tasks.session_cache.session_id();
    let task = tasks.current()?.unwrap();
    let permit = tasks.admit(TaskKind::Goal)?;
    let paused = tasks.pause(&mut store, &task.revision, 2)?;
    assert!(tasks.admit(TaskKind::Goal).is_err());
    assert!(permit.validate(tasks.current()?.as_ref()).is_err());
    assert!(
        store.commit_task_change(session_id, Some(permit.revision()), 3, |active| {
            Ok(active.take())
        }).is_err()
    );
    let instruction = crate::session::planning::task_step(
        forge_provider_api::forge::TaskStep::GoalResume,
    );
    store.commit_task_change(session_id, Some(&paused.revision), 3, |active| {
        active.as_mut().unwrap().resume(Some(instruction), 3)
    })?;
    let resumed = tasks.current()?.unwrap();
    let previous = resumed.entry.as_ref().unwrap();
    let paused = tasks.pause(&mut store, &resumed.revision, 4)?;
    store.commit_task_change(session_id, Some(&paused.revision), 5, |active| {
        active.as_mut().unwrap().resume(None, 5)
    })?;
    let resumed = tasks.current()?.unwrap();
    let reissued = resumed.entry.as_ref().unwrap();
    assert_ne!(reissued.id, previous.id);
    assert_eq!(reissued.instruction, previous.instruction);
    let entry = resumed.entry.as_ref().unwrap().id.clone();
    let receipt = resumed.permit().receipt();
    tasks.pause(&mut store, &resumed.revision, 6)?;
    assert!(!tasks.acknowledge_input(
        &mut store,
        TaskReceiptInput::Entry,
        &resumed.revision,
        &entry,
        None,
        7,
    )?);
    assert!(tasks.acknowledge_input(
        &mut store,
        TaskReceiptInput::Entry,
        &resumed.revision,
        &entry,
        Some(&receipt),
        7,
    )?);
    let stopped = tasks.current()?.unwrap();
    assert_eq!(stopped.status(), TaskStatus::Paused);
    assert_eq!(
        stopped.entry.as_ref().map(|entry| entry.status),
        Some(crate::session::tasks::TaskInputStatus::Accepted)
    );
    // A receipt for another input identity still changes nothing.
    assert!(!tasks.acknowledge_input(
        &mut store,
        TaskReceiptInput::Entry,
        &resumed.revision,
        &TaskInputId::fresh(),
        Some(&receipt),
        8,
    )?);
    Ok(())
}
