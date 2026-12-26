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
            Self::new(
                store.session_cache(&session.id).unwrap(),
                Default::default(),
            )
            .unwrap(),
        );
        tasks
            .start_test_task(
                &mut store,
                Task::goal("Finish".into(), Default::default(), 1),
                1,
            )
            .unwrap();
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
    let permit = task.permit();
    let paused = tasks.pause(&mut store, &task.revision, 2)?;
    assert!(permit.validate(tasks.current()?.as_ref()).is_err());
    assert!(
        store
            .commit_task_change(session_id, Some(permit.revision()), 3, |active| {
                Ok(active.take())
            })
            .is_err()
    );
    let instruction = crate::plan::task_step(forge_provider_api::forge::TaskStep::GoalResume);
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
    let receipt = resumed.permit();
    tasks.pause(&mut store, &resumed.revision, 6)?;
    assert!(!tasks.acknowledge_input(
        &mut store,
        TaskInputKind::Entry,
        &resumed.revision,
        &entry,
        None,
        7,
    )?);
    assert!(tasks.acknowledge_input(
        &mut store,
        TaskInputKind::Entry,
        &resumed.revision,
        &entry,
        Some(&receipt),
        7,
    )?);
    let stopped = tasks.current()?.unwrap();
    assert_eq!(stopped.status(), TaskStatus::Paused);
    assert_eq!(
        stopped.entry.as_ref().map(|entry| entry.status),
        Some(crate::task::TaskInputStatus::Accepted)
    );
    // A receipt for another input identity still changes nothing.
    assert!(!tasks.acknowledge_input(
        &mut store,
        TaskInputKind::Entry,
        &resumed.revision,
        &TaskInputId::fresh(),
        Some(&receipt),
        8,
    )?);
    Ok(())
}

/// Send the fixture goal's first instruction and accept it as the provider would.
fn accept_entry(store: &mut HistoryStore, tasks: &SessionTasks) -> Result<TaskPermit> {
    let task = tasks.current()?.context("missing goal")?;
    store.commit_task_change("session", Some(&task.revision), 2, |active| {
        active.as_mut().context("missing goal")?.edit(|task| {
            let start = crate::plan::task_step(forge_provider_api::forge::TaskStep::GoalStart);
            task.request_entry(start, 2)
        })
    })?;
    let task = tasks.current()?.context("missing goal")?;
    let entry = task.entry.as_ref().context("missing entry")?.id.clone();
    assert!(tasks.acknowledge_input(
        store,
        TaskInputKind::Entry,
        &task.revision,
        &entry,
        None,
        2
    )?);
    Ok(tasks.current()?.context("missing goal")?.permit())
}

/// Read the goal and its workspace checkpoint from SQLite rather than the cache.
fn saved_goal(store: &HistoryStore) -> Result<(Option<String>, Task)> {
    let task = store
        .load_session("session")?
        .and_then(|session| session.active_task)
        .context("missing saved goal")?;
    let WorkflowSnapshot::Goal { goal } = &task.workflow else {
        crate::error::bail!("saved task is not a goal");
    };
    Ok((goal.workspace_checkpoint.clone(), task))
}

fn workspace_checkpoint(store: &HistoryStore) -> Result<Arc<forge_checkpoint::CheckpointRecord>> {
    let mut checkpoint = forge_checkpoint::CheckpointRecord {
        id: String::new(),
        session_id: "session".into(),
        workspace: "workspace".into(),
        head: "UNBORN".into(),
        tree: None,
        retained: None,
        file: Vec::new(),
        deleted: Vec::new(),
        checkout: Default::default(),
        excluded: Default::default(),
        created_at_ms: 3,
    };
    checkpoint.id = store.checkpoint_identity(&checkpoint)?;
    Ok(Arc::new(checkpoint))
}

/// Run one turn of the open exchange to a normal finish.
fn complete_turn(
    store: &mut HistoryStore,
    exchange: &mut crate::session::Exchange,
    now_ms: i64,
) -> Result<()> {
    use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

    let address = crate::history::test::allocate_fixture_turn(store, exchange, now_ms)?;
    crate::session::fixture::start(
        store,
        exchange,
        &address.scope.clone().into(),
        &ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(now_ms)),
        },
    )?;
    let result = forge_provider_api::TurnResult::new(
        forge_exchange::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        },
        now_ms + 1,
        None,
        Vec::new(),
        Vec::new(),
        None,
    )?;
    let completed =
        crate::session::provider::test_support::completed_turn(address.scope.clone(), result)?;
    let terminal = exchange
        .prepare_terminal_turn(&address, &completed, now_ms + 1)?
        .context("the turn cannot finish")?;
    exchange.apply_terminal_turn(&terminal);
    Ok(())
}

/// Stop pauses the task before its exchange closes, and the user can resume in between. The
/// recorded turn exists only in the cached task until then, so the pause must save it or the
/// resume sends the goal's first instruction to a model that already acted on it.
#[test]
fn resume_before_a_deferred_close_does_not_repeat_the_first_instruction() -> Result<()> {
    let (_root, mut store, tasks) = SessionTasks::test_goal();
    let permit = accept_entry(&mut store, &tasks)?;
    let first = tasks.current()?.context("missing goal")?;
    assert!(first.unread_entry().is_some());
    let mut exchange = crate::history::test::running_exchange("orchard-survey");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    complete_turn(&mut store, &mut exchange, 12)?;
    let turn = crate::task::TaskTurnId {
        exchange_ordinal: exchange.ordinal,
        turn_ordinal: 1,
    };
    tasks.record_task_turn(
        &permit,
        &exchange.id,
        turn.clone(),
        TaskTurnEvidence::default(),
    )?;
    assert!(saved_goal(&store)?.1.unread_entry().is_some());

    let paused = tasks.pause(&mut store, &first.revision, 15)?;
    let (_, saved) = saved_goal(&store)?;
    assert!(saved.turn_recorded(&turn));
    let instruction = saved
        .resume_input(None)
        .context("missing resume instruction")?;
    assert_ne!(
        Some(&instruction),
        first.entry.as_ref().map(|entry| &entry.instruction)
    );
    store.commit_task_change("session", Some(&paused.revision), 16, |active| {
        active
            .as_mut()
            .context("missing goal")?
            .resume(Some(instruction.clone()), 16)
    })?;

    exchange.finish(crate::session::ExchangeOutcome::Cancelled, 17)?;
    store.close_exchange(&exchange, None, &[], |active, changed| {
        crate::session::tasks::task_outcome_apply(active, &exchange, changed, None, None)
    })?;
    let (_, resumed) = saved_goal(&store)?;
    assert_eq!(resumed.status(), TaskStatus::Running);
    assert!(resumed.turn_recorded(&turn));
    assert_eq!(
        resumed.pending_entry().map(|entry| &entry.instruction),
        Some(&instruction)
    );
    Ok(())
}

/// Without a Git checkpoint at close, the workspace a goal turn captured must be saved with the
/// task that names it, or the goal's next turn has nothing to compare against.
#[test]
fn goal_workspace_is_saved_with_the_task_that_names_it() -> Result<()> {
    let (_root, mut store, tasks) = SessionTasks::test_goal();
    let permit = accept_entry(&mut store, &tasks)?;
    let mut exchange = crate::history::test::running_exchange("orchard-survey");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    complete_turn(&mut store, &mut exchange, 12)?;
    let checkpoint = workspace_checkpoint(&store)?;
    tasks.record_task_turn(
        &permit,
        &exchange.id,
        crate::task::TaskTurnId {
            exchange_ordinal: exchange.ordinal,
            turn_ordinal: 1,
        },
        TaskTurnEvidence {
            progressed: true,
            workspace: Some(Arc::clone(&checkpoint)),
            ..Default::default()
        },
    )?;
    assert_eq!(saved_goal(&store)?.0, None);
    assert!(store.load_checkpoint(&checkpoint.id)?.is_none());

    exchange.finish(crate::session::ExchangeOutcome::Complete, 15)?;
    store.close_exchange(&exchange, None, &[], |active, changed| {
        crate::session::tasks::task_outcome_apply(active, &exchange, changed, None, None)
    })?;
    assert_eq!(
        saved_goal(&store)?.0.as_deref(),
        Some(checkpoint.id.as_str())
    );
    assert!(store.load_checkpoint(&checkpoint.id)?.is_some());
    Ok(())
}

/// A refused completion belongs to its own turn. Keeping the refusal would block the valid
/// request that a later turn of the same exchange makes.
#[test]
fn goal_finishes_on_the_turn_after_a_refused_completion() -> Result<()> {
    let (_root, mut store, tasks) = SessionTasks::test_goal();
    let permit = accept_entry(&mut store, &tasks)?;
    let mut exchange = crate::history::test::running_exchange("orchard-survey");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let request = crate::task::GoalRequest {
        permit: permit.clone(),
        termination: crate::task::GoalTermination::Complete,
        message: "Counted every tree".into(),
    };
    for (turn_ordinal, refusal) in [(1, Some("Another session is editing files")), (2, None)] {
        complete_turn(&mut store, &mut exchange, 10 + 3 * turn_ordinal as i64)?;
        tasks.record_task_turn(
            &permit,
            &exchange.id,
            crate::task::TaskTurnId {
                exchange_ordinal: exchange.ordinal,
                turn_ordinal,
            },
            TaskTurnEvidence {
                goal_request: Some(&request),
                refusal: refusal.map(str::to_owned),
                ..Default::default()
            },
        )?;
    }
    exchange.finish(crate::session::ExchangeOutcome::Complete, 19)?;
    let closed = store.close_exchange(&exchange, None, &[], |active, changed| {
        crate::session::tasks::task_outcome_apply(active, &exchange, changed, None, None)
    })?;
    assert_eq!(closed, Some(TaskKind::Goal));
    assert!(tasks.current()?.is_none());
    Ok(())
}
