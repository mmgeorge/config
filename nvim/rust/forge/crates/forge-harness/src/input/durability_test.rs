use super::*;
use crate::provider::submission::SubmissionStore;

#[derive(Clone, Copy, Debug)]
enum DispatchCut {
    NoSubmission,
    Prepared,
    Sending,
    Accepted,
    Cancelled,
}

/// Create a configured user draft in queue order.
fn queued_operation(id: &str) -> InputOperation {
    InputOperation {
        id: format!("operation-{id}"),
        control_revision: 0,
        after_control: None,
        action: InputAction::Submit {
            message: Box::new(InputMessage::queued(crate::input::InputDraft {
                id: id.into(),
                text: format!("draft {id}"),
                purpose: InputPurpose::User,
                attachments: Vec::new(),
                config: Some(serde_json::json!({"model":"fixture","effort":"low"})),
                intent: InputIntent::Queue,
            })),
        },
    }
}

fn attached_operation(root: &std::path::Path, id: &str) -> Result<InputOperation> {
    let source = root.join("資料.txt");
    std::fs::write(&source, "recorded attachment")?;
    let mut selected = crate::attachment::Attachment::import(root, &source)?.selection(1)?;
    let mut operation = queued_operation(id);
    let InputAction::Submit { message } = &mut operation.action else {
        unreachable!("fixture operation submits a prompt");
    };
    message.text.push(' ');
    selected.start = message.text.len();
    message.text.push_str(&selected.label);
    selected.end = message.text.len();
    message.attachments = vec![serde_json::to_value(selected)?];
    Ok(operation)
}

/// Create the real provider journal used to reconcile queue dispatch evidence.
fn submission_store(root: &std::path::Path) -> Result<Arc<SubmissionStore>> {
    fixture_session(root, "session")?;
    SubmissionStore::open(root, Arc::new(crate::trace::TraceStore::open(root)?))
}

fn fixture_session(root: &std::path::Path, id: &str) -> Result<crate::storage::SqliteStore> {
    use crate::session::SessionStore;

    let mut store = crate::storage::SqliteStore::open(root)?;
    if store.load_session(id)?.is_none() {
        store.save_session(&crate::storage::test::session(id, "."))?;
    }
    Ok(store)
}

fn queued_revision(queue: &SessionInputQueue, id: &str) -> Result<u64> {
    queue
        .snapshot()?
        .messages
        .iter()
        .find(|message| message.id == id)
        .map(|message| message.revision)
        .context("fixture prompt is not queued")
}

fn claim_queued(queue: &SessionInputQueue, id: &str) -> Result<InputMessage> {
    Ok(queue
        .claim(id, queued_revision(queue, id)?, InputRoute::Turn)?
        .context("the queue refused the fixture prompt")?
        .message)
}

/// Persist the turn request that the owner writes before native dispatch.
fn request_fixture_turn(
    root: &std::path::Path,
    session: &str,
    message: &InputMessage,
    submission: &Arc<crate::provider::submission::Submission>,
) -> Result<()> {
    let mut store = fixture_session(root, session)?;
    if !store.uses_event_history() {
        return Ok(());
    }
    let mut exchange =
        crate::storage::test::running_exchange(&format!("exchange:{}", submission.id()));
    exchange.session_id = session.into();
    exchange.agent_id = crate::session::HarnessSession::primary_agent_id(session);
    exchange.ordinal = store.next_exchange_ordinal(session)?;
    exchange.input_message_id = Some(message.id.clone());
    exchange.prompt = message.text.clone();
    exchange.opening = crate::exchange::ExchangeOpening::user_text(message.text.clone());
    store.save_event_exchange_opening(&exchange)?;
    let scope = forge_provider_api::InvocationScope::new(
        crate::provider::ThreadOwner::root(session),
        exchange.id.as_str(),
    );
    tokio::runtime::Builder::new_current_thread()
        .build()?
        .block_on(crate::storage::SqliteStore::persist_provider_turn_request(
            root,
            scope,
            Arc::clone(submission),
            submission.record()?.attempt_id,
            40,
        ))
}

/// Reopen a paused exchange with the durable turn and clock used by parked steering.
fn parked_fixture_exchange(
    store: &mut crate::storage::SqliteStore,
    id: &str,
    with_turn: bool,
) -> Result<crate::exchange::Exchange> {
    use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

    let mut exchange = crate::storage::test::running_exchange(id);
    let address = crate::turn::test_support::address(&exchange, "turn");
    if !store.uses_event_history() {
        if with_turn {
            exchange.start_turn(address, 30)?;
        }
        exchange.pause_for_restart(31)?;
        store.save_exchange(&exchange)?;
        return Ok(exchange);
    }

    store.save_event_exchange_opening(&exchange)?;
    crate::storage::test::seed_event_turn_request(store, &address.scope, 30)?;
    let event = ProviderEvent::Turn {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        event: TurnEvent::Started(TurnStarted::new(30)),
    };
    let start = exchange
        .observe_provider_evidence(&address.scope.into(), &event, 30, Vec::new())?
        .turn_start
        .context("recorded turn start")?;
    assert!(store.save_native_turn_start(&exchange, &start)?);
    let mut exchange = store
        .load_exchange(id)?
        .context("running fixture exchange")?;
    let previous_clock = exchange.clock;
    exchange.pause_for_restart(31)?;
    store.save_event_restart_pause(&exchange, previous_clock, 31)?;
    store.load_exchange(id)?.context("parked fixture exchange")
}

#[test]
fn failed_input_receipt_restores_addressed_queue_edits() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    for id in ["edited", "removed", "released"] {
        queue.apply(queued_operation(id))?;
        queue.apply(InputOperation {
            id: format!("reserve-{id}"),
            control_revision: 0,
            after_control: None,
            action: InputAction::Reserve {
                id: id.into(),
                revision: queued_revision(&queue, id)?,
                reservation: "edit".into(),
            },
        })?;
    }
    let original = serde_json::to_value(queue.snapshot()?)?;
    let database = crate::storage::test::raw_connection(root.path())?;
    let indexed = fixture_session(root.path(), "session")?.uses_event_history();
    let payload = || {
        database.query_row(if indexed {
        "SELECT json_group_array(json_array(id, state, ordinal, submission)) FROM (
             SELECT id, state, ordinal, submission FROM prompt WHERE session_id='session' ORDER BY recall_order
         )"
    } else {
        "SELECT payload FROM input_session WHERE session_id='session'"
    }, [], |row| row.get::<_, String>(0))
    };
    let original_payload = payload()?;
    database.execute_batch(if indexed {
        "CREATE TRIGGER refuse_input_receipt BEFORE UPDATE ON prompt
         WHEN NEW.id = 'removed' AND NEW.state = 'removed'
         BEGIN SELECT RAISE(ABORT, 'input receipt refused'); END;
         CREATE TRIGGER refuse_input_admission BEFORE INSERT ON prompt WHEN NEW.id = 'later'
         BEGIN SELECT RAISE(ABORT, 'input receipt refused'); END;"
    } else {
        "CREATE TRIGGER refuse_input_receipt BEFORE INSERT ON input_operation
         WHEN NEW.id IN ('edit-failed', 'operation-later')
         BEGIN SELECT RAISE(ABORT, 'input receipt refused'); END;"
    })?;
    let edit = InputOperation {
        id: "edit-failed".into(),
        control_revision: 0,
        after_control: None,
        action: InputAction::Commit {
            reservation: "edit".into(),
            edits: vec![
                InputEdit {
                    id: "edited".into(),
                    revision: queued_revision(&queue, "edited")?,
                    text: "replacement".into(),
                    attachments: Vec::new(),
                    config: Some(serde_json::json!({"model":"updated"})),
                },
                InputEdit {
                    id: "removed".into(),
                    revision: queued_revision(&queue, "removed")?,
                    text: String::new(),
                    attachments: Vec::new(),
                    config: None,
                },
            ],
        },
    };
    for operation in [edit.clone(), queued_operation("later")] {
        let id = operation.id.clone();
        let error = queue.apply(operation).err().context("commit should fail")?;
        assert!(format!("{error:#}").contains("input receipt refused"));
        assert!(queue.admission_receipt(&id)?.is_none());
        assert_eq!(serde_json::to_value(queue.snapshot()?)?, original);
        assert_eq!(payload()?, original_payload);
    }
    assert!(!queue.owns("later")?);
    database.execute_batch(
        "DROP TRIGGER refuse_input_receipt; DROP TRIGGER IF EXISTS refuse_input_admission;",
    )?;
    let update = queue.apply(edit)?;
    assert!(update.snapshot.is_none());
    assert_eq!(update.removed, ["removed"]);
    assert_eq!(update.upsert[0].text, "replacement");
    assert!(update.upsert[1].reservation().is_none());
    assert!(queue.apply(queued_operation("later"))?.error.is_none());
    Ok(())
}

/// Adoption preserves the retained owner and declines a stale durable predecessor before transfer.
#[test]
fn parked_steering_adoption_matches_reopen_and_declines_stale_source() -> Result<()> {
    use crate::session::state_machine::SessionPhase;
    use crate::timeline::TimelineEntry;
    use crate::timeline::stream::{TimelineOperation, TimelineStream};

    let root = tempfile::tempdir()?;
    let mut store = fixture_session(root.path(), "session")?;
    let mut exchange = parked_fixture_exchange(&mut store, "original", true)?;
    let scope = exchange
        .turn
        .last()
        .context("parked fixture turn")?
        .provider()
        .scope
        .clone();
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    let selected = ["one", "two"]
        .map(crate::exchange::command::InputId::new)
        .into_iter()
        .collect::<Result<Vec<_>, _>>()?;
    for id in &selected {
        let mut operation = queued_operation(id.as_str());
        if let InputAction::Submit { message } = &mut operation.action {
            message.intent = InputIntent::Auto;
            message.config = None;
            message.attachments.clear();
        }
        queue.apply(operation)?;
    }
    let initialize = |exchange: crate::exchange::Exchange| -> Result<TimelineStream> {
        let mut stream = TimelineStream::new(exchange.session_id.clone());
        stream.initialize(vec![
            TimelineEntry::Exchange {
                id: exchange.id.clone(),
                created_at_ms: exchange.created_at_ms,
                exchange: Box::new(exchange),
                agent_by_id: Default::default(),
            },
            TimelineEntry::Status {
                id: "session:status".into(),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        Ok(stream)
    };
    let mut stale = initialize(
        store
            .load_exchange("original")?
            .context("parked exchange")?,
    )?;
    let prior_revision = stale.revision();
    if store.uses_event_history() {
        let id = crate::exchange::command::InputId::new("stale-marker")?;
        let mut operation = automatic_operation(id.as_str(), None);
        if let InputAction::Submit { message } = &mut operation.action {
            message.config = None;
        }
        queue.apply(operation)?;
        queue.transfer_restart_steering("prior-interrupt", &mut exchange, &[id])?;
    } else {
        exchange.append_input(
            crate::exchange::InputIntent::user_text("committed while projection was stale".into()),
            "committed while projection was stale".into(),
            32,
        )?;
        store.save_exchange(&exchange)?;
    }

    let commit = |exchange: &mut crate::exchange::Exchange| -> Result<_> {
        if !store.parked_steering_predecessor_matches(exchange)? {
            return Ok(None);
        }
        let update = queue.transfer_restart_steering("interrupt", exchange, &selected)?;
        Ok(Some((update, SessionPhase::Idle)))
    };
    assert!(
        stale
            .commit_parked_steering(&scope, false, commit)?
            .is_none()
    );
    assert_eq!(stale.revision(), prior_revision);
    assert_eq!(queue.snapshot()?.messages.len(), selected.len());

    let mut current = initialize(
        store
            .load_exchange("original")?
            .context("current exchange")?,
    )?;
    let original = current
        .projected_exchange(0, "original")
        .context("retained parked exchange")?;
    let retained_prompt = original.prompt.as_ptr();
    let (update, patch) = current
        .commit_parked_steering(&scope, false, commit)?
        .context("compatible parked adoption")?;
    assert_eq!(update.removed, ["one", "two"]);
    let [TimelineOperation::Replace { index: 0, entry }] = patch.operation.as_slice() else {
        anyhow::bail!("adoption should replace just its original root slot");
    };
    assert_eq!(entry.adopted_inputs, ["one", "two"]);
    assert!(serde_json::to_value(entry)?.get("adopted_inputs").is_none());
    let retained = current
        .projected_exchange(0, "original")
        .context("updated parked exchange")?;
    assert_eq!(retained.prompt.as_ptr(), retained_prompt);
    let reopened = store
        .load_exchange("original")?
        .context("reopened adopted exchange")?;
    assert_eq!(
        crate::codec::to_value(retained)?,
        crate::codec::to_value(&reopened)?
    );
    Ok(())
}

/// Reopening the queue after adoption must not make the steer independently deliverable.
#[test]
fn restart_steering_transfer_survives_reopen() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = fixture_session(root.path(), "session")?;
    let indexed = store.uses_event_history();
    let mut exchange = parked_fixture_exchange(&mut store, "original", false)?;
    let submissions = submission_store(root.path())?;
    let open =
        || SessionInputQueue::open(root.path(), "session", &submissions, &Default::default());
    let queue = open()?;
    for id in ["before", "clarification", "between", "follow-up", "after"] {
        let mut operation = queued_operation(id);
        if let InputAction::Submit { message } = &mut operation.action {
            message.intent = InputIntent::Auto;
            message.config = None;
            message.attachments.clear();
        }
        queue.apply(operation)?;
    }
    let original_queue = serde_json::to_value(queue.snapshot()?)?;
    let original_exchange = crate::codec::to_value(&exchange)?;
    let original_prompt = exchange.prompt.as_ptr();
    let selected = [
        crate::exchange::command::InputId::new("follow-up")?,
        crate::exchange::command::InputId::new("clarification")?,
    ];
    let database = crate::storage::test::raw_connection(root.path())?;
    let queue_payload = if indexed {
        database.execute("UPDATE prompt SET intent='queue' WHERE id='follow-up'", [])?;
        None
    } else {
        let payload: String = database.query_row(
            "SELECT payload FROM input_session WHERE session_id='session'",
            [],
            |row| row.get(0),
        )?;
        let position = queue
            .snapshot()?
            .messages
            .iter()
            .position(|message| message.id == "follow-up")
            .context("queued follow-up")?;
        database.execute(
            "UPDATE input_session SET payload=json_set(payload,?1,'conflicting original') WHERE session_id='session'",
            [format!("$.messages[{position}].text")],
        )?;
        Some(payload)
    };
    let error = queue
        .transfer_restart_steering("interrupt", &mut exchange, &selected)
        .err()
        .context("a changed selected row should fail even at the same queue revision")?;
    assert!(format!("{error:#}").contains("steering queue changed before transfer"));
    assert_eq!(serde_json::to_value(queue.snapshot()?)?, original_queue);
    assert_eq!(crate::codec::to_value(&exchange)?, original_exchange);
    if let Some(payload) = queue_payload {
        database.execute(
            "UPDATE input_session SET payload=?1 WHERE session_id='session'",
            [payload],
        )?;
    } else {
        database.execute("UPDATE prompt SET intent='auto' WHERE id='follow-up'", [])?;
    }
    database.execute_batch(if indexed {
        "CREATE TRIGGER refuse_steering_transfer BEFORE INSERT ON session_event WHEN NEW.kind='steering_adopted'
         BEGIN SELECT RAISE(ABORT,'steering transfer refused'); END;
         CREATE TRIGGER forbid_exchange_rewrite BEFORE UPDATE ON exchange
         BEGIN SELECT RAISE(ABORT,'steering transferred through a full exchange write'); END;"
    } else {
        "CREATE TRIGGER refuse_steering_transfer BEFORE INSERT ON exchange_source_node
         BEGIN SELECT RAISE(ABORT,'steering transfer refused'); END;
         CREATE TRIGGER forbid_exchange_rewrite BEFORE UPDATE ON exchange_record
         BEGIN SELECT RAISE(ABORT,'steering transferred through a full exchange write'); END;"
    })?;
    let error = queue
        .transfer_restart_steering("interrupt", &mut exchange, &selected)
        .err()
        .context("steering transfer should fail at the exchange write")?;
    assert!(format!("{error:#}").contains("steering transfer refused"));
    assert_eq!(serde_json::to_value(queue.snapshot()?)?, original_queue);
    assert_eq!(crate::codec::to_value(&exchange)?, original_exchange);
    assert!(exchange.input_node("clarification").is_none());
    assert!(exchange.input_nodes().next().is_none());
    database.execute_batch("DROP TRIGGER refuse_steering_transfer;")?;
    queue.transfer_restart_steering("interrupt", &mut exchange, &selected)?;
    assert_eq!(exchange.prompt.as_ptr(), original_prompt);
    drop(queue);
    let recovered = open()?.snapshot()?;
    assert_eq!(
        recovered
            .messages
            .iter()
            .map(|message| message.id.as_str())
            .collect::<Vec<_>>(),
        ["before", "between", "after"],
    );
    let saved = store
        .load_exchange("original")?
        .context("missing interrupted exchange")?;
    assert!(saved.is_parked());
    assert_eq!(
        saved
            .input_nodes()
            .map(|input| (input.id.as_str(), input.submission_id.is_none()))
            .collect::<Vec<_>>(),
        [("follow-up", true), ("clarification", true)]
    );
    Ok(())
}

#[test]
fn resumed_task_continuation_passes_a_parked_composer_input() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    queue.apply(queued_operation("older-draft"))?;
    queue.suspend(true, Some("stop"))?;

    let id = crate::task::TaskInputId::fresh();
    let task = crate::task::Task::goal("Fixture task".into(), Default::default(), 1);
    admit_legacy_task_input(
        &queue,
        InputDraft {
            id: id.as_str().into(),
            text: "Verify the plan".into(),
            purpose: InputPurpose::TaskContinuation {
                revision: task.revision.clone(),
                id: id.clone(),
                completed_turn_id: crate::task::TaskTurnId {
                    exchange_ordinal: 1,
                    turn_ordinal: 1,
                },
                reason: "Checks passed".into(),
            },
            attachments: Vec::new(),
            config: None,
            intent: InputIntent::Auto,
        },
    )?;
    let questions = crate::question::QuestionController::open(root.path(), "session")?;
    let snapshot = queue.snapshot()?;
    let crate::exchange::PendingInput::Ready(selected) = crate::exchange::select_pending_input(
        snapshot,
        &questions,
        crate::exchange::InputQueuePolicy::Ordered,
    )?
    else {
        anyhow::bail!("the task continuation was held behind the composer draft");
    };
    let (message, _) = selected.into_parts();
    assert_eq!(message.id, id.as_str());
    assert!(
        queue
            .claim(&message.id, message.revision, InputRoute::Turn)?
            .is_some()
    );
    let snapshot = queue.snapshot()?;
    assert!(snapshot.suspended);
    assert!(snapshot.messages.iter().any(|message| {
        message.id == "older-draft" && message.delivery() == InputDelivery::Queued
    }));
    Ok(())
}

fn admit_legacy_task_input(queue: &SessionInputQueue, draft: InputDraft) -> Result<()> {
    queue.apply(InputOperation {
        id: format!("legacy-task:{}", draft.id),
        control_revision: 0,
        after_control: None,
        action: InputAction::Submit {
            message: Box::new(InputMessage::queued(draft)),
        },
    })?;
    Ok(())
}

/// A Stop removes a task input whose send the provider had not accepted.
///
/// The Stop pauses the task and its resume schedules a new input. The stopped input used to
/// settle as delivery unknown, where it blocked that new input, so `/goal resume` failed with
/// "initial task input could not be prepared for dispatch" after Antigravity was stopped
/// during a goal turn's start.
#[test]
fn stop_removes_a_task_input_the_provider_had_not_accepted() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    let id = crate::task::TaskInputId::fresh();
    let task = crate::task::Task::goal("Fixture task".into(), Default::default(), 1);
    admit_legacy_task_input(
        &queue,
        InputDraft {
            id: id.as_str().into(),
            text: "Goal started".into(),
            purpose: InputPurpose::TaskEntry {
                revision: task.revision.clone(),
                id: id.clone(),
                start: None,
            },
            attachments: Vec::new(),
            config: None,
            intent: InputIntent::Auto,
        },
    )?;
    let message = claim_queued(&queue, id.as_str())?;
    let mut request = fixture_request();
    request.input = crate::provider::ProviderInput::from_message(&message);
    let submission = submissions.prepare_input_request(
        &request,
        forge_providers::registry::default_id(),
        crate::provider::submission::SubmissionOrigin::QueuedInput(
            crate::exchange::command::InputId::new(id.as_str())?,
        ),
    )?;
    queue.delivery(
        id.as_str(),
        Some(InputDelivery::Delivering),
        Some(submission.id().into()),
        None,
    )?;
    request_fixture_turn(root.path(), "session", &message, &submission)?;
    submission.sending(None)?;
    let update = queue.suspend_for_stop("stop", None, None)?;
    assert_eq!(update.removed, vec![id.as_str().to_owned()]);
    assert!(queue.snapshot()?.messages.is_empty());
    assert!(submission.record()?.retired_for_stop());
    Ok(())
}

/// A Stop returns a claimed prompt to the queue when its receipt was retired unsent.
///
/// The Stop first retires the foreground's prepared receipt for restoration and then retracts
/// the queue entry. When that retraction declines, the entry stays `Delivering` beside a
/// `Cancelled` receipt whose intent names neither a resend nor a queue return. The Stop once
/// kept such an entry in the cancelled exchange, although no provider ever received it, so a
/// queued prompt stopped a moment after it started was shown as sent and never ran.
#[test]
fn stop_requeues_a_claimed_prompt_whose_receipt_was_retired_unsent() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    queue.apply(queued_operation("unsent"))?;
    let message = claim_queued(&queue, "unsent")?;
    let mut request = fixture_request();
    request.input = crate::provider::ProviderInput::from_message(&message);
    let submission = submissions.prepare_input_request(
        &request,
        forge_providers::registry::default_id(),
        crate::provider::submission::SubmissionOrigin::QueuedInput(
            crate::exchange::command::InputId::new("unsent")?,
        ),
    )?;
    queue.delivery(
        "unsent",
        Some(InputDelivery::Delivering),
        Some(submission.id().into()),
        None,
    )?;
    let attempt = submission.record()?.attempt_id;
    submission.retire_prepared_for_restoration(&attempt)?;
    queue.suspend_for_stop("stop", None, None)?;
    let stopped = queue.snapshot()?;
    assert!(stopped.suspended);
    assert_eq!(stopped.messages.len(), 1);
    assert_eq!(stopped.messages[0].delivery(), InputDelivery::Queued);
    Ok(())
}

/// A terminating Stop queues a resend for an input whose acceptance is unproven.
///
/// The receipt says `Accepted` from the moment the adapter hands the input over. Ending the
/// provider process before the provider began the turn lost that input, while the cancelled
/// exchange still showed it as sent.
#[test]
fn stop_queues_a_resend_for_an_accepted_input_the_provider_never_started() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    queue.apply(queued_operation("unproven"))?;
    let message = claim_queued(&queue, "unproven")?;
    let mut request = fixture_request();
    request.input = crate::provider::ProviderInput::from_message(&message);
    let submission = submissions.prepare_input_request(
        &request,
        forge_providers::registry::default_id(),
        crate::provider::submission::SubmissionOrigin::QueuedInput(
            crate::exchange::command::InputId::new("unproven")?,
        ),
    )?;
    queue.delivery(
        "unproven",
        Some(InputDelivery::Delivering),
        Some(submission.id().into()),
        None,
    )?;
    request_fixture_turn(root.path(), "session", &message, &submission)?;
    submission.sending(None)?;
    submission.accepted(None)?;
    // Without the unproven mark the accepted input stays in its exchange.
    queue.suspend_for_stop("stop-1", None, None)?;
    assert_eq!(queue.snapshot()?.messages[0].id, "unproven");
    queue.suspend_for_stop("stop-2", Some("unproven"), None)?;
    let stopped = queue.snapshot()?;
    assert_eq!(stopped.messages.len(), 1);
    assert_eq!(
        stopped.messages[0].id,
        format!("resend:{}", submission.id())
    );
    assert_eq!(stopped.messages[0].delivery(), InputDelivery::Queued);
    Ok(())
}

/// An acknowledgment that follows a Stop withdraws the copy the Stop queued for resend.
///
/// A Stop interrupts the provider and keeps it, so a send the Stop met in flight can still be
/// acknowledged. Refusing that acknowledgment failed the provider's turn start, and keeping
/// the copy delivered the prompt a second time on resume.
#[test]
fn an_acknowledgment_after_stop_withdraws_the_queued_resend() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let open =
        || SessionInputQueue::open(root.path(), "session", &submissions, &Default::default());
    let queue = open()?;
    for id in ["in-flight", "next"] {
        queue.apply(queued_operation(id))?;
    }
    let message = claim_queued(&queue, "in-flight")?;
    let mut request = fixture_request();
    request.input = crate::provider::ProviderInput::from_message(&message);
    let submission = submissions.prepare_input_request(
        &request,
        forge_providers::registry::default_id(),
        crate::provider::submission::SubmissionOrigin::QueuedInput(
            crate::exchange::command::InputId::new("in-flight")?,
        ),
    )?;
    queue.delivery(
        "in-flight",
        Some(InputDelivery::Delivering),
        Some(submission.id().into()),
        None,
    )?;
    request_fixture_turn(root.path(), "session", &message, &submission)?;
    submission.sending(None)?;
    let stopped = queue.suspend_for_stop("stop-1", None, Some(submission.receipt_id()))?;
    let resend_id = format!("resend:{}", submission.id());
    assert_eq!(queue.snapshot()?.messages[0].id, resend_id);
    // The Stop publishes the copy as unsettled, which keeps the editor from drawing it.
    let published = serde_json::to_value(&stopped)?;
    assert_eq!(
        published["snapshot"]["messages"][0]["resend_unsettled"],
        true
    );

    submission.accepted(None)?;
    let record = submission.record()?;
    assert!(matches!(
        record.delivery,
        crate::provider::submission::SubmissionState::Accepted { .. }
    ));
    assert!(record.retired_for_stop());
    let update = queue
        .settle_stop_resend(Some(submission.receipt_id()))?
        .context("the acknowledged resend was not withdrawn")?;
    assert_eq!(update.removed, [resend_id]);
    assert!(
        queue
            .settle_stop_resend(Some(submission.receipt_id()))?
            .is_none()
    );
    drop(queue);

    let recovered = open()?.snapshot()?;
    assert!(recovered.suspended);
    assert_eq!(
        recovered
            .messages
            .iter()
            .map(|message| message.id.as_str())
            .collect::<Vec<_>>(),
        ["next"]
    );
    Ok(())
}

/// A resend copy stays unsettled until its Stop is collected, and then reads as final.
///
/// The interrupt can settle without an acknowledgment of the stopped send, and the host can
/// exit before the Stop is collected. Either way nothing acknowledges the send any more, so
/// the copy keeps its place and loses the mark that hides it from the editor. A mark that
/// stayed would leave a queued prompt the user cannot see.
#[test]
fn an_unacknowledged_stop_settles_its_resend_copy() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let open =
        || SessionInputQueue::open(root.path(), "session", &submissions, &Default::default());
    let queue = open()?;
    queue.apply(queued_operation("in-flight"))?;
    let message = claim_queued(&queue, "in-flight")?;
    let mut request = fixture_request();
    request.input = crate::provider::ProviderInput::from_message(&message);
    let submission = submissions.prepare_input_request(
        &request,
        forge_providers::registry::default_id(),
        crate::provider::submission::SubmissionOrigin::QueuedInput(
            crate::exchange::command::InputId::new("in-flight")?,
        ),
    )?;
    queue.delivery(
        "in-flight",
        Some(InputDelivery::Delivering),
        Some(submission.id().into()),
        None,
    )?;
    request_fixture_turn(root.path(), "session", &message, &submission)?;
    submission.sending(None)?;
    queue.suspend_for_stop("stop-1", None, Some(submission.receipt_id()))?;
    let unsettled = |queue: &SessionInputQueue| -> Result<serde_json::Value> {
        Ok(serde_json::to_value(&queue.snapshot()?.messages[0])?["resend_unsettled"].clone())
    };
    assert_eq!(unsettled(&queue)?, true);
    drop(queue);

    // A host that exits before the Stop is collected restores the copy as final.
    let queue = open()?;
    let resend_id = format!("resend:{}", submission.id());
    assert_eq!(queue.snapshot()?.messages[0].id, resend_id);
    assert!(unsettled(&queue)?.is_null());

    // A second Stop of the same receipt has nothing left in flight to mark.
    queue.suspend_for_stop("stop-2", None, Some(submission.receipt_id()))?;
    assert!(unsettled(&queue)?.is_null());
    assert!(queue.settle_stop_resend(None)?.is_none());
    drop(queue);

    // A collected Stop without an acknowledgment publishes the copy as final.
    let other = tempfile::tempdir()?;
    let submissions = submission_store(other.path())?;
    let queue =
        SessionInputQueue::open(other.path(), "session", &submissions, &Default::default())?;
    queue.apply(queued_operation("in-flight"))?;
    let message = claim_queued(&queue, "in-flight")?;
    let mut request = fixture_request();
    request.input = crate::provider::ProviderInput::from_message(&message);
    let submission = submissions.prepare_input_request(
        &request,
        forge_providers::registry::default_id(),
        crate::provider::submission::SubmissionOrigin::QueuedInput(
            crate::exchange::command::InputId::new("in-flight")?,
        ),
    )?;
    queue.delivery(
        "in-flight",
        Some(InputDelivery::Delivering),
        Some(submission.id().into()),
        None,
    )?;
    request_fixture_turn(other.path(), "session", &message, &submission)?;
    submission.sending(None)?;
    queue.suspend_for_stop("stop-1", None, Some(submission.receipt_id()))?;
    let update = queue
        .settle_stop_resend(None)?
        .context("the unacknowledged resend was not settled")?;
    assert!(update.removed.is_empty());
    assert_eq!(update.upsert.len(), 1);
    assert!(serde_json::to_value(&update.upsert[0])?["resend_unsettled"].is_null());
    assert!(unsettled(&queue)?.is_null());
    assert_eq!(
        queue.snapshot()?.messages[0].delivery(),
        InputDelivery::Queued
    );
    Ok(())
}

/// A crash after receipt retirement recovers a single resend in the original queue position.
#[test]
fn stop_recovers_the_resend_from_a_retired_receipt() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let open =
        || SessionInputQueue::open(root.path(), "session", &submissions, &Default::default());
    let queue = open()?;
    queue.apply(attached_operation(root.path(), "uncertain")?)?;
    for id in ["next", "last"] {
        queue.apply(queued_operation(id))?;
    }
    let message = claim_queued(&queue, "uncertain")?;
    let mut request = fixture_request();
    request.input = crate::provider::ProviderInput::from_message(&message);
    let submission = submissions.prepare_input_request(
        &request,
        forge_providers::registry::default_id(),
        crate::provider::submission::SubmissionOrigin::QueuedInput(
            crate::exchange::command::InputId::new("uncertain")?,
        ),
    )?;
    queue.delivery(
        "uncertain",
        Some(InputDelivery::Delivering),
        Some(submission.id().into()),
        None,
    )?;
    request_fixture_turn(root.path(), "session", &message, &submission)?;
    submission.sending(None)?;
    assert!(submission.retire_for_stop()?.resends_after_stop());
    drop(queue);

    let resend_id = format!("resend:{}", submission.id());
    for _ in 0..2 {
        let recovered = open()?.snapshot()?;
        assert!(recovered.suspended);
        assert_eq!(
            recovered
                .messages
                .iter()
                .map(|message| message.id.as_str())
                .collect::<Vec<_>>(),
            [resend_id.as_str(), "next", "last"]
        );
        let resend = &recovered.messages[0];
        assert_eq!(resend.delivery(), InputDelivery::Queued);
        assert_eq!(resend.text, message.text);
        assert_eq!(resend.attachments, message.attachments);
        assert_eq!(resend.config, message.config);
        assert_eq!(serde_json::to_value(resend)?["resend_of"], submission.id());
    }
    Ok(())
}

/// Create the submission of an automatic prompt, as the composer's send key makes it.
///
/// `after_control` names the Stop the prompt follows, which lets it resume the queue that Stop
/// paused.
fn automatic_operation(id: &str, after_control: Option<&str>) -> InputOperation {
    let mut operation = queued_operation(id);
    operation.after_control = after_control.map(str::to_owned);
    let InputAction::Submit { message } = &mut operation.action else {
        unreachable!("queued operations submit")
    };
    message.intent = InputIntent::Auto;
    operation
}

/// Claim the queued message `id` for a turn and journal its send as in flight, which a Stop
/// cannot prove unsent.
fn send_in_flight(
    root: &std::path::Path,
    queue: &SessionInputQueue,
    submissions: &Arc<SubmissionStore>,
    id: &str,
) -> Result<Arc<crate::provider::submission::Submission>> {
    let message = claim_queued(queue, id)?;
    let mut request = fixture_request();
    request.input = crate::provider::ProviderInput::from_message(&message);
    let submission = submissions.prepare_input_request(
        &request,
        forge_providers::registry::default_id(),
        crate::provider::submission::SubmissionOrigin::QueuedInput(
            crate::exchange::command::InputId::new(id)?,
        ),
    )?;
    queue.delivery(
        id,
        Some(InputDelivery::Delivering),
        Some(submission.id().into()),
        None,
    )?;
    request_fixture_turn(root, "session", &message, &submission)?;
    submission.sending(None)?;
    Ok(submission)
}

/// List the queue's message texts in delivery order; a resend copy keeps its prompt's text.
fn queued_texts(queue: &SessionInputQueue) -> Result<Vec<String>> {
    Ok(queue
        .snapshot()?
        .messages
        .into_iter()
        .map(|message| message.text)
        .collect())
}

/// Prompts that successive Stops return wait in the order they were submitted, ahead of an
/// explicitly queued follow-up, although each ran ahead of the queue as a new prompt.
#[test]
fn successive_stops_keep_returned_prompts_in_submission_order() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;

    queue.apply(automatic_operation("first", None))?;
    send_in_flight(root.path(), &queue, &submissions, "first")?;
    queue.suspend_for_stop("stop-1", None, None)?;
    queue.apply(queued_operation("follow-up"))?;
    assert_eq!(queued_texts(&queue)?, ["draft first", "draft follow-up"]);

    // The next prompt resumes the paused queue and runs first, ahead of the first prompt's copy.
    queue.apply(automatic_operation("second", Some("stop-1")))?;
    send_in_flight(root.path(), &queue, &submissions, "second")?;
    // A steer sent while it runs is still unclaimed when the user stops again.
    queue.apply(automatic_operation("steer", Some("stop-1")))?;
    assert_eq!(
        queued_texts(&queue)?,
        [
            "draft second",
            "draft steer",
            "draft first",
            "draft follow-up"
        ]
    );
    queue.suspend_for_stop("stop-2", None, None)?;
    let stopped = queue.snapshot()?;
    assert!(stopped.suspended);
    assert_eq!(
        queued_texts(&queue)?,
        [
            "draft first",
            "draft second",
            "draft steer",
            "draft follow-up"
        ]
    );
    assert!(
        stopped.messages[..2]
            .iter()
            .all(|message| message.id.starts_with("resend:")
                && message.delivery() == InputDelivery::Queued)
    );

    // A resend copy stopped again while it runs in queue order keeps its place.
    queue.apply(InputOperation {
        id: "resume".into(),
        control_revision: stopped.control_revision,
        after_control: None,
        action: InputAction::Resume,
    })?;
    send_in_flight(root.path(), &queue, &submissions, &stopped.messages[0].id)?;
    queue.suspend_for_stop("stop-3", None, None)?;
    assert_eq!(
        queued_texts(&queue)?,
        [
            "draft first",
            "draft second",
            "draft steer",
            "draft follow-up"
        ]
    );
    Ok(())
}

/// A queue entry stopped before the provider takes it keeps its place among the entries behind it.
///
/// The Stop retracts the entry's unsent send and keeps its content as a failed copy. Appended at
/// the back, the copy of a resend at the head of the queue moved behind the follow-ups that were
/// submitted after it, so the next retry ran them first.
#[test]
fn stopped_queue_entry_keeps_its_place_when_its_send_is_retracted() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    queue.apply(automatic_operation("first", None))?;
    send_in_flight(root.path(), &queue, &submissions, "first")?;
    queue.suspend_for_stop("stop-1", None, None)?;
    queue.apply(queued_operation("second"))?;
    queue.apply(queued_operation("third"))?;
    let paused = queue.snapshot()?;
    assert!(paused.messages[0].id.starts_with("resend:"));

    queue.apply(InputOperation {
        id: "resume".into(),
        control_revision: paused.control_revision,
        after_control: None,
        action: InputAction::Resume,
    })?;
    let resend = queue
        .claim(
            &paused.messages[0].id,
            paused.messages[0].revision,
            InputRoute::Turn,
        )?
        .context("the queue refused the resend's claim")?
        .message;
    queue
        .retract(&resend.id, InputDeliveryGuard::Claimed(resend.revision))?
        .context("the Stop could not retract the unsent resend")?;
    queue.suspend_for_stop("stop-2", None, None)?;

    let stopped = queue.snapshot()?;
    assert_eq!(
        queued_texts(&queue)?,
        ["draft first", "draft second", "draft third"]
    );
    assert!(stopped.messages[0].id.starts_with("retracted:"));
    assert_eq!(stopped.messages[0].delivery(), InputDelivery::Failed);

    // An automatic prompt ran ahead of the queue, so its copy waits behind the follow-ups.
    let direct = SessionInputQueue::default();
    direct.apply(queued_operation("follow-up"))?;
    direct.apply(automatic_operation("prompt", None))?;
    let prompt = direct
        .claim("prompt", 1, InputRoute::Turn)?
        .context("the queue refused the prompt's claim")?
        .message;
    direct
        .retract("prompt", InputDeliveryGuard::Claimed(prompt.revision))?
        .context("the Stop could not retract the unsent prompt")?;
    assert_eq!(queued_texts(&direct)?, ["draft follow-up", "draft prompt"]);
    Ok(())
}

/// A crash between a Stop's receipt retirement and its queue update recovers the returned prompt
/// behind the resend copy of the earlier Stop, where the Stop itself would have placed it.
#[test]
fn recovered_stop_places_the_resend_behind_an_older_resend() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let open =
        || SessionInputQueue::open(root.path(), "session", &submissions, &Default::default());
    let queue = open()?;
    queue.apply(automatic_operation("first", None))?;
    send_in_flight(root.path(), &queue, &submissions, "first")?;
    queue.suspend_for_stop("stop-1", None, None)?;
    queue.apply(queued_operation("follow-up"))?;
    queue.apply(automatic_operation("second", Some("stop-1")))?;
    let submission = send_in_flight(root.path(), &queue, &submissions, "second")?;
    assert!(submission.retire_for_stop()?.resends_after_stop());
    drop(queue);

    for _ in 0..2 {
        let recovered = open()?;
        assert!(recovered.snapshot()?.suspended);
        assert_eq!(
            queued_texts(&recovered)?,
            ["draft first", "draft second", "draft follow-up"]
        );
    }
    Ok(())
}

/// Restore the unsent draft when the host exits between receipt retirement and queue retraction.
#[test]
fn stop_recovers_the_unsent_draft_before_the_retraction_commits() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = fixture_session(root.path(), "session")?;
    let submissions = submission_store(root.path())?;
    let exchanged = std::collections::HashSet::from(["opening".into()]);
    let open = || SessionInputQueue::open(root.path(), "session", &submissions, &exchanged);
    let queue = open()?;
    let (message, submission) = prepare_retraction(root.path(), &queue, &submissions, "opening")?;
    if store.uses_event_history() {
        let mut exchange = crate::storage::test::running_exchange("opening-exchange");
        exchange.input_message_id = Some(message.id.clone());
        exchange.prompt = message.text.clone();
        exchange.opening = crate::exchange::ExchangeOpening::user_text(message.text.clone());
        store.save_event_exchange_opening(&exchange)?;
    }
    submission.retire_prepared_for_restoration(&submission.record()?.attempt_id)?;
    drop(queue);
    let recovered = open()?.snapshot()?;
    assert!(recovered.suspended);
    assert_eq!(recovered.messages.len(), 1);
    let unsent = &recovered.messages[0];
    assert_ne!(unsent.id, "opening");
    assert_eq!(unsent.delivery(), InputDelivery::Failed);
    assert_eq!(unsent.text, message.text);
    assert_eq!(unsent.attachments, message.attachments);
    assert!(unsent.submission_id().is_none());
    assert_eq!(open()?.snapshot()?.messages[0].id, unsent.id);
    Ok(())
}

/// A recovered retraction leaves the unsent copy of a queue entry ahead of the entries behind it,
/// where the Stop itself would have left it.
#[test]
fn recovered_retraction_keeps_the_queue_entry_in_place() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let open =
        || SessionInputQueue::open(root.path(), "session", &submissions, &Default::default());
    let queue = open()?;
    let (message, submission) = prepare_retraction(root.path(), &queue, &submissions, "message")?;
    queue.apply(queued_operation("later"))?;
    submission.retire_prepared_for_restoration(&submission.record()?.attempt_id)?;
    drop(queue);

    let recovered = open()?;
    assert_eq!(
        queued_texts(&recovered)?,
        [message.text.as_str(), "draft later"]
    );
    let unsent = &recovered.snapshot()?.messages[0];
    assert!(unsent.id.starts_with("retracted:"));
    assert_eq!(unsent.delivery(), InputDelivery::Failed);
    Ok(())
}

/// Capture the committed preparation cut without asking a native provider to dispatch.
fn prepare_retraction(
    root: &std::path::Path,
    queue: &SessionInputQueue,
    submissions: &Arc<SubmissionStore>,
    id: &str,
) -> Result<(InputMessage, Arc<crate::provider::submission::Submission>)> {
    queue.apply(attached_operation(root, id)?)?;
    let message = claim_queued(queue, id)?;
    let mut request = fixture_request();
    request.input = crate::provider::ProviderInput::from_message(&message);
    let submission = submissions.prepare_input_request(
        &request,
        forge_providers::registry::default_id(),
        crate::provider::submission::SubmissionOrigin::QueuedInput(
            crate::exchange::command::InputId::new(id)?,
        ),
    )?;
    queue.delivery(
        id,
        Some(InputDelivery::Delivering),
        Some(submission.id().into()),
        None,
    )?;
    Ok((message, submission))
}

/// Commit internal evidence independently of user publication and retain its receipt after delivery.
#[test]
fn check_inbox_commits_without_user_publication_and_preserves_receipt() -> Result<()> {
    let root = tempfile::tempdir()?;
    let indexed = prepare_check_inbox(root.path())?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open_channel(
        root.path(),
        "session",
        &submissions,
        InputChannel::CheckResults,
    )?;
    let mut operation = queued_operation("check");
    if let InputAction::Submit { message } = &mut operation.action {
        message.purpose = InputPurpose::CheckResult {
            exchange_id: "exchange".into(),
            run_id: "run".into(),
        };
        message.config = None;
        message.attachments.clear();
        let result = serde_json::from_value(serde_json::json!({
            "run_id":"run","exchange_id":"exchange","state":"passed","complete":true,"checks":[]
        }))?;
        **message = message
            .as_ref()
            .clone()
            .with_turn(forge_provider_api::forge::TurnInput::new(
                forge_provider_api::forge::TurnKind::CheckResult { result },
            ));
    }
    if !indexed {
        crate::storage::test::raw_connection(root.path())?.execute_batch(
            "CREATE TRIGGER reject_check_publication BEFORE INSERT ON owner_publication BEGIN SELECT RAISE(ABORT,'publication unavailable'); END;"
        )?;
    }
    assert!(queue.apply(operation.clone())?.error.is_none());
    queue.apply(operation.clone())?;
    queue.apply(operation)?;
    let publications =
        crate::exchange::publication::SessionPublications::open(root.path(), "session")?;
    let limit = std::num::NonZeroU16::new(10).unwrap();
    assert!(publications.snapshot(None, limit)?.high_water().is_none());
    let user = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    assert!(user.snapshot()?.messages.is_empty());
    assert_eq!(queue.check_result_receipts()?.len(), 1);
    let revision = queue.snapshot()?.messages[0].revision;
    let rejected = queue.apply(InputOperation {
        id: "remove-check".into(),
        control_revision: 0,
        after_control: None,
        action: InputAction::Remove {
            id: "check".into(),
            revision,
        },
    })?;
    assert_eq!(rejected.error_code, Some(InputRejection::WrongChannel));
    let claimed = queue
        .claim("check", revision, InputRoute::Turn)?
        .context("claim internal result")?
        .message;
    queue.delivery_if_current(
        "check",
        InputDeliveryGuard::Claimed(claimed.revision),
        None,
        None,
        None,
    )?;
    assert_eq!(queue.check_result_receipts()?.len(), 1);
    assert!(publications.snapshot(None, limit)?.high_water().is_none());
    assert!(user.snapshot()?.messages.is_empty());
    Ok(())
}

/// Recover an unclaimed provider handoff without changing the result identity.
#[test]
fn check_inbox_recovers_unsubmitted_delivery() -> Result<()> {
    check_inbox_restart_case(DispatchCut::NoSubmission)
}

/// Retry only the prepared delivery whose journal proves no native send occurred.
#[test]
fn check_inbox_recovers_prepared_delivery() -> Result<()> {
    check_inbox_restart_case(DispatchCut::Prepared)
}

/// Keep a potentially sent result fenced instead of replaying it after restart.
#[test]
fn check_inbox_retains_uncertain_delivery() -> Result<()> {
    check_inbox_restart_case(DispatchCut::Sending)
}

/// Remove already accepted delivery while retaining its deduplication receipt.
#[test]
fn check_inbox_retires_accepted_delivery() -> Result<()> {
    check_inbox_restart_case(DispatchCut::Accepted)
}

/// Recover a cancelled preparation whose native send never started.
#[test]
fn check_inbox_recovers_cancelled_preparation() -> Result<()> {
    check_inbox_restart_case(DispatchCut::Cancelled)
}

/// Reopen ordinary production state at one explicit provider-delivery boundary.
fn check_inbox_restart_case(boundary: DispatchCut) -> Result<()> {
    let root = tempfile::tempdir()?;
    prepare_check_inbox(root.path())?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open_channel(
        root.path(),
        "session",
        &submissions,
        InputChannel::CheckResults,
    )?;
    let result = serde_json::from_value(serde_json::json!({
        "run_id":"run","exchange_id":"exchange","state":"passed","complete":true,"checks":[]
    }))?;
    let turn = forge_provider_api::forge::TurnInput::new(
        forge_provider_api::forge::TurnKind::CheckResult { result },
    );
    let message = InputMessage::queued(InputDraft {
        id: "result".into(),
        text: turn.label(),
        purpose: InputPurpose::CheckResult {
            exchange_id: "exchange".into(),
            run_id: "run".into(),
        },
        attachments: Vec::new(),
        config: None,
        intent: InputIntent::Auto,
    })
    .with_turn(turn);
    let operation = InputOperation {
        id: "result".into(),
        control_revision: 0,
        after_control: None,
        action: InputAction::Submit {
            message: Box::new(message.clone()),
        },
    };
    assert!(queue.apply(operation.clone())?.error.is_none());
    let revision = queue.snapshot()?.messages[0].revision;
    queue
        .claim("result", revision, InputRoute::Turn)?
        .context("claim result")?;
    if !matches!(boundary, DispatchCut::NoSubmission) {
        let mut request = fixture_request();
        request.input = crate::provider::ProviderInput::from_message(&message);
        let submission = submissions.prepare_input_request(
            &request,
            forge_providers::registry::default_id(),
            crate::provider::submission::SubmissionOrigin::QueuedInput(
                crate::exchange::command::InputId::new("result")?,
            ),
        )?;
        match boundary {
            DispatchCut::Sending => submission.sending(None)?,
            DispatchCut::Accepted => {
                submission.sending(None)?;
                submission.accepted(None)?;
            }
            DispatchCut::Cancelled => submission.cancel()?,
            DispatchCut::Prepared | DispatchCut::NoSubmission => {}
        }
        queue.delivery(
            "result",
            Some(InputDelivery::Delivering),
            Some(submission.id().into()),
            None,
        )?;
    }
    drop(queue);
    let recovered = SessionInputQueue::open_channel(
        root.path(),
        "session",
        &submissions,
        InputChannel::CheckResults,
    )?;
    let snapshot = recovered.snapshot()?;
    assert!(!snapshot.suspended);
    assert_eq!(recovered.check_result_receipts()?.len(), 1);
    assert!(recovered.apply(operation.clone())?.error.is_none());
    assert_eq!(
        recovered.snapshot()?.messages.len(),
        snapshot.messages.len()
    );
    let mut conflicting = operation;
    if let InputAction::Submit { message } = &mut conflicting.action {
        message.text.push_str(" different evidence");
    }
    assert!(recovered.apply(conflicting).is_err());
    match boundary {
        DispatchCut::Accepted => assert!(snapshot.messages.is_empty()),
        DispatchCut::Sending => {
            assert_eq!(snapshot.messages[0].delivery(), InputDelivery::Unknown);
            assert!(
                recovered
                    .claim("result", snapshot.messages[0].revision, InputRoute::Turn)?
                    .is_none()
            );
        }
        DispatchCut::NoSubmission | DispatchCut::Prepared | DispatchCut::Cancelled => {
            assert_eq!(snapshot.messages[0].delivery(), InputDelivery::Queued);
            assert!(snapshot.messages[0].submission_id().is_none());
            assert!(
                recovered
                    .claim("result", snapshot.messages[0].revision, InputRoute::Turn)?
                    .is_some()
            );
        }
    }
    Ok(())
}

/// Admit the check inbox's session and originating exchange through the active backend.
fn prepare_check_inbox(root: &std::path::Path) -> Result<bool> {
    use crate::session::SessionStore;

    let mut store = crate::storage::SqliteStore::open(root)?;
    store.save_session(&crate::storage::test::session("session", "."))?;
    let indexed = store.uses_event_history();
    if indexed {
        store.save_event_exchange_opening(&crate::storage::test::running_exchange("exchange"))?;
    }
    Ok(indexed)
}

/// Preserve drafts and receipts while releasing edit locks owned by a dead editor.
#[test]
fn accepted_queue_reopens_suspended_with_order_and_idempotency() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    let first = attached_operation(root.path(), "first")?;
    queue.apply(first.clone())?;
    queue.apply(queued_operation("second"))?;
    queue.apply(InputOperation {
        id: "reserve".into(),
        control_revision: 0,
        after_control: None,
        action: InputAction::Reserve {
            id: "first".into(),
            revision: queued_revision(&queue, "first")?,
            reservation: "editor".into(),
        },
    })?;
    let before = queue.snapshot()?;
    drop(queue);
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    let restored = queue.snapshot()?;
    assert!(restored.suspended);
    assert_eq!(restored.messages[0].text, before.messages[0].text);
    assert_eq!(
        restored.messages[0].attachments,
        before.messages[0].attachments
    );
    assert_eq!(restored.messages[0].config, before.messages[0].config);
    assert!(restored.messages[0].reservation().is_none());
    let indexed = fixture_session(root.path(), "session")?.uses_event_history();
    if indexed {
        assert_ne!(restored.messages[0].revision, before.messages[0].revision);
    } else {
        assert_eq!(
            restored.messages[0].revision,
            before.messages[0].revision + 1
        );
    }
    assert_eq!(restored.messages[1].id, "second");
    assert!(queue.apply(first.clone())?.error.is_none());
    assert_eq!(queue.snapshot()?.messages.len(), 2);
    let mut duplicate = first;
    duplicate.id = "different-operation".into();
    if indexed {
        assert!(queue.apply(duplicate.clone())?.error.is_none());
        duplicate.id = "conflicting-operation".into();
        if let InputAction::Submit { message } = &mut duplicate.action {
            message
                .text
                .push_str(" conflicts with the committed prompt");
        }
        let error = queue
            .apply(duplicate)
            .expect_err("a prompt id names one authored draft");
        assert!(matches!(
            error.downcast_ref(),
            Some(InputRejection::AlreadySubmitted)
        ));
    } else {
        assert!(queue.apply(duplicate)?.error.is_some());
    }
    assert_eq!(queue.snapshot()?.messages.len(), 2);
    assert!(
        queue
            .claim(
                "second",
                queued_revision(&queue, "second")?,
                InputRoute::Turn
            )?
            .is_none()
    );
    Ok(())
}

/// Build the provider request journaled for the queued fixture message.
fn fixture_request() -> crate::provider::ProviderRequest {
    crate::provider::ProviderRequest {
        dispatch: forge_provider_api::submission::DispatchTracker::default(),
        execution_owner: None,
        harness_session_id: "session".into(),
        workspace: "workspace".into(),
        input: crate::provider::ProviderInput::from_user_text("draft message"),
        mode: crate::provider::PromptMode::Chat,
        model: "fixture".into(),
        effort: "low".into(),
        context_window: None,
        service_tier: Default::default(),
        access: Default::default(),
        approval_mode: crate::session::ApprovalMode::Ask,
        provider_session_id: None,
        submission: None,
        acknowledged_child_reports: Vec::new(),
        recovered_input: Default::default(),
        control_context: None,
        child_agent: None,
    }
}

/// Prepare the provider receipt for this exact session and claimed input.
fn prepare_fixture_submission(
    queue: &SessionInputQueue,
    submissions: &Arc<SubmissionStore>,
    session: &str,
    message: &InputMessage,
) -> Result<Arc<crate::provider::submission::Submission>> {
    let mut request = fixture_request();
    request.harness_session_id = session.into();
    request.input = crate::provider::ProviderInput::from_message(message);
    let submission = submissions.prepare_input_request(
        &request,
        forge_providers::registry::default_id(),
        crate::provider::submission::SubmissionOrigin::QueuedInput(
            crate::exchange::command::InputId::new(&message.id)?,
        ),
    )?;
    queue.delivery(
        &message.id,
        Some(InputDelivery::Delivering),
        Some(submission.id().into()),
        None,
    )?;
    Ok(submission)
}

fn claim_with_submission(
    queue: &SessionInputQueue,
    submissions: &Arc<SubmissionStore>,
) -> Result<(InputMessage, Arc<crate::provider::submission::Submission>)> {
    queue.apply(queued_operation("message"))?;
    let message = claim_queued(queue, "message")?;
    let submission = prepare_fixture_submission(queue, submissions, "session", &message)?;
    Ok((message, submission))
}

/// A prompt that failed before dispatch keeps blocking follow-ups after the host restarts.
///
/// Settlement retires the unsent record to Cancelled while the queue shows the entry Failed;
/// reopening must not read that retirement as a user retraction and drop the entry.
#[test]
fn failed_prompt_survives_restart_and_blocks_follow_ups() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    let (_, submission) = claim_with_submission(&queue, &submissions)?;
    submission.cancel()?;
    queue.delivery(
        "message",
        Some(InputDelivery::Failed),
        None,
        Some("Provider did not confirm message acceptance".into()),
    )?;
    queue.apply(queued_operation("follow-up"))?;
    drop(queue);
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    let restored = queue.snapshot()?;
    assert_eq!(restored.messages[0].id, "message");
    assert_eq!(restored.messages[0].delivery(), InputDelivery::Failed);
    assert_eq!(
        restored.messages[0].error(),
        Some("Provider did not confirm message acceptance")
    );
    queue.apply(InputOperation {
        id: "resume".into(),
        control_revision: restored.control_revision,
        after_control: None,
        action: InputAction::Resume,
    })?;
    let follow_up = &restored.messages[1];
    assert!(
        queue
            .claim(&follow_up.id, follow_up.revision, InputRoute::Turn)?
            .is_none(),
        "a follow-up drained past the failed prompt"
    );
    Ok(())
}

/// A prompt interrupted before dispatch whose exchange the transcript already shows settles
/// there at restore: it leaves the queue, cannot be retried, and does not pause later input.
#[test]
fn interrupted_prompt_with_exchange_settles_at_restore() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    let (message, submission) = claim_with_submission(&queue, &submissions)?;
    request_fixture_turn(root.path(), "session", &message, &submission)?;
    drop(queue);
    let mut store = fixture_session(root.path(), "session")?;
    if store.uses_event_history() {
        store.lock_session("session", "recovery-fixture")?;
        store.interrupt_detached_execution("session")?;
    }
    let exchanged = std::collections::HashSet::from(["message".to_owned()]);
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &exchanged)?;
    let restored = queue.snapshot()?;
    assert!(restored.messages.is_empty(), "{:?}", restored.messages);
    assert!(!restored.suspended, "a settled prompt paused the queue");
    assert!(matches!(
        submission.record()?.delivery,
        crate::provider::submission::SubmissionState::Cancelled
    ));
    Ok(())
}

/// A claim before an exchange commits leaves a paused draft that only the user can resume.
#[test]
fn interrupted_prompt_without_exchange_stays_paused() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    claim_with_submission(&queue, &submissions)?;
    drop(queue);
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    let restored = queue.snapshot()?;
    assert_eq!(restored.messages.len(), 1);
    let delivery = if fixture_session(root.path(), "session")?.uses_event_history() {
        InputDelivery::Queued
    } else {
        InputDelivery::Failed
    };
    assert_eq!(restored.messages[0].delivery(), delivery);
    assert!(restored.suspended);
    Ok(())
}

/// Retrying the failed entry of a paused queue keeps each prompt the queue held as its own
/// turn, so none of them steers into the retried turn out of submission order.
#[test]
fn retrying_a_paused_queue_keeps_held_prompts_as_turns() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    let (message, submission) = claim_with_submission(&queue, &submissions)?;
    request_fixture_turn(root.path(), "session", &message, &submission)?;
    drop(queue);
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    let mut held = queued_operation("held");
    let InputAction::Submit { message } = &mut held.action else {
        unreachable!("queued operations submit")
    };
    message.intent = InputIntent::Auto;
    // The stale control revision submits behind the pause without resuming it.
    queue.apply(held)?;
    let paused = queue.snapshot()?;
    assert!(paused.suspended);
    let retried = queue.apply(InputOperation {
        id: "retry".into(),
        control_revision: paused.control_revision,
        after_control: None,
        action: InputAction::Retry {
            id: "message".into(),
            revision: paused
                .messages
                .iter()
                .find(|message| message.id == "message")
                .context("failed prompt missing")?
                .revision,
        },
    })?;
    assert!(retried.error.is_none(), "{:?}", retried.error);
    let resumed = queue.snapshot()?;
    assert!(!resumed.suspended);
    let held = resumed
        .messages
        .iter()
        .find(|message| message.id == "held")
        .context("held prompt missing")?;
    assert_eq!(held.intent, InputIntent::Queue);
    Ok(())
}

/// Removing uncertain input discards its record without replay and unblocks the queue.
#[test]
fn removing_uncertain_input_discards_its_record_without_replay() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    let (message, submission) = claim_with_submission(&queue, &submissions)?;
    request_fixture_turn(root.path(), "session", &message, &submission)?;
    submission.sending(Some(forge_provider_api::RecoveryToken::new(
        b"fixture-sending".to_vec(),
    )?))?;
    let unknown = queue.delivery(
        "message",
        Some(InputDelivery::Unknown),
        None,
        Some("Delivery unconfirmed. Reconcile before retrying.".into()),
    )?;
    let revision = unknown.upsert[0].revision;
    queue.apply(queued_operation("follow-up"))?;
    let follow_up = queue.snapshot()?.messages[1].clone();
    assert!(
        queue
            .claim(&follow_up.id, follow_up.revision, InputRoute::Turn)?
            .is_none(),
        "uncertain input must block later claims until it is discarded"
    );
    let removed = queue.apply(InputOperation {
        id: "discard".into(),
        control_revision: 0,
        after_control: None,
        action: InputAction::Remove {
            id: "message".into(),
            revision,
        },
    })?;
    assert!(removed.error.is_none(), "{:?}", removed.error);
    assert_eq!(removed.removed, vec!["message".to_owned()]);
    assert_eq!(
        submissions.submission(submission.id())?.record()?.delivery,
        crate::provider::submission::SubmissionState::Discarded
    );
    assert!(
        submissions
            .pending(
                &fixture_request(),
                forge_providers::registry::default_id(),
                None
            )?
            .is_empty(),
        "a discarded record must not be recovered into a later prompt"
    );
    assert!(
        submission.begin_prompt().is_err(),
        "a discarded record must never dispatch again"
    );
    assert!(
        queue
            .claim(&follow_up.id, follow_up.revision, InputRoute::Turn)?
            .is_some()
    );
    drop(queue);
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    assert!(
        queue
            .snapshot()?
            .messages
            .iter()
            .all(|message| message.id != "message")
    );
    Ok(())
}

/// Classify every crash cut without ever replaying uncertain or accepted provider input.
#[test]
fn queue_restart_reconciles_dispatch_cuts_without_replay() -> Result<()> {
    // One store serves every cut under its own session, because creating and syncing a fresh
    // set of databases per cut made the test's duration follow disk load rather than its logic.
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    for boundary in [
        DispatchCut::NoSubmission,
        DispatchCut::Prepared,
        DispatchCut::Sending,
        DispatchCut::Accepted,
        DispatchCut::Cancelled,
    ] {
        let session = format!("session-{boundary:?}");
        let id = format!("message-{boundary:?}");
        let indexed = fixture_session(root.path(), &session)?.uses_event_history();
        let queue =
            SessionInputQueue::open(root.path(), &session, &submissions, &Default::default())?;
        queue.apply(queued_operation(&id))?;
        let message = claim_queued(&queue, &id)?;
        if !matches!(boundary, DispatchCut::NoSubmission) {
            let submission = prepare_fixture_submission(&queue, &submissions, &session, &message)?;
            request_fixture_turn(root.path(), &session, &message, &submission)?;
            if matches!(boundary, DispatchCut::Sending | DispatchCut::Accepted) {
                submission.sending(Some(forge_provider_api::RecoveryToken::new(
                    b"fixture-sending".to_vec(),
                )?))?;
            }
            if matches!(boundary, DispatchCut::Accepted) {
                submission.accepted(Some(forge_provider_api::RecoveryToken::new(
                    b"fixture-receipt".to_vec(),
                )?))?;
            }
            if matches!(boundary, DispatchCut::Cancelled) {
                submission.cancel()?;
            }
        }
        drop(queue);
        let queue =
            SessionInputQueue::open(root.path(), &session, &submissions, &Default::default())?;
        let restored = queue.snapshot()?;
        let settled = matches!(boundary, DispatchCut::Accepted)
            || !indexed && matches!(boundary, DispatchCut::Cancelled);
        assert_eq!(restored.suspended, !settled, "{boundary:?}");
        if settled {
            assert!(restored.messages.is_empty());
        } else {
            let expected = match boundary {
                DispatchCut::NoSubmission => InputDelivery::Queued,
                DispatchCut::Sending => InputDelivery::Unknown,
                DispatchCut::Prepared | DispatchCut::Cancelled => InputDelivery::Failed,
                DispatchCut::Accepted => unreachable!("settled input was removed"),
            };
            assert_eq!(restored.messages[0].delivery(), expected, "{boundary:?}");
            assert!(
                queue
                    .claim(&id, restored.messages[0].revision, InputRoute::Turn)?
                    .is_none()
            );
        }
    }
    Ok(())
}

/// Reopen after shutdown committed receipt retirement but lost the queue write.
#[test]
fn shutdown_retirement_restores_the_unsent_draft() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    let (_, submission) = claim_with_submission(&queue, &submissions)?;
    submission.retire_prepared_for_queue()?;
    drop(queue);

    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    let snapshot = queue.snapshot()?;
    let [message] = snapshot.messages.as_slice() else {
        anyhow::bail!("recovery dropped the unsent draft");
    };
    assert_eq!(message.id, "message");
    assert_eq!(message.delivery(), InputDelivery::Queued);
    assert!(message.submission_id().is_none());
    assert!(snapshot.suspended);
    Ok(())
}
