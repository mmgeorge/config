use super::*;
use crate::provider::submission::SubmissionStore;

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
    let selected = source.clone();
    let mut operation = queued_operation(id);
    let InputAction::Submit { message } = &mut operation.action else {
        unreachable!("fixture operation submits a prompt");
    };
    message.text.push(' ');

    message.text.push_str("review attachment");

    message.attachments = vec![serde_json::to_value(selected)?];
    Ok(operation)
}

/// Create the session and its live provider send registry.
fn submission_store(root: &std::path::Path) -> Result<Arc<SubmissionStore>> {
    fixture_session(root, "session")?;
    SubmissionStore::open(root, Arc::new(crate::trace::TraceStore::open(root)?))
}

fn fixture_session(root: &std::path::Path, id: &str) -> Result<crate::storage::SqliteStore> {
    use crate::session::SessionStore;

    let mut store = crate::storage::SqliteStore::open(root)?;
    if store.load_session(id)?.is_none() {
        let workspace = root.to_str().context("fixture workspace must be UTF-8")?;
        store.save_session(&crate::storage::test::session(id, workspace))?;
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
    let mut exchange =
        crate::storage::test::running_exchange(&format!("exchange:{}", submission.id()));
    exchange.session_id = session.into();
    exchange.agent_id = crate::session::HarnessSession::primary_agent_id(session);
    exchange.ordinal = store.next_exchange_ordinal(session)?;
    exchange.input_message_id = Some(message.id.clone());
    exchange.prompt = message.text.clone();
    exchange.opening = crate::exchange::ExchangeOpening::user_text(message.text.clone());
    store.save_allocated_exchange_opening(&mut exchange, message.prompt_id(), None)?;
    store
        .admit_provider_scope(
            &submission.record()?.request,
            forge_providers::registry::default_id().as_str(),
            exchange.id.into(),
            message.prompt_id(),
            40,
        )
        .map(drop)
}

/// Reopen a paused exchange with the durable turn and clock used by parked steering.
fn parked_fixture_exchange(
    store: &mut crate::storage::SqliteStore,
) -> Result<crate::exchange::Exchange> {
    use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

    let mut exchange = crate::storage::test::running_exchange("fixture");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let scope = store.admit_provider_scope(
        &fixture_request(),
        forge_providers::registry::default_id().as_str(),
        exchange.id.as_str().into(),
        None,
        30,
    )?;
    let event = ProviderEvent::Turn {
        thread_id: scope.thread_id.clone(),
        turn_id: scope.turn_id()?,
        event: TurnEvent::Started(TurnStarted::new(30)),
    };
    let start = exchange
        .observe_provider_evidence(&scope.into(), &event, 30, Vec::new())?
        .turn_start
        .context("recorded turn start")?;
    assert!(store.save_native_turn_start(&exchange, &start)?);
    let exchange_id = exchange.id;
    let mut exchange = store
        .load_exchange(&exchange_id)?
        .context("running fixture exchange")?;
    let previous_clock = exchange.clock;
    exchange.pause_for_restart(31)?;
    store.save_event_restart_pause(&exchange, previous_clock, 31)?;
    store
        .load_exchange(&exchange_id)?
        .context("parked fixture exchange")
}

#[test]
fn authored_prompt_failure_leaves_the_live_queue_unchanged() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    queue.apply(queued_operation("first"))?;
    let original = serde_json::to_value(queue.snapshot()?)?;
    let database = crate::storage::test::raw_connection(root.path())?;
    database.execute_batch(
        "CREATE TRIGGER refuse_authored_prompt BEFORE INSERT ON prompt
         BEGIN SELECT RAISE(ABORT, 'authored prompt refused'); END;",
    )?;
    let later = queued_operation("later");
    let error = queue
        .apply(later.clone())
        .err()
        .context("submit should fail")?;
    assert!(format!("{error:#}").contains("authored prompt refused"));
    assert!(queue.admission_receipt(&later.id)?.is_none());
    assert_eq!(serde_json::to_value(queue.snapshot()?)?, original);
    assert!(!queue.owns("later")?);
    database.execute_batch("DROP TRIGGER refuse_authored_prompt;")?;
    assert!(queue.apply(later)?.error.is_none());
    assert_eq!(queued_texts(&queue)?, ["draft first", "draft later"]);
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
    let mut exchange = parked_fixture_exchange(&mut store)?;
    let exchange_id = exchange.id.clone();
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
            .load_exchange(&exchange_id)?
            .context("parked exchange")?,
    )?;
    let prior_revision = stale.revision();
    {
        let id = crate::exchange::command::InputId::new("stale-marker")?;
        let mut operation = automatic_operation(id.as_str(), None);
        if let InputAction::Submit { message } = &mut operation.action {
            message.config = None;
        }
        queue.apply(operation)?;
        queue.transfer_restart_steering("prior-interrupt", &mut exchange, &[id])?;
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
            .load_exchange(&exchange_id)?
            .context("current exchange")?,
    )?;
    let original = current
        .projected_exchange(0, &exchange_id)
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
        .projected_exchange(0, &exchange_id)
        .context("updated parked exchange")?;
    assert_eq!(retained.prompt.as_ptr(), retained_prompt);
    let reopened = store
        .load_exchange(&exchange_id)?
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

    let mut exchange = parked_fixture_exchange(&mut store)?;
    let exchange_id = exchange.id.clone();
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
    database.execute_batch({
        "CREATE TRIGGER refuse_steering_transfer BEFORE INSERT ON session_event WHEN NEW.kind='steering_adopted'
         BEGIN SELECT RAISE(ABORT,'steering transfer refused'); END;
         CREATE TRIGGER forbid_exchange_rewrite BEFORE UPDATE ON exchange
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
    assert!(recovered.messages.is_empty());
    let saved = store
        .load_exchange(&exchange_id)?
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

/// Claim the queued message `id` and cross its live dispatch boundary.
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

/// List the queue's message texts in delivery order.
fn queued_texts(queue: &SessionInputQueue) -> Result<Vec<String>> {
    Ok(queue
        .snapshot()?
        .messages
        .into_iter()
        .map(|message| message.text)
        .collect())
}

/// Successive Stops preserve the order of surviving live drafts and retire handed-off inputs.
#[test]
fn successive_stops_preserve_unsent_drafts_without_replaying_handoffs() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;

    queue.apply(automatic_operation("first", None))?;
    send_in_flight(root.path(), &queue, &submissions, "first")?;
    queue.suspend_for_stop("stop-1", None, None)?;
    queue.apply(queued_operation("follow-up"))?;
    assert_eq!(queued_texts(&queue)?, ["draft follow-up"]);

    // The next prompt resumes the paused queue and runs ahead of the follow-up.
    queue.apply(automatic_operation("second", Some("stop-1")))?;
    send_in_flight(root.path(), &queue, &submissions, "second")?;
    // A steer sent while it runs is still unclaimed when the user stops again.
    queue.apply(automatic_operation("steer", Some("stop-1")))?;
    assert_eq!(
        queued_texts(&queue)?,
        ["draft second", "draft steer", "draft follow-up"]
    );
    queue.suspend_for_stop("stop-2", None, None)?;
    let stopped = queue.snapshot()?;
    assert!(stopped.suspended);
    assert_eq!(queued_texts(&queue)?, ["draft steer", "draft follow-up"]);

    // A third Stop retires the newly handed-off prompt and keeps the untouched follow-up.
    queue.apply(InputOperation {
        id: "resume".into(),
        control_revision: stopped.control_revision,
        after_control: None,
        action: InputAction::Resume,
    })?;
    send_in_flight(root.path(), &queue, &submissions, &stopped.messages[0].id)?;
    queue.suspend_for_stop("stop-3", None, None)?;
    assert_eq!(queued_texts(&queue)?, ["draft follow-up"]);
    Ok(())
}

/// A queue entry stopped before the provider takes it keeps its place among the entries behind it.
///
/// The Stop retracts the entry's unsent send and keeps its content as a failed copy. Appended at
/// the back, the copy of the entry at the head of the queue moved behind the follow-ups that were
/// submitted after it, so the next retry ran them first.
#[test]
fn stopped_queue_entry_keeps_its_place_when_its_send_is_retracted() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    queue.apply(queued_operation("first"))?;
    queue.apply(queued_operation("second"))?;
    queue.apply(queued_operation("third"))?;
    let unsent = claim_queued(&queue, "first")?;
    queue
        .retract(&unsent.id, InputDeliveryGuard::Claimed(unsent.revision))?
        .context("the Stop could not retract the unsent input")?;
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

/// Commit internal evidence independently of user publication and retain its receipt after delivery.
#[test]
fn check_inbox_commits_without_user_publication_and_preserves_receipt() -> Result<()> {
    let root = tempfile::tempdir()?;
    let exchange_id = prepare_check_inbox(root.path())?;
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
            exchange_id: exchange_id.clone(),
            run_id: "run".into(),
        };
        message.config = None;
        message.attachments.clear();
        let result = serde_json::from_value(serde_json::json!({
            "run_id":"run","exchange_id":exchange_id,"state":"passed","complete":true,"checks":[]
        }))?;
        **message = message
            .as_ref()
            .clone()
            .with_turn(forge_provider_api::forge::TurnInput::new(
                forge_provider_api::forge::TurnKind::CheckResult { result },
            ));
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

/// Reopen the check inbox from collected output after the old delivery lost its owner.
#[test]
fn check_inbox_replays_collected_output_with_fresh_delivery_authority() -> Result<()> {
    let root = tempfile::tempdir()?;
    let exchange_id = prepare_check_inbox(root.path())?;
    let submissions = submission_store(root.path())?;
    let open = || {
        SessionInputQueue::open_channel(
            root.path(),
            "session",
            &submissions,
            InputChannel::CheckResults,
        )
    };
    let original = open()?;
    assert!(original.snapshot()?.messages.is_empty());
    let run: crate::checks::CheckRun = serde_json::from_value(serde_json::json!({
        "id": "run",
        "owner": {
            "kind": "exchange", "session_id": "session", "exchange_id": exchange_id,
            "node_count": 0
        },
        "revision": 0, "shell": "system", "workspace": ".", "environment_digest": "fixture",
        "started_at_ms": 1, "completed_at_ms": 2, "state": "passed", "workspace_digest": {},
        "commands": [], "progress": crate::plan::execution::SemanticProgress::default()
    }))?;
    let mut store = crate::storage::SqliteStore::open(root.path())?;
    store.event_check_write(&run, Some(b"tool receipt"))?;
    drop(original);

    let first = open()?;
    let snapshot = first.snapshot()?;
    let [pending] = snapshot.messages.as_slice() else {
        anyhow::bail!("expected one collected result");
    };
    assert_eq!(pending.delivery(), InputDelivery::Queued);
    assert_eq!(
        pending
            .turn()
            .context("missing replay input")?
            .check_results()
            .count(),
        1
    );
    let claimed = first
        .claim(&pending.id, pending.revision, InputRoute::Turn)?
        .context("claim collected result")?
        .message;
    let old_id = claimed.id;
    drop(first);

    let reopened = open()?;
    let snapshot = reopened.snapshot()?;
    let [pending] = snapshot.messages.as_slice() else {
        anyhow::bail!("expected one recovered result");
    };
    assert_ne!(pending.id, old_id);
    assert_eq!(pending.delivery(), InputDelivery::Queued);
    let result = pending
        .turn()
        .and_then(|turn| turn.check_results().next())
        .context("missing replayed check result")?;
    assert_eq!(result.run_id, run.id);
    assert_eq!(result.exchange_id, exchange_id);
    assert!(result.complete);
    assert!(pending.submission_id().is_none());
    assert_eq!(
        store
            .event_check_history("session")?
            .context("missing checks")?
            .len(),
        1
    );
    Ok(())
}

/// Admit the check inbox's session and originating exchange through the active backend.
fn prepare_check_inbox(root: &std::path::Path) -> Result<String> {
    use crate::session::SessionStore;

    let mut store = crate::storage::SqliteStore::open(root)?;
    store.save_session(&crate::storage::test::session("session", "."))?;
    let mut exchange = crate::storage::test::running_exchange("exchange");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    Ok(exchange.id)
}

/// Keep queue revisions and pending drafts within the life of their owner.
#[test]
fn new_queue_owner_recalls_authored_paths_without_restoring_failed_or_queued_drafts() -> Result<()>
{
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    let first = attached_operation(root.path(), "first")?;
    queue.apply(first.clone())?;
    queue.apply(first)?;
    claim_queued(&queue, "first")?;
    queue.delivery(
        "first",
        Some(InputDelivery::Failed),
        None,
        Some("test attachment is unavailable".into()),
    )?;
    queue.apply(queued_operation("second"))?;

    let live = queue.snapshot()?;
    let first = live
        .messages
        .iter()
        .find(|message| message.id == "first")
        .unwrap();
    assert_eq!(first.delivery(), InputDelivery::Failed);
    let first_prompt = first.prompt_id().context("first authored prompt")?.get();
    let second = live
        .messages
        .iter()
        .find(|message| message.id == "second")
        .unwrap();
    let second_prompt = second.prompt_id().context("second authored prompt")?.get();
    drop(queue);

    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    assert!(queue.snapshot()?.messages.is_empty());
    let reader = crate::storage::HistoryReader::current(root.path())?;
    let (latest, _) = reader
        .recall_event_prompt(None)?
        .context("second submission")?;
    let (older, draft) = reader
        .recall_event_prompt(Some(latest))?
        .context("first submission")?;
    assert_eq!((latest, older), (second_prompt, first_prompt));
    assert_eq!(draft.attachments, [root.path().join("資料.txt")]);
    assert!(reader.recall_event_prompt(Some(older))?.is_none());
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
        child_report_delivery_ids: Vec::new(),
        recovered_input: Default::default(),
        control_context: None,
        child_agent: None,
    }
}

/// Retrying the failed entry of a paused queue keeps each prompt the queue held as its own
/// turn, so none of them steers into the retried turn out of submission order.
#[test]
fn retrying_a_paused_queue_keeps_held_prompts_as_turns() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, &Default::default())?;
    queue.apply(queued_operation("message"))?;
    claim_queued(&queue, "message")?;
    queue.delivery(
        "message",
        Some(InputDelivery::Failed),
        None,
        Some("send failed".into()),
    )?;
    queue.suspend(true, None)?;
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
