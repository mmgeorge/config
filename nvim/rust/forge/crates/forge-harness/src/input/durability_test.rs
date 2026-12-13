use super::*;
use crate::provider::submission::SubmissionStore;
use anyhow::{Context, Result, ensure};
use std::sync::Arc;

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
    let selected = std::path::Path::new("資料.txt");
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
    SubmissionStore::open(root, Arc::new(crate::trace::open(root)?))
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
    exchange.agent_id = forge_thread_identity::primary_agent_id(session);
    exchange.ordinal = store.next_exchange_ordinal(session)?;
    exchange.input_message_id = Some(message.id.clone());
    exchange.prompt = message.text.clone();
    exchange.opening = crate::exchange::ExchangeOpening::user_text(message.text.clone());
    store.save_allocated_exchange_opening(&mut exchange, message.prompt_id(), None)?;
    store
        .admit_provider_scope(
            &submission.record()?.request,
            forge_provider_fixtures::catalog().default_id().as_str(),
            exchange.id.into(),
            message.prompt_id(),
            40,
        )
        .map(drop)
}

/// Prepare the resident exchange that owns the parked steering transfer.
fn parked_fixture_exchange(
    store: &mut crate::storage::SqliteStore,
) -> Result<crate::exchange::Exchange> {
    let mut exchange = crate::storage::test::running_exchange("fixture");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    exchange.pause_for_restart(31)?;
    Ok(exchange)
}

#[test]
fn authored_prompt_failure_leaves_the_live_queue_unchanged() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, root.path())?;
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
    assert!(queue.operation(&later.id)?.is_none());
    assert_eq!(serde_json::to_value(queue.snapshot()?)?, original);
    assert!(!crate::input::has_admitted_input(&queue, "later")?);
    database.execute_batch("DROP TRIGGER refuse_authored_prompt;")?;
    assert!(queue.apply(later)?.error.is_none());
    assert_eq!(queued_texts(&queue)?, ["draft first", "draft later"]);
    Ok(())
}

/// Recover adopted steering from the recipient inbox after replacing the editor queue.
#[test]
fn restart_steering_transfer_survives_reopen() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = fixture_session(root.path(), "session")?;

    let mut exchange = parked_fixture_exchange(&mut store)?;
    let exchange_id = exchange.id.clone();
    let submissions = submission_store(root.path())?;
    let open = || SessionInputQueue::open(root.path(), "session", &submissions, root.path());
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
    let original_exchange = crate::codec::to_value(&exchange)?;
    let original_prompt = exchange.prompt.as_ptr();
    let selected = [
        crate::exchange::command::InputId::new("follow-up")?,
        crate::exchange::command::InputId::new("clarification")?,
    ];
    let database = crate::storage::test::raw_connection(root.path())?;
    database.execute_batch({
        "CREATE TRIGGER refuse_steering_transfer BEFORE INSERT ON pending_messages
         BEGIN SELECT RAISE(ABORT,'steering transfer refused'); END;
         CREATE TRIGGER forbid_exchange_rewrite BEFORE UPDATE ON exchange
         BEGIN SELECT RAISE(ABORT,'steering transferred through a full exchange write'); END;"
    })?;
    let update = queue.transfer_restart_steering("interrupt", &mut exchange, &selected)?;
    let error = update
        .error
        .context("steering transfer error was not reported")?;
    assert!(error.contains("steering transfer refused"));
    assert_eq!(
        queue
            .snapshot()?
            .messages
            .iter()
            .map(|message| message.id.as_str())
            .collect::<Vec<_>>(),
        ["before", "between", "after"],
    );
    assert_eq!(crate::codec::to_value(&exchange)?, original_exchange);
    assert!(exchange.input_node("clarification").is_none());
    assert!(exchange.input_nodes().next().is_none());
    database.execute_batch("DROP TRIGGER refuse_steering_transfer;")?;
    let selected = [
        crate::exchange::command::InputId::new("between")?,
        crate::exchange::command::InputId::new("before")?,
    ];
    let update = queue.transfer_restart_steering("interrupt", &mut exchange, &selected)?;
    assert!(update.error.is_none());
    assert_eq!(exchange.prompt.as_ptr(), original_prompt);
    drop(queue);
    let recovered = open()?.snapshot()?;
    assert!(recovered.messages.is_empty());
    use crate::storage::pending_messages::{self, PendingSource};
    let saved = pending_messages::load_for_recipient(&database, "session")?;
    let inputs = saved.iter().map(|message| {
        let (input, source) = message.decode()?.into_input_and_source()?;
        ensure!(
            matches!(source, PendingSource::Steering { exchange_id: original } if original == exchange_id),
            "adopted input lost its original exchange"
        );
        Ok((message.id.as_str(), input.text()))
    }).collect::<Result<Vec<_>>>()?;
    assert_eq!(
        inputs,
        [
            ("between", "draft between".into()),
            ("before", "draft before".into())
        ]
    );
    Ok(())
}

#[test]
fn resumed_task_continuation_passes_a_parked_composer_input() -> Result<()> {
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, root.path())?;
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
    let crate::input::PendingInput::Ready(message) = crate::input::select_pending_input(
        snapshot,
        &questions,
        crate::input::InputQueuePolicy::Ordered,
    )?
    else {
        anyhow::bail!("the task continuation was held behind the composer draft");
    };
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
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, root.path())?;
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
        forge_provider_fixtures::catalog().default_id(),
        crate::provider::submission::SubmissionPolicy::Editable(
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
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, root.path())?;
    queue.apply(queued_operation("unsent"))?;
    let message = claim_queued(&queue, "unsent")?;
    let mut request = fixture_request();
    request.input = crate::provider::ProviderInput::from_message(&message);
    let submission = submissions.prepare_input_request(
        &request,
        forge_provider_fixtures::catalog().default_id(),
        crate::provider::submission::SubmissionPolicy::Editable(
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
        forge_provider_fixtures::catalog().default_id(),
        crate::provider::submission::SubmissionPolicy::Editable(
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
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, root.path())?;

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
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, root.path())?;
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

/// Keep queue revisions and pending drafts within the life of their owner.
#[test]
fn new_queue_owner_recalls_authored_paths_without_restoring_failed_or_queued_drafts() -> Result<()>
{
    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, root.path())?;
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

    let queue = SessionInputQueue::open(root.path(), "session", &submissions, root.path())?;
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

#[test]
fn queue_owner_restores_confirmed_status_changes_with_context_and_attachments() -> Result<()> {
    use forge_provider_api::{
        PromptInput,
        forge::{StatusDiffAction, StatusDiffContext, StatusDiffSource, TurnInput, TurnKind},
    };

    let root = tempfile::tempdir()?;
    let submissions = submission_store(root.path())?;
    let open_queue = || SessionInputQueue::open(root.path(), "session", &submissions, root.path());
    let queue = open_queue()?;
    let mut operation = attached_operation(root.path(), "change")?;
    let InputAction::Submit { message } = &mut operation.action else {
        anyhow::bail!("fixture requires a submission");
    };
    let turn = TurnInput::new(TurnKind::StatusDiff {
        input: PromptInput::Text(message.text.clone()),
        action: StatusDiffAction::RequestChanges,
        context: StatusDiffContext {
            location: "src/lib.rs".into(),
            excerpt: vec!["+example".into()],
            quote: None,
            thread: Vec::new(),
            source: Some(StatusDiffSource {
                workspace: root.path().to_string_lossy().into_owned(),
                base: "base".into(),
                path: "src/lib.rs".into(),
                fingerprint: "raw:new:0".into(),
                discussion_session_id: Some("fork".into()),
            }),
        },
    });
    **message = message.as_ref().clone().with_turn(turn.clone());
    operation.control_revision = queue.snapshot()?.control_revision;
    queue.apply(operation.clone())?;
    let saved = queue.snapshot()?.messages.remove(0);
    drop(queue);

    let queue = open_queue()?;
    let snapshot = queue.snapshot()?;
    assert_eq!(snapshot.messages.len(), 1);
    let restored = &snapshot.messages[0];
    assert_eq!(restored.id, saved.id);
    assert_eq!(restored.attachments, saved.attachments);
    assert_eq!(restored.prompt_id(), saved.prompt_id());
    assert_eq!(restored.turn(), Some(&turn));
    let remove = InputOperation {
        id: "remove-change".into(),
        control_revision: snapshot.control_revision,
        after_control: None,
        action: InputAction::Remove {
            id: restored.id.clone(),
            revision: restored.revision,
        },
    };
    queue.apply(remove)?;
    drop(queue);
    assert!(open_queue()?.snapshot()?.messages.is_empty());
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
        pending_inputs: Default::default(),
        pending_message_ids: Vec::new(),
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
    let queue = SessionInputQueue::open(root.path(), "session", &submissions, root.path())?;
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
