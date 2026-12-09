use super::*;

/// Check admission even if delivery has removed the message from the queue.
pub(crate) fn has_admitted_input(queue: &SessionInputQueue, id: &str) -> Result<bool> {
    Ok(queue
        .state
        .lock()
        .map_err(|_| anyhow::anyhow!("input queue lock poisoned"))?
        .submitted
        .contains(id))
}

/// Preserve the stored purpose tag when reading and rewriting a continuation receipt.
#[test]
fn explicit_question_continuation_keeps_its_stored_purpose_tag() -> Result<()> {
    let exchange = crate::storage::test::running_exchange("question-exchange");
    let purpose = InputPurpose::ExplicitQuestionContinuation {
        exchange: crate::exchange::command::ExchangeContinuationSelection::capture(
            &exchange, None,
        )?,
    };
    let stored = serde_json::to_value(purpose)?;
    assert_eq!(stored["kind"], "workflow_continuation");
    assert!(matches!(
        serde_json::from_value::<InputPurpose>(stored)?,
        InputPurpose::ExplicitQuestionContinuation { .. }
    ));
    Ok(())
}

#[test]
fn recovery_hold_accepts_only_its_own_resume_receipt() -> Result<()> {
    let input = SessionInputQueue::default();
    let held = input.suspend(true, Some("pending-task-input"))?;
    assert!(!input.resumed_recovery_hold("pending-task-input")?);
    let resumed = input.apply(InputOperation {
        id: "resume-queue".into(),
        control_revision: held.control_revision,
        after_control: None,
        action: InputAction::Resume,
    })?;
    assert!(resumed.error.is_none());
    assert!(input.resumed_recovery_hold("pending-task-input")?);
    assert!(!input.resumed_recovery_hold("later-task-input")?);
    input.suspend(true, Some("later-task-input"))?;
    assert!(!input.resumed_recovery_hold("pending-task-input")?);
    assert!(!input.resumed_recovery_hold("later-task-input")?);
    Ok(())
}

/// Check results cannot be admitted to the caller-controlled input queue.
#[test]
fn user_queue_rejects_check_results_without_changing_pause() -> Result<()> {
    let input = SessionInputQueue::default();
    input.suspend(true, None)?;
    let mut result = submit("result");
    if let InputAction::Submit { message } = &mut result.action {
        message.purpose = InputPurpose::CheckResult {
            exchange_id: "exchange".into(),
            run_id: "run".into(),
        };
        message.intent = InputIntent::Auto;
    }
    let before = input.snapshot()?;
    result.control_revision = before.control_revision;
    result.after_control = before.control_operation_id;
    assert_eq!(
        input.apply(result)?.error_code,
        Some(InputRejection::WrongChannel)
    );
    assert!(input.snapshot()?.suspended);
    assert!(input.snapshot()?.messages.is_empty());
    assert!(input.claim("result", 1, InputRoute::Turn)?.is_none());
    let mut user = submit("user");
    let before = input.snapshot()?;
    user.control_revision = before.control_revision;
    user.after_control = before.control_operation_id;
    input.apply(user)?;
    input.suspend(false, None)?;
    assert!(input.claim("user", 1, InputRoute::Turn)?.is_some());
    Ok(())
}

/// Identify direct prompts separately from queued and generated input.
#[test]
fn only_automatic_user_messages_are_direct_prompts() -> Result<()> {
    let message = |purpose: serde_json::Value, intent: InputIntent| -> Result<InputMessage> {
        Ok(InputMessage::queued(crate::input::InputDraft {
            id: "input".into(),
            text: "text".into(),
            purpose: serde_json::from_value(purpose)?,
            attachments: Vec::new(),
            config: None,
            intent,
        }))
    };
    let task_input = serde_json::json!({
        "revision":"task-revision","id":"task-input",
        "completed_turn_id":{"exchange_ordinal":1,"turn_ordinal":0},
        "reason":"The active task requires another turn"
    });
    let mut task_continuation = task_input.clone();
    task_continuation["kind"] = "task_continuation".into();
    assert!(message(serde_json::json!({"kind":"user"}), InputIntent::Auto)?.is_direct_prompt());
    assert!(!message(serde_json::json!({"kind":"user"}), InputIntent::Queue)?.is_direct_prompt());
    for purpose in [
        task_continuation,
        serde_json::json!({"kind":"question_continuation","exchange_id":"exchange"}),
        serde_json::json!({"kind":"check_result","exchange_id":"exchange","run_id":"run"}),
    ] {
        assert!(
            !message(purpose.clone(), InputIntent::Auto)?.is_direct_prompt(),
            "{purpose}"
        );
    }
    Ok(())
}

fn submit(id: &str) -> InputOperation {
    InputOperation {
        id: format!("submit-{id}"),
        control_revision: 0,
        after_control: None,
        action: InputAction::Submit {
            message: Box::new(InputMessage::queued(crate::input::InputDraft {
                id: id.into(),
                text: format!("message {id}"),
                purpose: crate::input::InputPurpose::User,
                attachments: Vec::new(),
                config: None,
                intent: InputIntent::Queue,
            })),
        },
    }
}

/// Preserve reserved and edited input when an earlier local directive completes late.
#[test]
fn local_input_completion_cannot_remove_an_edited_or_reserved_revision() -> Result<()> {
    let input = SessionInputQueue::default();
    input.apply(submit("message"))?;
    let original = input.snapshot()?.messages[0].revision;
    input.apply(InputOperation {
        id: "edit-message".into(),
        control_revision: 0,
        after_control: None,
        action: InputAction::Reserve {
            id: "message".into(),
            revision: original,
            reservation: "editor".into(),
        },
    })?;
    let reserved = serde_json::to_value(input.snapshot()?)?;
    assert!(
        input
            .delivery_if_current(
                "message",
                InputDeliveryGuard::Queued(input.snapshot()?.messages[0].revision),
                None,
                None,
                None
            )?
            .is_none()
    );
    assert!(
        input
            .delivery_if_current(
                "message",
                InputDeliveryGuard::Queued(original),
                None,
                None,
                None
            )?
            .is_none()
    );
    assert_eq!(serde_json::to_value(input.snapshot()?)?, reserved);
    input.apply(InputOperation {
        id: "commit-message".into(),
        control_revision: 0,
        after_control: None,
        action: InputAction::Commit {
            reservation: "editor".into(),
            edits: vec![InputEdit {
                id: "message".into(),
                revision: input.snapshot()?.messages[0].revision,
                text: "New content must survive".into(),
                attachments: Vec::new(),
                config: None,
            }],
        },
    })?;
    assert!(
        input
            .delivery_if_current(
                "message",
                InputDeliveryGuard::Queued(original),
                Some(InputDelivery::Failed),
                None,
                Some("stale local result".into())
            )?
            .is_none()
    );
    assert_eq!(
        input.snapshot()?.messages[0].delivery(),
        InputDelivery::Queued
    );
    assert_eq!(
        input.snapshot()?.messages[0].text,
        "New content must survive"
    );
    Ok(())
}

#[test]
fn accepted_input_never_returns_as_failed_and_retry_preserves_identity() -> Result<()> {
    let input = SessionInputQueue::default();
    input.apply(submit("message"))?;
    let claimed = input
        .claim("message", 1, InputRoute::Turn)?
        .unwrap()
        .message;
    assert!(
        input
            .claim("message", claimed.revision, InputRoute::Turn)?
            .is_none()
    );
    let failed = input.delivery(
        "message",
        Some(InputDelivery::Failed),
        Some("attempt-one".into()),
        Some("not sent".into()),
    )?;
    let retry = InputOperation {
        id: "retry".into(),
        control_revision: 0,
        after_control: None,
        action: InputAction::Retry {
            id: "message".into(),
            revision: failed.upsert[0].revision,
        },
    };
    let retried = input.apply(retry.clone())?;
    assert!(retried.error.is_none());
    assert_eq!(retried.upsert[0].id, "message");
    assert!(retried.upsert[0].submission_id().is_none());
    assert!(
        input
            .claim("message", retried.upsert[0].revision, InputRoute::Turn)?
            .is_some()
    );
    input.delivery(
        "message",
        Some(InputDelivery::Accepted),
        Some("attempt-two".into()),
        None,
    )?;
    input.delivery(
        "message",
        Some(InputDelivery::Failed),
        Some("attempt-one".into()),
        Some("late failure".into()),
    )?;
    assert_eq!(
        input.snapshot()?.messages[0].delivery(),
        InputDelivery::Accepted
    );
    input.delivery("message", None, None, None)?;
    input.delivery(
        "message",
        Some(InputDelivery::Failed),
        None,
        Some("late cancellation".into()),
    )?;
    assert!(input.snapshot()?.messages.is_empty());
    let replay = input.apply(retry)?;
    assert!(
        replay.snapshot.unwrap().messages.is_empty(),
        "old acknowledgement resurrected a delivered message"
    );
    Ok(())
}

/// Retrying a failed message is an explicit request to send it, so it resumes a paused queue.
///
/// A restart pauses the queue and keeps an interrupted prompt as an unsent failed entry. A retry
/// that cleared only the failure left the entry queued behind the pause, where nothing sent it.
#[test]
fn retry_of_a_failed_message_resumes_a_paused_queue() -> Result<()> {
    let input = SessionInputQueue::default();
    input.apply(submit("message"))?;
    let claimed = input
        .claim("message", 1, InputRoute::Turn)?
        .unwrap()
        .message;
    let failed = input.delivery(
        "message",
        Some(InputDelivery::Failed),
        None,
        Some("Interrupted before provider dispatch".into()),
    )?;
    assert!(failed.upsert[0].revision > claimed.revision);
    input.suspend(true, None)?;
    let retried = input.apply(InputOperation {
        id: "retry".into(),
        control_revision: 0,
        after_control: None,
        action: InputAction::Retry {
            id: "message".into(),
            revision: failed.upsert[0].revision,
        },
    })?;
    assert!(retried.error.is_none());
    assert!(!retried.suspended, "the retry left the queue paused");
    assert!(!input.snapshot()?.suspended);
    Ok(())
}

/// A new prompt that resumes a paused queue runs before every message the queue held.
///
/// A steer that a stop returned to the queue keeps its automatic intent, and a resuming prompt was
/// inserted behind it, so the returned steer ran first although the new prompt is the one the user
/// asked for. The held message becomes an ordinary follow-up, so it also no longer joins the new
/// prompt's turn as steering.
#[test]
fn resuming_prompt_runs_before_a_steer_the_stop_returned() -> Result<()> {
    let input = SessionInputQueue::default();
    let automatic = |id: &str, control: &InputSnapshot| {
        let mut operation = submit(id);
        operation.control_revision = control.control_revision;
        if let InputAction::Submit { message } = &mut operation.action {
            message.intent = InputIntent::Auto;
        }
        operation
    };
    input.apply(automatic("returned-steer", &input.snapshot()?))?;
    input.suspend(true, Some("stop"))?;
    let resumed = input.apply(automatic("new-prompt", &input.snapshot()?))?;
    assert!(!resumed.suspended, "the new prompt left the queue paused");
    let order = input
        .snapshot()?
        .messages
        .iter()
        .map(|message| (message.id.clone(), message.intent.clone()))
        .collect::<Vec<_>>();
    assert_eq!(
        order,
        [
            ("new-prompt".to_owned(), InputIntent::Auto),
            ("returned-steer".to_owned(), InputIntent::Queue),
        ]
    );
    Ok(())
}

/// Interrupt puts captured steering before follow-ups and leaves delivery enabled.
#[test]
fn interrupt_prioritizes_only_the_selected_steering() -> Result<()> {
    let input = SessionInputQueue::default();
    input.apply(submit("follow-up"))?;
    for id in ["other", "selected"] {
        let mut operation = submit(id);
        if let InputAction::Submit { message } = &mut operation.action {
            message.intent = InputIntent::Auto;
        }
        input.apply(operation)?;
    }
    let pending = crate::exchange::command::InputId::new("selected")?;
    let mut exchange = crate::storage::test::running_exchange("original");
    exchange.pause_for_restart(3)?;
    let selected = [pending];
    let report = input.transfer_restart_steering("interrupt", &mut exchange, &selected)?;
    assert!(report.snapshot.is_none());
    assert_eq!(report.removed, ["selected"]);
    input.transfer_restart_steering("interrupt", &mut exchange, &selected)?;
    assert_eq!(exchange.node_list.iter().filter(|node| matches!(node, crate::exchange::ExchangeNode::ExchangeInput { prompt } if prompt.id == "selected" && prompt.adopted_attachments.is_some())).count(), 1);
    let snapshot = input.snapshot()?;
    assert!(!snapshot.suspended);
    assert_eq!(
        snapshot
            .messages
            .iter()
            .map(|message| message.id.as_str())
            .collect::<Vec<_>>(),
        ["other", "follow-up"]
    );
    assert_eq!(snapshot.control_operation_id.as_deref(), Some("interrupt"));
    Ok(())
}

#[test]
fn input_publication_uses_deltas_unless_order_requires_a_snapshot() -> Result<()> {
    let input = SessionInputQueue::default();
    let automatic = |id| {
        let mut operation = submit(id);
        if let InputAction::Submit { message } = &mut operation.action {
            message.intent = InputIntent::Auto;
        }
        operation
    };
    assert!(input.apply(submit("follow-up"))?.snapshot.is_none());
    let first = input.apply(automatic("first"))?;
    assert!(first.prepend && first.snapshot.is_none());
    let second = input.apply(automatic("second"))?;
    let ordered = second
        .snapshot
        .context("middle insertion needs full order")?;
    assert_eq!(
        ordered
            .messages
            .iter()
            .map(|message| message.id.as_str())
            .collect::<Vec<_>>(),
        ["first", "second", "follow-up"],
    );
    let claim = input
        .claim("first", 1, InputRoute::Turn)?
        .context("claim first")?;
    let update = claim.update.context("publish the user claim")?;
    assert!(update.snapshot.is_none());
    assert_eq!(update.revision, second.revision + 1);
    assert_eq!(update.upsert[0].revision, claim.message.revision);
    assert_eq!(update.upsert[0].delivery(), InputDelivery::Delivering);
    let state = input.state.lock().expect("test queue lock");
    let (_, stored) = state
        .operation
        .get("submit-second")
        .context("second admission")?;
    assert!(stored.snapshot.is_none());
    Ok(())
}

/// A user prompt that fails delivery pauses the queue, so the queue says it is held.
///
/// A failed entry stays first and blocks every later follow-up until it is retried, but the queue
/// still read as running: a later prompt sat under "Queued follow-up inputs" with no paused
/// marker and nothing to say that the retry key would send it.
#[test]
fn failed_user_delivery_pauses_the_queue_until_retried() -> Result<()> {
    let input = SessionInputQueue::default();
    input.apply(submit("first"))?;
    input.claim("first", 1, InputRoute::Turn)?.unwrap();
    let failed = input.delivery(
        "first",
        Some(InputDelivery::Failed),
        None,
        Some("Provider did not confirm message acceptance".into()),
    )?;
    assert!(
        failed.suspended,
        "the failed delivery left the queue running"
    );
    input.apply(submit("later"))?;
    assert!(
        input.snapshot()?.suspended,
        "a queued follow-up resumed the queue behind its failed entry"
    );
    let retried = input.apply(InputOperation {
        id: "retry".into(),
        control_revision: 0,
        after_control: None,
        action: InputAction::Retry {
            id: "first".into(),
            revision: failed.upsert[0].revision,
        },
    })?;
    assert!(!retried.suspended);
    Ok(())
}

/// Release one visited message while the rest of the same edit stays reserved.
#[test]
fn release_of_one_message_keeps_the_rest_of_its_edit_reserved() -> Result<()> {
    let input = SessionInputQueue::default();
    input.apply(submit("earlier"))?;
    input.apply(submit("later"))?;
    for id in ["earlier", "later"] {
        input.apply(InputOperation {
            id: format!("reserve-{id}"),
            control_revision: 0,
            after_control: None,
            action: InputAction::Reserve {
                id: id.into(),
                revision: 1,
                reservation: "editor".into(),
            },
        })?;
    }
    let released = input.apply(InputOperation {
        id: "release-earlier".into(),
        control_revision: 0,
        after_control: None,
        action: InputAction::Release {
            reservation: "editor".into(),
            id: Some("earlier".into()),
        },
    })?;
    assert!(released.error.is_none());
    let snapshot = input.snapshot()?;
    let reservation = |id: &str| {
        snapshot
            .messages
            .iter()
            .find(|message| message.id == id)
            .and_then(|message| message.reservation().map(str::to_owned))
    };
    assert_eq!(reservation("earlier"), None);
    assert_eq!(reservation("later").as_deref(), Some("editor"));
    Ok(())
}

/// A Stop with nothing running leaves a prompt that the paused queue holds where it is.
///
/// A steer that a Stop finds unclaimed stays in the paused queue with its automatic intent. The
/// next Stop found no work, took that steer for a prompt submitted a moment earlier, and
/// retracted it, so the editor moved a listed queue entry into the composer. Only a running
/// queue can start an unclaimed prompt behind the Stop, so only there is it retracted.
#[test]
fn idle_stop_leaves_a_prompt_the_paused_queue_holds() -> Result<()> {
    let input = SessionInputQueue::default();
    let automatic = |id: &str| {
        let mut operation = submit(id);
        if let InputAction::Submit { message } = &mut operation.action {
            message.intent = InputIntent::Auto;
        }
        operation
    };
    input.apply(automatic("held-steer"))?;
    input.suspend_for_stop("stop", None, None)?;
    let held = input.snapshot()?;

    assert!(
        input.retract_unclaimed_submission("idle-stop")?.is_none(),
        "an idle Stop retracted a prompt the paused queue held"
    );
    let after = input.snapshot()?;
    assert_eq!(after.revision, held.revision);
    assert_eq!(
        after
            .messages
            .iter()
            .map(|message| (message.id.as_str(), message.delivery()))
            .collect::<Vec<_>>(),
        [("held-steer", InputDelivery::Queued)]
    );

    // A running queue would start the prompt right behind the Stop, so the Stop retracts it.
    let running = SessionInputQueue::default();
    running.apply(automatic("unclaimed"))?;
    let retracted = running
        .retract_unclaimed_submission("early-stop")?
        .context("an early Stop left the unclaimed prompt to start")?;
    assert_eq!(retracted.retracted.as_deref(), Some("unclaimed"));
    Ok(())
}

/// Every delivery state has one Stop disposition, and a message without a receipt is never
/// queued again: only receipt evidence can show that a claimed message did not reach the provider.
#[test]
fn stop_disposition_covers_every_delivery_without_a_receipt() {
    for (delivery, disposition) in [
        (InputDelivery::Queued, StopDisposition::Held),
        (InputDelivery::Delivering, StopDisposition::KeptInExchange),
        (InputDelivery::Accepted, StopDisposition::KeptInExchange),
        (InputDelivery::Failed, StopDisposition::AwaitsRetry),
    ] {
        assert_eq!(
            StopDisposition::of(delivery, None),
            disposition,
            "{delivery:?}"
        );
    }
}
