//! Normalize caller cancellation intent and observe the exchange owner's committed result.

use super::*;
use crate::exchange::command::{
    CancelExchangeRequest, CancellationOutcome, CancelledInputPolicy, Command, CommandId,
    CommandOutcome, CommandRequest, InputControl, InputId, StopForeground,
};

/// Recognize supported root cancellation aliases at the transport boundary.
pub(super) fn handles(request: &Request) -> bool {
    matches!(
        request.method.as_str(),
        "session.turn.cancel" | "session.turn.interrupt"
    ) || request.method == "session.command.apply"
        && matches!(request.params["action"].as_str(), Some("cancel" | "stop"))
}

/// Acknowledge the committed Stop outcome.
pub(super) async fn apply(
    controller: &SessionController,
    request: &Request,
    messages: &MessageSender,
) -> Result<()> {
    validate_root_control(request.params.get("target"))?;
    let id = match request.params.get("operation_id") {
        Some(value) => CommandId::new(value.as_str().context("operation_id must be a string")?)?,
        None => CommandId::new(uuid::Uuid::new_v4().to_string())?,
    };
    if request.method == "session.turn.interrupt" {
        return interrupt_for_steering(controller, request.id, id, messages).await;
    }
    ensure!(
        request.params.get("steering_input_ids").is_none(),
        "use session.turn.interrupt for steering"
    );
    let input = match request.params.get("restore_prompt_if_no_output") {
        None | Some(Value::Null) | Some(Value::Bool(false)) => CancelledInputPolicy::Retain,
        Some(Value::Bool(true)) => CancelledInputPolicy::RestoreIfUnconsumed,
        Some(_) => anyhow::bail!("restore_prompt_if_no_output must be a boolean"),
    };
    let supplied = request.params.get("foreground_id");
    let exact = supplied
        .filter(|value| !value.is_null())
        .map(|value| serde_json::from_value(value.clone()).context("invalid foreground_id"))
        .transpose()?;
    let foreground = if let Some(run) = request.params.get("check_run_id").and_then(Value::as_str) {
        StopForeground::Checks {
            foreground: exact,
            run: run.to_owned(),
        }
    } else if let Some(epoch) = request.params.get("runtime_epoch").and_then(Value::as_str)
        && (matches!(supplied, Some(Value::Null)) || request.params["terminals_visible"] == true)
    {
        StopForeground::ObservedIdle {
            runtime_epoch: epoch.to_owned(),
            last_foreground_id: request
                .params
                .get("last_foreground_id")
                .filter(|value| !value.is_null())
                .map(|value| {
                    serde_json::from_value(value.clone()).context("invalid last_foreground_id")
                })
                .transpose()?,
            foreground_with_terminals: exact,
        }
    } else if let Some(id) = exact {
        StopForeground::Exact(id)
    } else if supplied.is_none() {
        StopForeground::Unspecified
    } else {
        StopForeground::Absent
    };
    let result = controller
        .exchange_owner
        .execute_identified(
            CommandRequest {
                id,
                command: Command::CancelExchange(CancelExchangeRequest {
                    input,
                    foreground,
                    steering: Vec::new(),
                }),
                input_control: InputControl::default(),
            },
            messages.clone(),
        )
        .await;
    let response = match result {
        Ok(result) => {
            if input == CancelledInputPolicy::RestoreIfUnconsumed {
                controller
                    .coordinator
                    .submissions
                    .wait_for_stop_drafts(result.id.as_str())
                    .await;
            }
            let input = controller.coordinator.submissions.snapshot()?;
            let restored_drafts = input
                .restored_stop_drafts(result.id.as_str())
                .collect::<Vec<_>>();
            let mut payload = json!({
                "cancel_requested":true,
                "command_id":result.id.as_str(),"sequence":result.sequence,"revision":result.revision,
                "outcome":result.outcome,
                "input_control_revision":input.control_revision,
                "input_control_operation_id":input.control_operation_id,
                "input_suspended":input.suspended,
                // Reconcile the current queue even when the input change arrives later.
                "input":input,
            });
            if !restored_drafts.is_empty() {
                payload["restored_drafts"] = json!(
                    restored_drafts
                        .iter()
                        .map(|draft| {
                            json!({"text":draft.text, "attachments":draft.attachments})
                        })
                        .collect::<Vec<_>>()
                );
                payload["restored_draft_ids"] = json!(
                    restored_drafts
                        .iter()
                        .map(|draft| { json!({"id":draft.id, "revision":draft.revision}) })
                        .collect::<Vec<_>>()
                );
            }
            Response::success(request.id, payload)?
        }
        Err(error) => Response::failure(request.id, error.code(), error.to_string()),
    };
    messages.send_control_response(response).await?;
    Ok(())
}

/// Interrupt the exact active root invocation when the host has pending user steering.
async fn interrupt_for_steering(
    controller: &SessionController,
    request_id: u64,
    id: CommandId,
    messages: &MessageSender,
) -> Result<()> {
    let command = if let Some(previous) = controller.exchange_owner.retained_command(&id)? {
        ensure!(
            matches!(&previous.request.command, Command::CancelExchange(cancel) if !cancel.steering.is_empty()),
            "command identity was reused for a different intent"
        );
        Some(previous.request)
    } else {
        capture_steering_interrupt(controller)?.map(|cancel| CommandRequest {
            id,
            command: Command::CancelExchange(cancel),
            input_control: InputControl::default(),
        })
    };
    let response = if let Some(command) = command {
        match controller
            .exchange_owner
            .execute_identified(command, messages.clone())
            .await
        {
            Ok(result) => Response::success(request_id, json!({ "outcome": result.outcome }))?,
            Err(error) => Response::failure(request_id, error.code(), error.to_string()),
        }
    } else {
        Response::success(
            request_id,
            json!({
                "outcome": CommandOutcome::Cancelled(CancellationOutcome::NoWork),
            }),
        )?
    };
    messages.send_control_response(response).await?;
    Ok(())
}

/// Select admitted or queued user steers and steers awaiting an echo for the root foreground.
pub(super) fn capture_steering_interrupt(
    controller: &SessionController,
) -> Result<Option<CancelExchangeRequest>> {
    let foreground = controller
        .observer
        .activity
        .read()
        .map_err(|_| anyhow::anyhow!("session activity lock poisoned"))?
        .foreground_id;
    let target = controller
        .parent_input
        .capture()
        .filter(crate::provider::SteeringTarget::is_open);
    let (Some(foreground), Some(exchange_id)) = (
        foreground,
        target.as_ref().and_then(|target| target.exchange()),
    ) else {
        return Ok(None);
    };
    let admitted = controller.exchange_owner.admitted_prompts()?;
    let queue = controller.coordinator.submissions.snapshot()?;
    if queue.suspended {
        return Ok(None);
    }
    let mut steering = Vec::new();
    let mut seen = std::collections::HashSet::new();
    let store = crate::storage::HistoryReader::current(&controller.data_root)?;
    let exchange = store.load_exchange(exchange_id.as_str())?;
    if let Some(exchange) = &exchange {
        for prompt in exchange.awaiting_inputs() {
            if matches!(
                &prompt.intent,
                crate::exchange::InputIntent::User {
                    content: crate::input::UserInputContent::UserText { .. },
                }
            ) && seen.insert(prompt.id.clone())
            {
                steering.push(InputId::new(prompt.id.clone())?);
            }
        }
    }
    for message in queue.messages {
        if message.is_pending_steering() && seen.insert(message.id.clone()) {
            steering.push(InputId::new(message.id)?);
        }
    }
    for prompt in admitted {
        if prompt.can_steer
            && !exchange
                .as_ref()
                .and_then(|exchange| exchange.input_node(&prompt.id))
                .is_some_and(|input| input.consumption.is_consumed())
            && seen.insert(prompt.id.clone())
        {
            steering.push(InputId::new(prompt.id)?);
        }
    }
    Ok((!steering.is_empty()).then_some(CancelExchangeRequest {
        input: CancelledInputPolicy::Retain,
        foreground: StopForeground::Exact(foreground),
        steering,
    }))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Create an idle real session owner without starting a native process or automatic input work.
    async fn controller(root: &std::path::Path) -> Result<Arc<SessionController>> {
        let initialize: InitializeRequest = serde_json::from_value(json!({
            "workspace":root,"data_root":root.join("data"),"client_id":"owner-cancel",
            "provider":{"kind":"mock","command":[]},
        }))?;
        SessionController::new(HarnessBroker::initialize(initialize)?).await
    }

    /// Create a durable cancellation whose result remains observable across RPC retries.
    fn command(id: &str) -> Result<CommandRequest> {
        Ok(CommandRequest {
            id: CommandId::new(id)?,
            command: Command::CancelExchange(CancelExchangeRequest {
                input: CancelledInputPolicy::Retain,
                foreground: Default::default(),
                steering: Vec::new(),
            }),
            input_control: InputControl::default(),
        })
    }

    /// Return both drafts when Stop overtakes them before the owner claims either one.
    #[tokio::test]
    async fn restoring_cancel_drains_unclaimed_submissions() -> Result<()> {
        let fixture = tempfile::tempdir()?;
        let controller = controller(fixture.path()).await?;
        controller
            .coordinator
            .submissions
            .apply(serde_json::from_value(serde_json::json!({
                "id":"submit-unclaimed","action":{"kind":"submit","message":{
                    "id":"unclaimed","text":"Write a long story","intent":"auto"}}
            }))?)?;
        let follow_up = controller
            .coordinator
            .submissions
            .apply(serde_json::from_value(serde_json::json!({
                "id":"queue-follow-up","action":{"kind":"submit","message":{
                    "id":"follow-up","text":"Then summarize it","intent":"queue"}}
            }))?);
        follow_up?;
        let (messages, _output) = forge_protocol::outbound::channel();
        let mut request = command("cancel-unclaimed")?;
        request.command = Command::CancelExchange(CancelExchangeRequest {
            input: CancelledInputPolicy::RestoreIfUnconsumed,
            foreground: Default::default(),
            steering: Vec::new(),
        });
        controller
            .exchange_owner
            .execute_identified(request, messages)
            .await?;
        let snapshot = controller.coordinator.submissions.snapshot()?;
        assert!(
            snapshot
                .messages
                .iter()
                .all(|message| message.is_stop_return())
        );
        assert_eq!(
            snapshot
                .restored_stop_drafts("cancel-unclaimed")
                .map(|message| (message.source_prompt(), message.text.as_str()))
                .collect::<Vec<_>>(),
            [
                (Some("unclaimed"), "Write a long story"),
                (Some("follow-up"), "Then summarize it")
            ]
        );
        Ok(())
    }

    /// Keep an idle cancellation out of the running status.
    ///
    /// An idle cancel still runs, because it pauses the queue and retracts an unclaimed prompt.
    /// Recording its progress made every observer render `Stopping` for work that never existed.
    #[tokio::test]
    async fn idle_cancel_reports_no_cancellation_progress() -> Result<()> {
        let fixture = tempfile::tempdir()?;
        let controller = controller(fixture.path()).await?;
        let (messages, mut output) = forge_protocol::outbound::channel();
        controller
            .exchange_owner
            .execute_identified(command("cancel-idle")?, messages)
            .await?;
        let mut reported = Vec::new();
        while let Ok(frame) = output.try_recv() {
            let event: Value = serde_json::from_slice(frame.bytes())?;
            let snapshot = &event["payload"]["snapshot"];
            if event["event"] == "session_changed"
                && (snapshot["status"]["kind"] == "stopping" || !snapshot["cancellation"].is_null())
            {
                reported.push(json!({
                    "status": snapshot["status"], "cancellation": snapshot["cancellation"],
                }));
            }
        }
        assert!(
            reported.is_empty(),
            "an idle cancel reported cancellation: published {reported:#?}"
        );
        Ok(())
    }

    /// An expired foreground identity never grants permission to start a new turn.
    #[tokio::test]
    async fn steering_interrupt_revalidates_exact_foreground_before_restart() -> Result<()> {
        let fixture = tempfile::tempdir()?;
        let controller = controller(fixture.path()).await?;
        let (messages, _output) = forge_protocol::outbound::channel();
        let mut request = command("stale-steering")?;
        request.command = Command::CancelExchange(CancelExchangeRequest {
            input: CancelledInputPolicy::Retain,
            foreground: StopForeground::Exact(uuid::Uuid::new_v4()),
            steering: vec![InputId::new("selected")?],
        });
        for _ in 0..2 {
            let result = controller
                .exchange_owner
                .execute_identified(request.clone(), messages.clone())
                .await?;
            assert!(matches!(
                result.outcome,
                crate::exchange::command::CommandOutcome::Cancelled(
                    crate::exchange::command::CancellationOutcome::NoWork
                )
            ));
        }
        assert!(
            controller
                .coordinator
                .submissions
                .snapshot()?
                .control_operation_id
                .is_none()
        );
        Ok(())
    }

    /// An interrupt request needs no editor observations and leaves idle input alone.
    #[tokio::test]
    async fn steering_interrupt_rpc_without_work_leaves_input_unchanged() -> Result<()> {
        let fixture = tempfile::tempdir()?;
        let controller = controller(fixture.path()).await?;
        let (messages, mut output) = forge_protocol::outbound::channel();
        let request = Request {
            id: 1,
            method: "session.turn.interrupt".into(),
            params: json!({}),
        };
        apply(&controller, &request, &messages).await?;
        let frame = output.try_recv().context("interrupt RPC reply")?;
        let response: Value = serde_json::from_slice(frame.bytes())?;
        assert_eq!(
            response["result"]["outcome"],
            serde_json::to_value(CommandOutcome::Cancelled(CancellationOutcome::NoWork))?
        );
        assert!(
            controller
                .coordinator
                .submissions
                .snapshot()?
                .control_operation_id
                .is_none()
        );
        Ok(())
    }
}
