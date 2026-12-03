//! Normalize caller cancellation intent and observe the exchange owner's committed result.

use super::*;
use crate::exchange::command::{
    CancelExchangeRequest, CancelledInputPolicy, Command, CommandFailure, CommandId,
    CommandRequest, ExecuteCommandError, InputControl, InputId, StopForeground,
};

/// Recognize supported root cancellation aliases at the transport boundary.
pub(super) fn handles(request: &Request) -> bool {
    request.method == "session.turn.cancel"
        || request.method == "session.command.apply"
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
    let steering = if let Some(inputs) = request.params.get("steering_input_ids") {
        let inputs: Vec<InputId> = serde_json::from_value(inputs.clone())?;
        ensure!(
            !inputs.is_empty(),
            "interrupt requires pending steering identities"
        );
        inputs
    } else {
        Vec::new()
    };
    let interrupt = !steering.is_empty();
    let foreground = if interrupt {
        StopForeground::Exact(exact.context("steering interrupt requires an exact foreground_id")?)
    } else if let Some(run) = request.params.get("check_run_id").and_then(Value::as_str) {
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
                    steering,
                }),
                input_control: InputControl::default(),
            },
            messages.clone(),
        )
        .await;
    let response = match result {
        Ok(result) => {
            let input = controller.coordinator.submissions.snapshot()?;
            Response::success(
                request.id,
                json!({
                    "cancel_requested":true,
                    "command_id":result.id.as_str(),"sequence":result.sequence,"revision":result.revision,
                    "outcome":result.outcome,
                    "input_control_revision":input.control_revision,
                    "input_control_operation_id":input.control_operation_id,
                    "input_suspended":input.suspended,
                    // The reply carries the queue as the Stop committed it, so the editor shows
                    // the stopped inputs' dispositions in the same step that ends the Stop. The
                    // `input_changed` event travels on the publication stream, which can
                    // deliver after this reply.
                    "input":input,
                }),
            )?
        }
        Err(ExecuteCommandError::Failed(CommandFailure::PrerequisiteFailed)) if interrupt => {
            Response::failure(
                request.id,
                "steering_interrupt_unavailable",
                "Steering cannot interrupt the root turn while child agents are active.",
            )
        }
        Err(error) => Response::failure(request.id, error.code(), error.to_string()),
    };
    messages.send_control_response(response).await?;
    Ok(())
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

    /// Retract a prompt that a cancel overtook before any owner claimed it.
    #[tokio::test]
    async fn restoring_cancel_retracts_an_unclaimed_submission() -> Result<()> {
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
                .all(|message| message.id != "unclaimed"),
            "the overtaken prompt stayed stranded in the suspended queue"
        );
        assert!(
            snapshot
                .messages
                .iter()
                .any(|message| message.id == "follow-up"),
            "a deliberately queued follow-up must survive the cancel"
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
}
