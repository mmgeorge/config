//! Normalize caller cancellation intent and observe the exchange owner's committed result.

use super::*;
use crate::exchange::command::{
    CancelExchangeRequest, CancellationOutcome, CancelledInputPolicy, Command, CommandId,
    CommandOutcome, CommandRequest, InputControl, StopForeground,
};

/// Recognize supported root cancellation aliases at the transport boundary.
pub(super) fn handles(request: &Request) -> bool {
    matches!(
        request.method.as_str(),
        "session.active.turn.cancel" | "session.active.turn.interrupt"
    ) || request.method == "session.active.command.apply"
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
    if request.method == "session.active.turn.interrupt" {
        return interrupt_for_steering(controller, request.id, id, messages).await;
    }
    ensure!(
        request.params.get("steering_input_ids").is_none(),
        "use session.active.turn.interrupt for steering"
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

/// Interrupt the root invocation active when the owner handles pending user steering.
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
    let target = controller
        .parent_input
        .capture()
        .filter(crate::provider::SteeringTarget::is_open);
    let Some(exchange_id) = target.as_ref().and_then(|target| target.exchange()) else {
        return Ok(None);
    };
    let admitted = controller.exchange_owner.admitted_prompts()?;
    let queue = controller.coordinator.submissions.snapshot()?;
    let steering = {
        let presentation = controller
            .presentation
            .lock()
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?;
        crate::input::interrupt_candidates(
            Some(exchange_id),
            presentation.live_exchange(exchange_id.as_str()),
            &queue,
            &admitted,
        )?
    };
    Ok((!steering.is_empty()).then_some(CancelExchangeRequest {
        input: CancelledInputPolicy::Retain,
        foreground: StopForeground::Unspecified,
        steering,
    }))
}
