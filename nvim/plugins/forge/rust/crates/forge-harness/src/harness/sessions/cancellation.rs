//! Decode cancellation requests and await the session's result.

use super::*;
use crate::session::command::{
    CancelExchangeRequest, CancellationOutcome, CancelledInputPolicy, Command, CommandId,
    CommandOutcome, CommandRequest, CommandResult, ExecuteCommandError, StopTarget,
};

/// Acknowledge the committed Stop outcome.
pub(super) async fn apply(
    handle: &SessionHandle,
    request: &Request,
    messages: &MessageSender,
) -> Result<()> {
    #[derive(Deserialize)]
    struct CancellationParams {
        #[serde(default, deserialize_with = "supplied")]
        operation_id: Option<String>,
    }
    let params = CancellationParams::deserialize(&request.params)
        .context("operation_id must be a string")?;
    let id = CommandId::new(
        params
            .operation_id
            .unwrap_or_else(|| uuid::Uuid::new_v4().to_string()),
    )?;
    handle.attach_editor(messages)?;
    if request.method == "session.active.turn.interrupt" {
        return interrupt_for_steering(handle, request.id, id, messages).await;
    }
    #[derive(Deserialize)]
    struct Stop {
        restore_prompt_if_no_output: Option<bool>,
        #[serde(default, deserialize_with = "supplied")]
        #[serde(rename = "foreground_id")]
        operation_id: Option<Option<uuid::Uuid>>,
        #[serde(default, deserialize_with = "advisory")]
        check_run_id: Option<String>,
        #[serde(default, deserialize_with = "advisory")]
        runtime_epoch: Option<String>,
        #[serde(default, deserialize_with = "advisory")]
        terminals_visible: bool,
    }
    let stop = Stop::deserialize(&request.params)?;
    let input = if stop.restore_prompt_if_no_output.unwrap_or(false) {
        CancelledInputPolicy::RestoreIfUnconsumed
    } else {
        CancelledInputPolicy::Retain
    };
    let exact = stop.operation_id.flatten();
    let target = if let Some(run) = stop.check_run_id {
        StopTarget::Checks {
            operation: exact,
            run,
        }
    } else if let Some(runtime_epoch) = stop.runtime_epoch
        && (stop.operation_id == Some(None) || stop.terminals_visible)
    {
        #[derive(Deserialize)]
        struct IdleStopTarget {
            #[serde(rename = "last_foreground_id")]
            previous_operation: Option<uuid::Uuid>,
        }
        let IdleStopTarget { previous_operation } =
            IdleStopTarget::deserialize(&request.params).context("invalid last_foreground_id")?;
        StopTarget::Idle {
            runtime_epoch,
            previous_operation,
            operation_with_terminals: exact,
        }
    } else if let Some(id) = exact {
        StopTarget::Exact(id)
    } else if stop.operation_id.is_none() {
        StopTarget::Unspecified
    } else {
        StopTarget::Absent
    };
    let stop = CancelExchangeRequest {
        input,
        target,
        steering: Vec::new(),
    };
    if let Some((stopped, input)) =
        handle
            .services
            .view
            .input
            .stop_provisional(id.as_str(), &stop, || {
                handle.services.matches_stop(&stop.target, None)
            })?
    {
        let outcome = CommandOutcome::Cancelled(if stopped {
            CancellationOutcome::Stopped
        } else {
            CancellationOutcome::NoWork
        });
        // Provisional Stop leaves no command row. The queue revision and receipt ID
        // still prevent a retry from cancelling later input.
        if stopped {
            handle.services.editor.send(SessionEvent::new(
                handle.services.view.session_id().to_owned(),
                forge_protocol::contract::SessionEventName::InputChanged,
                crate::session::input::InputUpdate {
                    operation_id: Some(id.as_str().to_owned()),
                    revision: input.revision,
                    pause_revision: input.pause_revision,
                    suspended: input.suspended,
                    snapshot: Some(input.clone()),
                    ..Default::default()
                },
            )?)?;
        }
        messages
            .send_control_response(Response::success(
                request.id,
                cancel_receipt(id.as_str(), outcome, 0, 0, input),
            )?)
            .await?;
        return Ok(());
    }
    let result = execute_stop(handle, id, stop, messages).await;
    let response = match result {
        Ok(result) => {
            let input = handle.services.view.input.snapshot()?;
            Response::success(
                request.id,
                cancel_receipt(
                    result.id.as_str(),
                    result.outcome,
                    result.sequence,
                    result.revision,
                    input,
                ),
            )?
        }
        Err(error) => Response::failure(request.id, error.code(), error.to_string()),
    };
    messages.send_control_response(response).await?;
    Ok(())
}

fn cancel_receipt(
    operation_id: &str,
    outcome: CommandOutcome,
    sequence: u64,
    revision: u64,
    input: crate::session::input::InputSnapshot,
) -> crate::protocol::input::CancelReceipt {
    use crate::protocol::input::{CancelReceipt, InputRevision, PromptDraft};
    let (restored_drafts, restored_draft_ids) = input
        .restored_stop_drafts(operation_id)
        .map(|draft| {
            (
                PromptDraft {
                    text: draft.text.clone(),
                    attachments: draft.attachments.clone(),
                },
                InputRevision::from(draft),
            )
        })
        .unzip();
    CancelReceipt {
        command_id: operation_id.to_owned(),
        sequence,
        revision,
        outcome,
        input_control_revision: input.pause_revision,
        input_control_operation_id: input.pause_operation_id.clone(),
        input_suspended: input.suspended,
        input,
        restored_drafts,
        restored_draft_ids,
    }
}

/// Send Stop to the session and await cancellation of the turn and its request check.
async fn execute_stop(
    handle: &SessionHandle,
    id: CommandId,
    request: CancelExchangeRequest,
    messages: &MessageSender,
) -> std::result::Result<CommandResult, ExecuteCommandError> {
    handle
        .sender
        .execute_identified(
            CommandRequest {
                id,
                command: Command::CancelExchange(request),
            },
            messages.clone(),
        )
        .await
}

/// Interrupt the root invocation when the session handles pending user steering.
async fn interrupt_for_steering(
    handle: &SessionHandle,
    request_id: u64,
    id: CommandId,
    messages: &MessageSender,
) -> Result<()> {
    use crate::protocol::input::InterruptReceipt;
    let response = if let Some(cancel) = capture_steering_interrupt(handle)? {
        let command = CommandRequest {
            id,
            command: Command::CancelExchange(cancel),
        };
        match handle
            .sender
            .execute_identified(command, messages.clone())
            .await
        {
            Ok(result) => Response::success(
                request_id,
                InterruptReceipt {
                    outcome: result.outcome,
                },
            )?,
            Err(error) => Response::failure(request_id, error.code(), error.to_string()),
        }
    } else {
        Response::success(
            request_id,
            InterruptReceipt {
                outcome: CommandOutcome::Cancelled(CancellationOutcome::NoWork),
            },
        )?
    };
    messages.send_control_response(response).await?;
    Ok(())
}

/// Select admitted or queued user steers and steers awaiting an echo for the root request.
pub(super) fn capture_steering_interrupt(
    handle: &SessionHandle,
) -> Result<Option<CancelExchangeRequest>> {
    let target = handle
        .parent_input
        .capture()
        .filter(crate::session::provider::SteeringTarget::is_open);
    let Some(exchange_id) = target.as_ref().and_then(|target| target.exchange()) else {
        return Ok(None);
    };
    let admitted = handle.sender.admitted_prompts()?;
    let queue = handle.services.view.input.snapshot()?;
    let steering = {
        let timeline =
            handle.services.view.timeline.lock().map_err(|_| {
                crate::error::HarnessError::Poisoned("session timeline lock poisoned")
            })?;
        crate::session::input::interrupt_candidates(
            Some(exchange_id),
            timeline
                .live_exchange(exchange_id.as_str())
                .map(AsRef::as_ref),
            &queue,
            &admitted,
        )?
    };
    Ok((!steering.is_empty()).then_some(CancelExchangeRequest {
        input: CancelledInputPolicy::Retain,
        target: StopTarget::Unspecified,
        steering,
    }))
}
