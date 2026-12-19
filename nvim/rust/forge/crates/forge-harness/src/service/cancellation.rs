//! Normalize caller cancellation intent and observe the exchange owner's committed result.

use super::*;
use crate::exchange::command::{
    CancelExchangeRequest, CancellationOutcome, CancelledInputPolicy, Command, CommandId,
    CommandOutcome, CommandRequest, CommandResult, ExecuteCommandError, InputControl,
    StopForeground,
};

/// Recognize supported root cancellation aliases at the transport boundary.
pub(super) fn handles(request: &Request) -> bool {
    matches!(
        request.method.as_str(),
        "session.active.turn.cancel" | "session.active.turn.interrupt"
    ) || request.method == "session.active.command.apply"
        && matches!(requested_action(request), Some("cancel" | "stop"))
}

/// Acknowledge the committed Stop outcome.
pub(super) async fn apply(
    controller: &SessionController,
    request: &Request,
    messages: &MessageSender,
) -> Result<()> {
    #[derive(Deserialize)]
    struct Control {
        target: Option<crate::protocol::RootTarget>,
        #[serde(default, deserialize_with = "supplied")]
        operation_id: Option<String>,
    }
    let control = Control::deserialize(&request.params).context("operation_id must be a string")?;
    validate_root_control(control.target.as_ref())?;
    let id = CommandId::new(
        control
            .operation_id
            .unwrap_or_else(|| uuid::Uuid::new_v4().to_string()),
    )?;
    if request.method == "session.active.turn.interrupt" {
        return interrupt_for_steering(controller, request.id, id, messages).await;
    }
    #[derive(Deserialize)]
    struct Stop {
        #[serde(default, deserialize_with = "supplied")]
        steering_input_ids: Option<serde::de::IgnoredAny>,
        restore_prompt_if_no_output: Option<bool>,
        #[serde(default, deserialize_with = "supplied")]
        foreground_id: Option<Option<uuid::Uuid>>,
        #[serde(default, deserialize_with = "advisory")]
        check_run_id: Option<String>,
        #[serde(default, deserialize_with = "advisory")]
        runtime_epoch: Option<String>,
        #[serde(default, deserialize_with = "advisory")]
        terminals_visible: bool,
    }
    let stop = Stop::deserialize(&request.params)?;
    ensure!(
        stop.steering_input_ids.is_none(),
        "use session.active.turn.interrupt for steering"
    );
    let input = if stop.restore_prompt_if_no_output.unwrap_or(false) {
        CancelledInputPolicy::RestoreIfUnconsumed
    } else {
        CancelledInputPolicy::Retain
    };
    let exact = stop.foreground_id.flatten();
    let foreground = if let Some(run) = stop.check_run_id {
        StopForeground::Checks {
            foreground: exact,
            run,
        }
    } else if let Some(runtime_epoch) = stop.runtime_epoch
        && (stop.foreground_id == Some(None) || stop.terminals_visible)
    {
        #[derive(Deserialize)]
        struct IdleObservation {
            last_foreground_id: Option<uuid::Uuid>,
        }
        let IdleObservation { last_foreground_id } =
            IdleObservation::deserialize(&request.params).context("invalid last_foreground_id")?;
        StopForeground::ObservedIdle {
            runtime_epoch,
            last_foreground_id,
            foreground_with_terminals: exact,
        }
    } else if let Some(id) = exact {
        StopForeground::Exact(id)
    } else if stop.foreground_id.is_none() {
        StopForeground::Unspecified
    } else {
        StopForeground::Absent
    };
    let stop = CancelExchangeRequest {
        input,
        foreground: foreground.clone(),
        steering: Vec::new(),
    };
    if let Some((stopped, input)) =
        controller
            .coordinator
            .submissions
            .stop_provisional(id.as_str(), &stop, || {
                foreground.admits(None, &controller.observer, &controller.checks)
            })?
    {
        let outcome = CommandOutcome::Cancelled(if stopped {
            CancellationOutcome::Stopped
        } else {
            CancellationOutcome::NoWork
        });
        // A provisional Stop owns no durable command row. The queue revision and
        // receipt identity still fence later input in this owner.
        if stopped {
            controller.publications.publish(
                SessionEvent::new(
                    controller.observer.session_id().to_owned(),
                    forge_protocol::contract::SessionEventName::InputChanged,
                    crate::input::InputUpdate {
                        operation_id: Some(id.as_str().to_owned()),
                        revision: input.revision,
                        control_revision: input.control_revision,
                        suspended: input.suspended,
                        snapshot: Some(input.clone()),
                        ..Default::default()
                    },
                )?,
                Some(messages),
            )?;
        }
        messages
            .send_control_response(Response::success(
                request.id,
                cancel_receipt(id.as_str(), outcome, 0, 0, input),
            )?)
            .await?;
        return Ok(());
    }
    let result = execute_stop(controller, id, input, foreground, messages).await;
    let response = match result {
        Ok(result) => {
            let input = controller.coordinator.submissions.snapshot()?;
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
    input: crate::input::InputSnapshot,
) -> crate::protocol::input::CancelReceipt {
    use crate::protocol::input::{CancelReceipt, RestoredDraft, RestoredDraftId};
    let (restored_drafts, restored_draft_ids) = input
        .restored_stop_drafts(operation_id)
        .map(|draft| {
            (
                RestoredDraft {
                    text: draft.text.clone(),
                    attachments: draft.attachments.clone(),
                },
                RestoredDraftId {
                    id: draft.id.clone(),
                    revision: draft.revision,
                },
            )
        })
        .unzip();
    CancelReceipt {
        cancel_requested: true,
        command_id: operation_id.to_owned(),
        sequence,
        revision,
        outcome,
        input_control_revision: input.control_revision,
        input_control_operation_id: input.control_operation_id.clone(),
        input_suspended: input.suspended,
        input,
        restored_drafts,
        restored_draft_ids,
    }
}

/// Capture the foreground before validating the saved card so Stop cannot select a successor.
pub(super) fn thread_foreground(
    controller: &SessionController,
    change_input: Option<&str>,
) -> Result<Option<uuid::Uuid>> {
    let foreground = controller
        .observer
        .activity
        .read()
        .map_err(|_| crate::HarnessError::Poisoned("session activity lock poisoned"))?
        .foreground_id;
    if let (Some(_), Some(input)) = (foreground, change_input) {
        let presentation = controller
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?;
        if !presentation.unfinished_exchange().is_some_and(|exchange| {
            exchange.input_message_id.as_deref() == Some(input)
                && exchange.state() == crate::exchange::ExchangeState::Running
        }) {
            return Ok(None);
        }
    }
    Ok(foreground)
}

/// Stop the captured work while retaining the accepted input in the archived session.
pub(super) async fn stop_thread(
    controller: &SessionController,
    foreground: uuid::Uuid,
    messages: &MessageSender,
) -> Result<()> {
    execute_stop(
        controller,
        CommandId::new(uuid::Uuid::new_v4().to_string())?,
        CancelledInputPolicy::Retain,
        StopForeground::Exact(foreground),
        messages,
    )
    .await?;
    Ok(())
}

/// Commit a standard Stop through the exchange owner, including its foreground check.
async fn execute_stop(
    controller: &SessionController,
    id: CommandId,
    input: CancelledInputPolicy,
    foreground: StopForeground,
    messages: &MessageSender,
) -> std::result::Result<CommandResult, ExecuteCommandError> {
    controller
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
        .await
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
    use crate::protocol::input::InterruptReceipt;
    let response = if let Some(command) = command {
        match controller
            .exchange_owner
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
        let presentation = controller.presentation.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("session presentation lock poisoned")
        })?;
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
