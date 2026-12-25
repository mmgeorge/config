//! Admit a root prompt and follow the native turn through settlement.

use super::configure::{configure_model, validate_configuration};
use super::history::history_tip;
use super::input::{InputSendContext, send_input, user_text};
use super::interrupt::{await_turn_end, repair_stopped_input, withdraw_unanswered_request};
use super::turn::{ActiveInvocation, ClaudeTurnDriver, collect_invocation, record_ledger_turn};
use super::{ClaudeBinding, ClaudeProvider};
use crate::transport::wire::stdin::UserInput;
use forge_provider_api::retained_operation::Interruption;
use forge_provider_api::session::{BindingId, InputAcceptance, PromptRequest};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::{
    LockUnpoisoned, failure, reject_before_send, with_cleanup,
};
use forge_provider_runtime::{pending_input::PendingInput, prompt::PromptAdmission};
use std::sync::Arc;
use tokio::sync::Mutex;

impl ClaudeProvider {
    pub(super) async fn start_turn(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<InputAcceptance, ProviderError> {
        let pending = self
            .pending_inputs
            .register_prompt(binding, &context, &request)?;
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let binding = binding.clone();
        let cleanup_binding = binding.clone();
        let scope = request.scope.clone();
        let payload = (binding.clone(), request.identity());
        let worker_context = context.clone();
        self.operations
            .submit
            .observe(
                context,
                ProviderOperation::TurnStart,
                payload,
                async move {
                    provider
                        .submit(worker_context, &binding, request, pending)
                        .await
                },
                move |interruption| {
                    Interruption::new(
                        interruption.failure(
                            ProviderOperation::TurnStart,
                            ProviderPhase::Dispatch,
                            FailureDisposition::Uncertain,
                        ),
                        async move {
                            cleanup_provider
                                .collect_interrupted_input(&cleanup_binding, scope)
                                .await
                        },
                    )
                },
            )
            .await
    }

    /// Install exact invocation collection ownership before submitting native input.
    async fn submit(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
        pending: PendingInput,
    ) -> Result<InputAcceptance, ProviderError> {
        context.check_admission(ProviderOperation::TurnStart)?;
        let bound = self.binding(binding, ProviderOperation::TurnStart)?;
        bound
            .events
            .ensure_admission(ProviderOperation::TurnStart)?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        if bound.has_active_prompt() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::ExecutionActive,
            ));
        }
        let operation = pending.lock_prompt(&bound.operation).await?;
        bound.sink.check()?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        context.check_admission(ProviderOperation::TurnStart)?;
        bound
            .events
            .ensure_admission(ProviderOperation::TurnStart)?;
        forge_provider_runtime::prompt::validate_binding(&request, binding, &bound.binding.thread_id)?;
        validate_configuration(&request.configuration.model, &request.configuration.access)?;
        let (admission, scope, task) = {
            let mut active = bound.active.lock_unpoisoned();
            pending.check_admission(ProviderOperation::TurnStart)?;
            context.check_admission(ProviderOperation::TurnStart)?;
            if active.is_some() {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderErrorKind::ExecutionActive,
                ));
            }
            bound
                .settlements
                .reserve(&request.scope, request.input_coverage())?;
            *active = Some(ActiveInvocation {
                scope: request.scope.clone(),
                cancellation: tokio_util::sync::CancellationToken::new(),
                task: None,
            });
            let scope = request.scope.clone();
            let address = forge_provider_api::TurnAddress {
                scope: scope.clone(),
                thread_id: request.thread_id.clone(),
                turn_id: request.turn_id.clone(),
            };
            let (admission, invocation) = PromptAdmission::new(request);
            let driver = Arc::new(ClaudeTurnDriver {
                bound: bound.clone(),
                scope: scope.clone(),
                invocation: Mutex::new(Some(invocation)),
            });
            let task = Arc::new(forge_provider_runtime::turn_runner::RetainedTurn::spawn(
                driver,
                bound.sink.invocation_sink(&scope)?,
                address,
            )?);
            active.as_mut().expect("active execution inserted").task = Some(task.clone());
            (admission, scope, task)
        };
        let collected_binding = bound.clone();
        let started_turn = task.clone();
        tokio::spawn(async move {
            collect_invocation(collected_binding, scope, task).await;
        });
        admission.accept(&pending, &started_turn, operation).await
    }
}

pub(super) async fn run_prompt(
    bound: Arc<ClaudeBinding>,
    request: PromptRequest,
    accepted: tokio::sync::oneshot::Sender<Result<InputAcceptance, ProviderError>>,
    start: forge_provider_api::NativeTurnStart,
) -> Result<forge_provider_api::TurnResult, ProviderError> {
    let mut accepted = Some(accepted);
    let result = async {
        let cancellation = bound
            .active
            .lock_unpoisoned()
            .as_ref()
            .filter(|active| active.scope == request.scope)
            .map(|active| active.cancellation.clone())
            .ok_or_else(|| {
                failure(
                    ProviderOperation::TurnStart,
                    ProviderErrorKind::WrongInvocation,
                )
            })?;
        let send_permission = tokio::select! {
            biased;
            _ = cancellation.cancelled() => Err(ProviderError::Cancelled),
            result = request.turn_guard.before_send(&request.scope) => result,
        };
        if let Err(error) = send_permission {
            return Err(bound.settlements.reject_unsent(&request, error).await);
        }
        if !bound.events.is_admitting() || cancellation.is_cancelled() {
            return Err(bound.settlements.reject_unsent(&request, ProviderError::Cancelled).await);
        }
        let admission = bound.operation.lock().await;
        bound.sink.check()?;
        if let Err(error) =
            withdraw_unanswered_request(&bound, ProviderOperation::TurnStart).await
        {
            return Err(reject_before_send(&request.receipt, error).await);
        }
        if bound.events.replace_host_tools(request.tools.clone())
            && let Err(error) = bound.thread.host_tools_changed().await
        {
            return Err(reject_before_send(&request.receipt, error).await);
        }
        if let Err(error) = configure_model(
            &bound,
            &request.configuration.model,
            request.execution,
        )
        .await
        {
            let error = error.for_operation(ProviderOperation::TurnStart);
            if matches!(&error, ProviderError::Failure { failure, .. } if failure.disposition() == FailureDisposition::Invalidated)
            {
                bound.invalidate(error.clone()).await;
            }
            return Err(reject_before_send(&request.receipt, error).await);
        }
        if !bound.events.instructions_initialized().await {
            let workspace = bound.thread.workspace().await;
            let paths = bound
                .thread
                .instruction_sources(&cancellation)
                .await;
            bound.events.initialize_instructions(paths, &workspace).await;
        }
        let event_sink = bound.sink.invocation_sink(&request.scope)?;
        let address = forge_provider_api::TurnAddress {
            scope: request.scope.clone(),
            thread_id: request.thread_id.clone(),
            turn_id: request.turn_id.clone(),
        };
        let native_agents = bound.selection.lock().await.native_agents;
        let mut overrides = request.configuration.agent_overrides.clone();
        if native_agents && !overrides.is_empty() {
            let agents = bound.thread.agents().await.unwrap_or_default();
            let roles = super::catalog::invocation_roles(&agents);
            overrides.retain(|name, preference| {
                preference.source.is_none() && roles.contains(name.as_str())
            });
        } else {
            overrides.clear();
        }
        let turn_end = match bound
            .events
            .begin_turn(
                event_sink,
                address,
                request.permissions.clone(),
                request.provider_tools.clone(),
                start,
                native_agents,
                overrides,
            )
            .await
        {
            Ok(turn_end) => turn_end,
            Err(error) => {
                let error = if cancellation.is_cancelled() {
                    ProviderError::Cancelled
                } else {
                    error
                };
                return Err(bound.settlements.reject_unsent(&request, error).await);
            }
        };
        if cancellation.is_cancelled() || !bound.events.is_admitting() {
            bound.events.finish(forge_provider_api::turn::TurnOutcome::Interrupted).await?;
            return Err(bound.settlements.reject_unsent(&request, ProviderError::Cancelled).await);
        }
        let prompt_uuid = uuid::Uuid::new_v4().to_string();
        let content = crate::transport::wire::content::input_blocks(prompt_texts(&request), &request.attachments);
        let input = if is_compact_command(&request) {
            UserInput::command(prompt_uuid.clone(), "/compact")
        } else {
            UserInput::composed(prompt_uuid.clone(), content)
        };
        let follows = history_tip(&bound).await;
        let mut command_state = bound.events.track_command(&prompt_uuid, true).await?;
        let receipt = request.receipt.clone();
        if let Err(error) = send_input(
            &bound,
            ProviderOperation::TurnStart,
            input,
            Some(&receipt),
            InputSendContext {
                send: Some(&request.send),
                cancellation: &cancellation,
            },
            &mut command_state,
        )
        .await
        {
            bound.invalidate(error.clone()).await;
            let finished = bound
                .events
                .finish(forge_provider_api::turn::TurnOutcome::Interrupted)
                .await;
            return Err(match finished {
                Ok(()) => error,
                Err(cleanup) => with_cleanup(error, vec![cleanup]),
            });
        }
        // Let a fork read the native transcript while the accepted turn continues.
        drop(admission);
        if let Some(sender) = accepted.take() {
            let _ = sender.send(Ok(InputAcceptance {
                submission_id: request.submission_id.clone(),
            }));
        }
        let end = await_turn_end(&bound, &request.scope, &cancellation, follows.as_deref(), turn_end)
            .await?;
        let _operation = bound.operation.lock().await;
        let _steering_boundary = bound.steering.write().await;
        let repaired = repair_stopped_input(&bound, &end).await?;
        if end.outcome == forge_provider_api::turn::TurnOutcome::Interrupted
            && !bound.events.execution_started().await
        {
            bound.events.finish(end.outcome).await?;
            // The turn produced nothing, but a prompt the CLI started is a user entry in its
            // history, which the next prompt must not follow.
            if end.unanswered {
                bound.thread.mark_history_written();
                if !repaired {
                    record_ledger_turn(&bound, &end, follows, true).await;
                }
            }
            return Err(ProviderError::Cancelled);
        }
        bound.thread.mark_history_written();
        bound.events.record_native_start(end.completed_at_ms).await?;
        // The `result` already ended the turn, so its reply is classified before the optional
        // context query, which an interrupt or its deadline abandons.
        let native_tool_waits = bound.events.take_native_tool_waits().await;
        bound.events.finish(end.outcome).await?;
        if !bound.thread.is_closed().await
            && let Some(usage) = bound.thread.context_usage(&cancellation).await
        {
            bound.events.publish_context_usage(usage).await?;
        }
        let unanswered = end.outcome == forge_provider_api::turn::TurnOutcome::Interrupted
            && (end.unanswered || end.checkpoint.is_none());
        if !repaired || end.checkpoint.is_some() {
            record_ledger_turn(&bound, &end, follows, unanswered && !repaired).await;
        }
        let checkpoint = end
            .checkpoint
            .clone()
            .map(forge_provider_api::CheckpointId::new)
            .transpose()
            .map_err(|error| failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol).with_source(error))?;
        forge_provider_api::TurnResult::new(
            end.outcome,
            end.completed_at_ms,
            end.duration_ms,
            bound.settlements.coverage(&request.scope)?,
            Vec::new(),
            checkpoint,
        )
        .map(|result| {
            result
                .with_native_tool_waits(native_tool_waits)
                .with_failure_message(end.failure_message)
        })
        .map_err(|error| failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol).with_source(error))
    }
    .await;
    match result {
        Ok(result) => Ok(result),
        Err(error) => {
            let mut error = error;
            if bound.events.has_active_work().await {
                bound.events.revoke_callbacks().await;
                if let Err(cleanup) = bound
                    .events
                    .finish(forge_provider_api::turn::TurnOutcome::Interrupted)
                    .await
                {
                    error = with_cleanup(error, vec![cleanup]);
                }
            }
            if let Some(sender) = accepted.take() {
                let _ = sender.send(Err(error.clone()));
            }
            Err(error)
        }
    }
}

/// Report whether the input is exactly the native `/compact` command.
fn is_compact_command(request: &PromptRequest) -> bool {
    request.recovered_inputs.is_empty()
        && request.attachments.is_empty()
        && matches!(
            request.input.kind(),
            forge_provider_api::forge::TurnKind::UserMessage {
                input: forge_provider_api::PromptInput::Text(text)
            } if text == "/compact"
        )
}

/// Order the prompt's text parts: the turn's `<forge>` block, each earlier input after its own
/// marker block, then the user's own words.
///
/// Claude has no developer channel during a thread, so the block starts the user message, as
/// the open-time system prompt explains. Empty parts are left out.
fn prompt_texts(request: &PromptRequest) -> Vec<String> {
    let mut texts = vec![request.user_message_block()];
    for (index, recovered) in request.recovered_inputs.iter().enumerate() {
        texts.push(recovered.block(index + 1));
        for attachment in recovered.attachments.iter() {
            texts.push(attachment.context.clone());
        }
        texts.push(user_text(&recovered.input));
    }
    texts.push(user_text(&request.input));
    texts.retain(|text| !text.is_empty());
    texts
}
