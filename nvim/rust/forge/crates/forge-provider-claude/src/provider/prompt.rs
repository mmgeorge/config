//! Admit a root prompt and follow the native turn through settlement.

use super::configure::{configure_model, validate_configuration};
use super::error::unanswered_interrupt;
use super::history::{history_tip, reconcile_or_release_stopped_input};
use super::input::{DeliveryTurn, deliver_input, user_text};
use super::interrupt::{INTERRUPT_GRACE, withdraw_unanswered_request};
use super::operation::OperationRecord;
use super::turn::{
    ActiveExecution, ClaudeTurnDriver, PromptInvocation, collect_invocation, covered_inputs,
    record_ledger_turn,
};
use super::{ClaudeBinding, ClaudeProvider};
use crate::recovery::RepairIntent;
use crate::transport::wire::stdin::UserInput;
use forge_provider_api::retained_operation::Interruption;
use forge_provider_api::session::{BindingId, InputAcceptance, PromptRequest};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailureKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::{
    LockUnpoisoned, failure, reject_before_dispatch, with_cleanup,
};
use forge_provider_runtime::pending_input::PendingInput;
use std::sync::Arc;
use tokio::sync::Mutex;

impl ClaudeProvider {
    pub(super) async fn start_turn(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<InputAcceptance, ProviderError> {
        request.validate_turn_identity()?;
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let binding = binding.clone();
        let cleanup_binding = binding.clone();
        let scope = request.scope.clone();
        let payload = (binding.clone(), request.identity());
        let worker_context = context.clone();
        let pending = self.pending_inputs.register(&binding, &scope, context.id());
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
        let session = self.binding(binding, ProviderOperation::TurnStart)?;
        session
            .state
            .ensure_admission(ProviderOperation::TurnStart)?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        if session.has_active_prompt() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::ExecutionActive,
            ));
        }
        let admission = tokio::select! {
            biased;
            _ = pending.cancelled() => return Err(pending.check_admission(ProviderOperation::TurnStart).expect_err("sticky pending prevention rejects admission")),
            admission = session.operation.lock() => admission,
        };
        session.sink.check()?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        context.check_admission(ProviderOperation::TurnStart)?;
        session
            .state
            .ensure_admission(ProviderOperation::TurnStart)?;
        if request.scope.thread_id != session.owner
            || request.receipt.id() != &request.submission_id
            || request.receipt.attempt_id()? != request.attempt_id
            || !request.dispatch.matches(
                binding,
                &request.scope,
                &request.submission_id,
                &request.attempt_id,
            )
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        validate_configuration(&request.configuration.model, &request.configuration.access)?;
        let (acceptance, scope, task, started) = {
            let mut active = session.active.lock_unpoisoned();
            pending.check_admission(ProviderOperation::TurnStart)?;
            context.check_admission(ProviderOperation::TurnStart)?;
            if active.is_some() {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::ExecutionActive,
                ));
            }
            {
                let mut settlements = session.settlements.lock_unpoisoned();
                if settlements.contains_key(&request.scope) {
                    return Err(failure(
                        ProviderOperation::TurnStart,
                        ProviderFailureKind::WrongInvocation,
                    ));
                }
                settlements.insert(request.scope.clone(), Arc::new(OperationRecord::new()));
            }
            session
                .covered_inputs
                .lock_unpoisoned()
                .insert(request.scope.clone(), request.input_coverage());
            *active = Some(ActiveExecution {
                scope: request.scope.clone(),
                cancelled: false,
                cancellation: tokio_util::sync::CancellationToken::new(),
                task: None,
            });
            let (started, start) = tokio::sync::oneshot::channel();
            let (accepted, acceptance) = tokio::sync::oneshot::channel();
            let scope = request.scope.clone();
            let address = forge_provider_api::TurnAddress {
                scope: scope.clone(),
                thread_id: request.thread_id.clone(),
                turn_id: request.turn_id.clone(),
            };
            let driver = Arc::new(ClaudeTurnDriver {
                session: session.clone(),
                scope: scope.clone(),
                invocation: Mutex::new(Some(PromptInvocation {
                    request,
                    accepted,
                    admission: start,
                })),
            });
            let task = Arc::new(forge_provider_runtime::turn_runner::RetainedTurn::spawn(
                driver,
                session.sink.invocation_sink(&scope)?,
                address,
            )?);
            active.as_mut().expect("active execution inserted").task = Some(task.clone());
            (acceptance, scope, task, started)
        };
        let collected_session = session.clone();
        let started_turn = task.clone();
        tokio::spawn(async move {
            collect_invocation(collected_session, scope, task).await;
        });
        pending.registered();
        let _ = started.send(());
        drop(admission);
        let accepted = match acceptance.await {
            Ok(result) => result?,
            Err(_) => {
                started_turn.started().await?;
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Transport,
                ));
            }
        };
        started_turn.started().await?;
        Ok(accepted)
    }
}

pub(super) async fn run_prompt(
    session: Arc<ClaudeBinding>,
    request: PromptRequest,
    accepted: tokio::sync::oneshot::Sender<Result<InputAcceptance, ProviderError>>,
    start: forge_provider_api::NativeTurnStart,
) -> Result<forge_provider_api::TurnResult, ProviderError> {
    let mut accepted = Some(accepted);
    let result = async {
        let cancellation = session
            .active
            .lock_unpoisoned()
            .as_ref()
            .filter(|active| active.scope == request.scope)
            .map(|active| active.cancellation.clone())
            .ok_or_else(|| {
                failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::WrongInvocation,
                )
            })?;
        let reject = |session: &Arc<ClaudeBinding>, request: &PromptRequest| {
            let session = session.clone();
            let entry = (
                request.scope.clone(),
                request.submission_id.clone(),
                request.attempt_id.clone(),
            );
            async move { session.rejected_inputs.lock().await.push(entry) }
        };
        let preparation = tokio::select! {
            biased;
            _ = cancellation.cancelled() => Err(ProviderError::Cancelled),
            result = request.turn_control.before_send(&request.scope) => result,
        };
        if let Err(error) = preparation {
            reject(&session, &request).await;
            return Err(reject_before_dispatch(&request.receipt, error).await);
        }
        if !session.state.is_admitting() || cancellation.is_cancelled() {
            reject(&session, &request).await;
            return Err(reject_before_dispatch(&request.receipt, ProviderError::Cancelled).await);
        }
        let admission = session.operation.lock().await;
        session.sink.check()?;
        if let Err(error) =
            withdraw_unanswered_request(&session, ProviderOperation::TurnStart).await
        {
            return Err(reject_before_dispatch(&request.receipt, error).await);
        }
        if session.state.replace_host_tools(request.tools.clone())
            && let Err(error) = session.conversation.host_tools_changed().await
        {
            return Err(reject_before_dispatch(&request.receipt, error).await);
        }
        if let Err(error) = configure_model(
            &session,
            &request.configuration.model,
            request.execution,
        )
        .await
        {
            let error = error.for_operation(ProviderOperation::TurnStart);
            if matches!(&error, ProviderError::Failure { failure, .. } if failure.disposition() == FailureDisposition::Invalidated)
            {
                session.invalidate(error.clone()).await;
            }
            return Err(reject_before_dispatch(&request.receipt, error).await);
        }
        *session.native_model.lock().await = request.configuration.model.clone();
        if !session.state.instructions_initialized().await {
            let workspace = session.conversation.workspace().await;
            let paths = session
                .conversation
                .instruction_sources(&cancellation)
                .await;
            session.state.initialize_instructions(paths, &workspace).await;
        }
        let event_sink = session.sink.invocation_sink(&request.scope)?;
        let address = forge_provider_api::TurnAddress {
            scope: request.scope.clone(),
            thread_id: request.thread_id.clone(),
            turn_id: request.turn_id.clone(),
        };
        let native_agents = session.selection.lock().await.native_agents;
        let mut overrides = request.configuration.agent_overrides.clone();
        if native_agents && !overrides.is_empty() {
            let agents = session.conversation.agents().await.unwrap_or_default();
            let roles = super::catalog::invocation_roles(&agents);
            overrides.retain(|name, preference| {
                preference.source.is_none() && roles.contains(name.as_str())
            });
        } else {
            overrides.clear();
        }
        let turn_end = match session
            .state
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
                reject(&session, &request).await;
                return Err(reject_before_dispatch(&request.receipt, error).await);
            }
        };
        if cancellation.is_cancelled() || !session.state.is_admitting() {
            session.state.finish(forge_provider_api::turn::TurnOutcome::Interrupted).await?;
            reject(&session, &request).await;
            return Err(reject_before_dispatch(&request.receipt, ProviderError::Cancelled).await);
        }
        let prompt_uuid = uuid::Uuid::new_v4().to_string();
        let content = crate::transport::conversation::input_blocks(prompt_texts(&request), &request.attachments);
        let input = if is_compact_command(&request) {
            UserInput::command(prompt_uuid.clone(), "/compact")
        } else {
            UserInput::composed(prompt_uuid.clone(), content)
        };
        let follows = history_tip(&session).await;
        let mut observer = session.state.track_command(&prompt_uuid, true).await?;
        let session_id = session.conversation.id().to_owned();
        let receipt = request.receipt.clone();
        if let Err(error) = deliver_input(
            &session,
            ProviderOperation::TurnStart,
            input,
            &session_id,
            Some(&receipt),
            DeliveryTurn {
                dispatch: Some(&request.dispatch),
                cancellation: &cancellation,
            },
            &mut observer,
        )
        .await
        {
            session.invalidate(error.clone()).await;
            let finished = session
                .state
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
        tokio::pin!(turn_end);
        let end = tokio::select! {
            biased;
            end = &mut turn_end => end,
            _ = cancellation.cancelled() => {
                let _operation = session.operation.lock().await;
                session.state.mark_interrupting(&request.scope).await;
                if let Some(journal) = session.repair.as_ref() {
                    let _steering = session.steering.write().await;
                    let commands = session.state.interrupt_commands(&request.scope).await;
                    if !commands.is_empty() {
                        let intent = RepairIntent {
                            scope: request.scope.clone(),
                            unanswered: false,
                            inputs: commands.iter().map(|command| uuid::Uuid::parse_str(command))
                                .collect::<Result<_, _>>().map_err(|error| crate::recovery::failure(ProviderOperation::TurnInterrupt, error.into()))?,
                            retained: follows.as_deref().and_then(|id| uuid::Uuid::parse_str(id).ok()),
                        };
                        journal.save(&intent).map_err(|error| crate::recovery::failure(ProviderOperation::TurnInterrupt, error))?;
                    }
                }
                let interrupted = async {
                    if let Err(error) = session.conversation.interrupt().await {
                        session.invalidate(error).await;
                    }
                    (&mut turn_end).await
                };
                match tokio::time::timeout(INTERRUPT_GRACE, interrupted).await {
                    Ok(end) => end,
                    Err(_) => {
                        // A CLI that neither answers the interrupt nor ends its turn is wedged;
                        // invalidating the binding ends the turn so Harness can restart it.
                        session.invalidate(unanswered_interrupt()).await;
                        turn_end.await
                    }
                }
            }
        };
        let end = match end {
            Ok(Ok(end)) => end,
            Ok(Err(error)) => return Err(error),
            Err(_) => {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Transport,
                ));
            }
        };
        let _operation = session.operation.lock().await;
        let _steering_boundary = session.steering.write().await;
        let repaired = if let Some(journal) = session.repair.as_ref()
            && let Some(mut intent) = journal.load().map_err(|error| crate::recovery::failure(ProviderOperation::TurnInterrupt, error))?
        {
            if end.outcome == forge_provider_api::turn::TurnOutcome::Interrupted && end.unanswered {
                intent.unanswered = true;
                if let Some(checkpoint) = end.checkpoint.as_deref() {
                    intent.retained = uuid::Uuid::parse_str(checkpoint).ok();
                }
                journal.save(&intent).map_err(|error| crate::recovery::failure(ProviderOperation::TurnInterrupt, error))?;
                if let Err(error) = reconcile_or_release_stopped_input(
                    &session.conversation, journal, ProviderOperation::TurnInterrupt,
                ).await {
                    session.invalidate(error.clone()).await;
                    return Err(error);
                }
                true
            } else {
                journal.clear().map_err(|error| crate::recovery::failure(ProviderOperation::TurnInterrupt, error))?;
                false
            }
        } else {
            false
        };
        if end.outcome == forge_provider_api::turn::TurnOutcome::Interrupted
            && !session.state.execution_started().await
        {
            session.state.finish(end.outcome).await?;
            // The turn produced nothing, but a prompt the CLI started is a user entry in its
            // history, which the next prompt must not follow.
            if end.unanswered {
                session.conversation.observe_turn();
                if !repaired {
                    record_ledger_turn(&session, &end, follows, true).await;
                }
            }
            return Err(ProviderError::Cancelled);
        }
        session.conversation.observe_turn();
        session.state.observe_native_start(end.completed_at_ms).await?;
        // The `result` already ended the turn, so its reply is classified before the optional
        // context query, which an interrupt or its deadline abandons.
        let native_tool_waits = session.state.take_native_tool_waits().await;
        session.state.finish(end.outcome).await?;
        if !session.conversation.is_closed().await
            && let Some(usage) = session.conversation.context_usage(&cancellation).await
        {
            session.state.publish_context_usage(usage).await?;
        }
        let _ = session.state.take_completion().await;
        let unanswered = end.outcome == forge_provider_api::turn::TurnOutcome::Interrupted
            && (end.unanswered || end.checkpoint.is_none());
        if !repaired || end.checkpoint.is_some() {
            record_ledger_turn(&session, &end, follows, unanswered && !repaired).await;
        }
        let checkpoint = end
            .checkpoint
            .clone()
            .map(forge_provider_api::CheckpointId::new)
            .transpose()
            .map_err(|error| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol).with_source(error))?;
        forge_provider_api::TurnResult::new(
            end.outcome,
            end.completed_at_ms,
            end.duration_ms,
            covered_inputs(&session, &request.scope)?,
            Vec::new(),
            checkpoint,
        )
        .map(|result| {
            result
                .with_native_tool_waits(native_tool_waits)
                .with_failure_message(end.failure_message)
        })
        .map_err(|error| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol).with_source(error))
    }
    .await;
    match result {
        Ok(result) => Ok(result),
        Err(error) => {
            let mut error = error;
            if session.state.has_active_work().await {
                session.state.revoke_callbacks().await;
                if let Err(cleanup) = session
                    .state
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
/// Claude has no mid-conversation developer channel, so the block starts the user message, as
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
