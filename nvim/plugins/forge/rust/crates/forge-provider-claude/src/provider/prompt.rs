//! Send a root prompt and follow its native turn to the end.

use super::ClaudeBinding;
use super::configure::configure_model;
use super::history::history_tip;
use super::input::{InputSendContext, send_input};
use super::interrupt::{await_turn_end, repair_stopped_input, withdraw_unanswered_request};
use super::session::record_ledger_turn;
use crate::transport::wire::stdin::UserInput;
use forge_provider_api::session::PromptRequest;
use forge_provider_api::{FailureDisposition, ProviderError, ProviderErrorKind, ProviderOperation};
use forge_provider_runtime::error::{failure, reject_before_send};
use forge_provider_runtime::prompt::{PromptAcceptance, user_text};
use tokio_util::sync::CancellationToken;

/// Send the prompt, report its acceptance, and record the turn it ran in the binding's history.
pub(super) async fn run_prompt(
    bound: &ClaudeBinding,
    cancellation: &CancellationToken,
    request: PromptRequest,
    acceptance: &mut PromptAcceptance,
    start: forge_provider_api::NativeTurnStart,
) -> Result<forge_provider_api::TurnResult, ProviderError> {
    let result = async {
        bound.admit_prompt(&request, cancellation).await?;
        let admission = bound.operation.lock().await;
        bound.sink.check()?;
        if let Err(error) =
            withdraw_unanswered_request(bound, ProviderOperation::TurnStart).await
        {
            return Err(reject_before_send(&request.receipt, error).await);
        }
        if bound.native.events.replace_host_tools(request.tools.clone())
            && let Err(error) = bound.native.thread.host_tools_changed().await
        {
            return Err(reject_before_send(&request.receipt, error).await);
        }
        if let Err(error) = configure_model(
            bound,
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
        if !bound.native.events.instructions_initialized().await {
            let workspace = bound.native.thread.workspace().await;
            let paths = bound
                .native
                .thread
                .instruction_sources(cancellation)
                .await;
            bound.native.events.initialize_instructions(paths, &workspace).await;
        }
        let event_sink = bound.sink.invocation_sink(&request.scope)?;
        let address = forge_provider_api::TurnAddress {
            scope: request.scope.clone(),
            thread_id: request.thread_id.clone(),
            turn_id: request.turn_id.clone(),
        };
        let native_agents = bound.native.selection.lock().await.native_agents;
        let mut overrides = request.configuration.agent_overrides.clone();
        if native_agents && !overrides.is_empty() {
            let agents = bound.native.thread.agents().await.unwrap_or_default();
            let roles = super::catalog::invocation_roles(&agents);
            overrides.retain(|name, preference| {
                preference.source.is_none() && roles.contains(name.as_str())
            });
        } else {
            overrides.clear();
        }
        let turn_end = match bound
            .native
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
                return Err(reject_before_send(&request.receipt, error).await);
            }
        };
        if cancellation.is_cancelled() || !bound.gate().is_admitting() {
            bound.native.events.finish(forge_provider_api::turn::TurnOutcome::Interrupted).await?;
            return Err(reject_before_send(&request.receipt, ProviderError::Cancelled).await);
        }
        let prompt_uuid = uuid::Uuid::new_v4().to_string();
        let content = crate::transport::wire::content::input_blocks(prompt_texts(&request), &request.attachments);
        let input = if is_compact_command(&request) {
            UserInput::command(prompt_uuid.clone(), "/compact")
        } else {
            UserInput::composed(prompt_uuid.clone(), content)
        };
        let follows = history_tip(bound).await;
        let mut command_state = bound.native.events.track_command(&prompt_uuid, true).await?;
        let receipt = request.receipt.clone();
        if let Err(error) = send_input(
            bound,
            ProviderOperation::TurnStart,
            input,
            &receipt,
            InputSendContext {
                send: Some(&request.send),
                cancellation,
            },
            &mut command_state,
        )
        .await
        {
            bound.invalidate(error.clone()).await;
            let finished = bound
                .native
                .events
                .finish(forge_provider_api::turn::TurnOutcome::Interrupted)
                .await;
            return Err(match finished {
                Ok(()) => error,
                Err(cleanup) => error.with_secondary(cleanup),
            });
        }
        // Let a fork read the native transcript while the accepted turn continues.
        drop(admission);
        acceptance.accept();
        let end = await_turn_end(bound, &request.scope, cancellation, follows.as_deref(), turn_end)
            .await?;
        let _operation = bound.operation.lock().await;
        let _steering_boundary = bound.steering.write().await;
        let repaired = repair_stopped_input(bound, &end).await?;
        if end.outcome == forge_provider_api::turn::TurnOutcome::Interrupted
            && !bound.native.events.execution_started().await
        {
            bound.native.events.finish(end.outcome).await?;
            // The turn produced nothing, but a prompt the CLI started is a user entry in its
            // history, which the next prompt must not follow.
            if end.unanswered {
                bound.native.thread.mark_history_written();
                if !repaired {
                    record_ledger_turn(bound, &end, follows, true).await;
                }
            }
            return Err(ProviderError::Cancelled);
        }
        bound.native.thread.mark_history_written();
        bound.native.events.record_native_start(end.completed_at_ms).await?;
        // The `result` already ended the turn, so its reply is classified before the optional
        // context query, which an interrupt or its deadline abandons.
        let native_tool_waits = bound.native.events.take_native_tool_waits().await;
        bound.native.events.finish(end.outcome).await?;
        if !bound.native.thread.is_closed().await
            && let Some(usage) = bound.native.thread.context_usage(cancellation).await
        {
            bound.native.events.publish_context_usage(usage).await?;
        }
        let unanswered = end.outcome == forge_provider_api::turn::TurnOutcome::Interrupted
            && (end.unanswered || end.checkpoint.is_none());
        if !repaired || end.checkpoint.is_some() {
            record_ledger_turn(bound, &end, follows, unanswered && !repaired).await;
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
            if bound.gate().has_active_turn().await {
                bound.gate().revoke_callbacks().await;
                if let Err(cleanup) = bound
                    .native
                    .events
                    .finish(forge_provider_api::turn::TurnOutcome::Interrupted)
                    .await
                {
                    error = error.with_secondary(cleanup);
                }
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
