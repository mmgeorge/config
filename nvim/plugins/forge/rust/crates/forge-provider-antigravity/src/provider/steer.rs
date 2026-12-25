//! Publish follow-up prompts and correlate each handoff with the preceding reply.

use super::{AcpBinding, AcpProvider};
use crate::input::user_text;
use agent_client_protocol::v1::schema as acp;
use forge_provider_api::session::{BindingId, SteeringRequest};
use forge_provider_api::{
    OperationContext, ProviderError, ProviderErrorKind, ProviderOperation, ProviderPhase,
};
use forge_provider_runtime::error::{failure, reject_before_send};
use std::sync::Arc;

impl AcpProvider {
    /// Deliver only negotiated steering into the exact invocation or report its disposition.
    async fn steer_session(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<forge_provider_api::session::SteeringAcceptance, ProviderError> {
        context.check_admission(ProviderOperation::TurnSteer)?;
        let thread = self.binding(binding, ProviderOperation::TurnSteer)?;
        let _steering = thread.steering.read().await;
        thread
            .native
            .callbacks()
            .ensure_admission(ProviderOperation::TurnSteer)?;
        if request.scope.thread_id != thread.binding.thread_id {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderErrorKind::WrongInvocation,
            ));
        }
        if !thread.native.callbacks().execution_started().await {
            return Err(ProviderError::InputNotConsumed(None));
        }
        let cancellation = thread
            .active_cancellation(&request.scope)
            .ok_or(ProviderError::InputNotConsumed(None))?;
        let text = user_text(&request.input);
        let mut rendered = forge_provider_api::forge::input_block(&request.input);
        rendered.push_str(&text);
        let receipt = request.source.receipt().cloned();
        let prompt = match crate::attachments::input(
            rendered,
            &request.attachments,
            thread.native.supports_images(),
        ) {
            Ok(prompt) => prompt,
            Err(error) => {
                let error = error.for_operation(ProviderOperation::TurnSteer);
                return Err(match &receipt {
                    Some(receipt) => reject_before_send(receipt, error).await,
                    None => ProviderError::InputNotConsumed(Some(Box::new(error))),
                });
            }
        };
        let covered = receipt
            .as_ref()
            .map(|receipt| {
                Ok::<_, ProviderError>(forge_provider_api::CoveredInput::new(
                    receipt.id().clone(),
                    receipt.attempt_id()?,
                ))
            })
            .transpose()?;
        if let Some(send) = &request.send
            && !covered.as_ref().is_some_and(|covered| {
                send.matches(
                    binding,
                    &request.scope,
                    covered.submission_id(),
                    covered.attempt_id(),
                )
            })
        {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderErrorKind::WrongInvocation,
            ));
        }
        // The steer's own reply can end the whole turn long after the agent accepts it, so a task
        // the turn joins owns the send. The task starts only once the turn holds its handle.
        let (admit, admitted) = tokio::sync::oneshot::channel();
        let (signal, acceptance) = tokio::sync::oneshot::channel();
        let task = tokio::spawn(finish_steer(
            SteerSend {
                thread: thread.clone(),
                scope: request.scope.clone(),
                parameters: acp::PromptRequest::new(
                    acp::SessionId::new(thread.native.session_id().as_str()),
                    prompt,
                ),
                receipt,
                send: request.send.clone(),
                cancellation,
                covered: covered.clone(),
                text,
            },
            admitted,
            signal,
        ));
        let registered = thread.with_active(&request.scope, |active| {
            active.steer_tasks.push(task);
        });
        if registered.is_none() {
            return Err(ProviderError::InputNotConsumed(None));
        }
        let _ = admit.send(());
        match acceptance.await {
            Ok(Ok(())) => {}
            Ok(Err(error)) => return Err(error),
            Err(source) => {
                return Err(
                    failure(ProviderOperation::TurnSteer, ProviderErrorKind::Transport)
                        .with_source(source),
                );
            }
        }
        Ok(match covered {
            Some(covered) => forge_provider_api::SteeringAcceptance::Tracked {
                submission_id: covered.submission_id().clone(),
            },
            None => forge_provider_api::SteeringAcceptance::Context,
        })
    }
}

/// A steer handed to the agent while a turn runs, and what its reply must record.
struct SteerSend {
    thread: Arc<AcpBinding>,
    scope: forge_provider_api::InvocationScope,
    parameters: acp::PromptRequest,
    receipt: Option<Arc<dyn forge_provider_api::submission::InputReceipt>>,
    send: Option<forge_provider_api::submission::SendReporter>,
    cancellation: Arc<crate::transport::PromptCancellation>,
    covered: Option<forge_provider_api::CoveredInput>,
    text: String,
}

/// Publish a steer, report its acceptance, then record its reply as a possible end of the turn.
///
/// Acceptance comes when the agent replies to the request the steer interrupted, which is how
/// Antigravity hands it the running turn. From then on the steer is queued for consumption: its
/// user message is placed where the agent starts answering it. Its own reply arrives when the
/// turn ends, and the turn joins this task before reading that reply.
async fn finish_steer(
    steer: SteerSend,
    admitted: tokio::sync::oneshot::Receiver<()>,
    acceptance: crate::input::AcceptanceSignal,
) {
    if admitted.await.is_err() {
        return;
    }
    let SteerSend {
        thread,
        scope,
        parameters,
        receipt,
        send,
        cancellation,
        covered,
        text,
    } = steer;
    let (signal, accepted) = tokio::sync::oneshot::channel();
    let submitted = thread.native.submit(
        crate::input::AcpSubmission::Steer,
        parameters,
        receipt,
        send.as_ref(),
        Some(&cancellation),
        Some(signal),
    );
    let forward = async {
        let result = accepted.await.unwrap_or_else(|_| {
            Err(failure(
                ProviderOperation::TurnSteer,
                ProviderErrorKind::Transport,
            ))
        });
        if result.is_ok()
            && let Some(covered) = &covered
        {
            thread
                .native
                .callbacks()
                .queue_steer_consumption(&scope, covered.submission_id().clone(), text.clone())
                .await;
        }
        let _ = acceptance.send(result);
    };
    let (response, ()) = tokio::join!(submitted, forward);
    let native_end = match response {
        Ok(native_end) => native_end,
        Err(error) => {
            if let Some(covered) = &covered {
                thread
                    .native
                    .callbacks()
                    .discard_steer_consumption(covered.submission_id())
                    .await;
            }
            if !matches!(error, ProviderError::InputNotConsumed(None)) {
                cancellation.seal();
                thread.native.callbacks().retain_failure(error).await;
            }
            return;
        }
    };
    thread.with_active(&scope, |active| {
        active.steering_end = Some(
            active
                .steering_end
                .map_or(native_end, |end| end.latest(native_end)),
        );
    });
    let Some(covered) = covered else {
        return;
    };
    let submission_id = covered.submission_id().clone();
    let consumed = if let Err(error) = thread.settlements.cover(&scope, covered) {
        Err(error)
    } else if matches!(
        native_end.outcome(),
        crate::transport::response::PromptOutcome::Completed(_)
    ) {
        // No reply boundary placed the steer yet, so its reply is the last point to place it.
        thread.native.callbacks().consume_steer(&submission_id).await
    } else {
        thread
            .native
            .callbacks()
            .discard_steer_consumption(&submission_id)
            .await;
        Ok(())
    };
    if let Err(error) = consumed {
        thread.native.callbacks().retain_failure(error).await;
    }
}

/// Join accepted steers whose replies are in, so their reply and coverage are recorded.
pub(super) async fn join_steer_tasks(
    thread: &AcpBinding,
    scope: &forge_provider_api::InvocationScope,
) {
    for task in thread.take_steer_tasks(scope) {
        let _ = task.await;
    }
}

pub(super) async fn turn_steer(
    adapter: &AcpProvider,
    context: OperationContext,
    binding: &BindingId,
    request: SteeringRequest,
) -> Result<forge_provider_api::SteeringAcceptance, ProviderError> {
    let provider = adapter.clone();
    let cleanup_provider = adapter.clone();
    let binding = binding.clone();
    let cleanup_binding = binding.clone();
    let payload = (binding.clone(), request.identity());
    let worker_context = context.clone();
    adapter
        .operations
        .steer
        .observe(
            context,
            ProviderOperation::TurnSteer,
            payload,
            async move {
                provider
                    .steer_session(worker_context, &binding, request)
                    .await
            },
            move |interruption| {
                cleanup_provider.interrupt_binding(
                    cleanup_binding,
                    ProviderOperation::TurnSteer,
                    interruption,
                    ProviderPhase::ReadingResult,
                )
            },
        )
        .await
}
