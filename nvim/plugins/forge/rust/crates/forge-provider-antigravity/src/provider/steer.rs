//! Publish follow-up prompts and correlate each handoff with the preceding reply.

use super::{AcpBinding, AntigravityProvider};
use crate::transport::PromptCancellation;
use crate::transport::response::NativePromptEnd;
use agent_client_protocol::v1::schema as acp;
use forge_provider_api::session::{BindingId, SteeringRequest};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure, reject_before_send};
use forge_provider_runtime::operations::without_cleanup;
use forge_provider_runtime::prompt::user_text;
use std::sync::Arc;

/// Stop signal of a running prompt with the steers that joined it.
#[derive(Clone, Default)]
pub(crate) struct SteeredPrompt {
    pub(super) cancellation: PromptCancellation,
    steers: Arc<std::sync::Mutex<Steers>>,
}

#[derive(Default)]
struct Steers {
    /// Accepted steers whose own reply, which may end the turn, is still outstanding.
    tasks: Vec<tokio::task::JoinHandle<()>>,
    end: Option<NativePromptEnd>,
}

impl SteeredPrompt {
    /// Join accepted steers whose replies are in, so their reply and coverage are recorded.
    pub(super) async fn join_steers(&self) {
        let tasks = std::mem::take(&mut self.steers.lock_unpoisoned().tasks);
        for task in tasks {
            let _ = task.await;
        }
    }

    /// Get the latest reply to a steer. Join the steers first, so no reply is missed.
    pub(super) fn steering_end(&self) -> Option<NativePromptEnd> {
        self.steers.lock_unpoisoned().end
    }

    fn record_end(&self, end: NativePromptEnd) {
        let mut steers = self.steers.lock_unpoisoned();
        steers.end = Some(steers.end.map_or(end, |previous| previous.latest(end)));
    }
}

impl AntigravityProvider {
    pub(super) async fn steer_turn(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<(), ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        let worker_context = context.clone();
        self.bindings
            .operations
            .run(
                context,
                ProviderOperation::TurnSteer,
                async move {
                    provider
                        .steer_session(worker_context, &binding, request)
                        .await
                },
                without_cleanup(
                    ProviderOperation::TurnSteer,
                    ProviderPhase::ReadingResult,
                    FailureDisposition::Uncertain,
                ),
            )
            .await
    }

    /// Deliver only negotiated steering into the exact invocation or report its disposition.
    async fn steer_session(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::TurnSteer)?;
        let thread = self.bindings.get(binding, ProviderOperation::TurnSteer)?;
        let _steering = thread.steering.read().await;
        thread
            .gate()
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
        let active = thread
            .prompt(&request.scope)
            .ok_or(ProviderError::InputNotConsumed(None))?;
        let text = user_text(&request.input);
        let mut rendered = forge_provider_api::forge::input_block(&request.input);
        rendered.push_str(&text);
        let receipt = request.receipt.clone();
        let prompt = match crate::attachments::input(
            rendered,
            &request.attachments,
            thread.native.supports_images(),
        ) {
            Ok(prompt) => prompt,
            Err(error) => {
                let error = error.for_operation(ProviderOperation::TurnSteer);
                return Err(reject_before_send(&receipt, error).await);
            }
        };
        let covered = request.covered_input(binding)?;
        // The steer's own reply can end the whole turn long after the agent accepts it, so a task
        // the turn joins owns the send. The turn joins its last steers under the write half of
        // `_steering`, so it cannot miss this handle.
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
                prompt: active.clone(),
                covered,
                text,
            },
            signal,
        ));
        active.steers.lock_unpoisoned().tasks.push(task);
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
        Ok(())
    }
}

/// A steer handed to the agent while a turn runs, and what its reply must record.
struct SteerSend {
    thread: Arc<AcpBinding>,
    scope: forge_provider_api::InvocationScope,
    parameters: acp::PromptRequest,
    receipt: Arc<dyn forge_provider_api::submission::InputReceipt>,
    send: Option<forge_provider_api::submission::SendReporter>,
    prompt: SteeredPrompt,
    covered: forge_provider_api::CoveredInput,
    text: String,
}

/// Publish a steer, report its acceptance, then record its reply as a possible end of the turn.
///
/// Acceptance comes when the agent replies to the request the steer interrupted, which is how
/// Antigravity hands it the running turn. From then on the steer is queued for consumption: its
/// user message is placed where the agent starts answering it. Its own reply arrives when the
/// turn ends, and the turn joins this task before reading that reply.
async fn finish_steer(steer: SteerSend, acceptance: crate::input::AcceptanceSignal) {
    let SteerSend {
        thread,
        scope,
        parameters,
        receipt,
        send,
        prompt,
        covered,
        text,
    } = steer;
    let (signal, accepted) = tokio::sync::oneshot::channel();
    let submitted = thread.native.submit(
        crate::input::AcpSubmission::Steer,
        parameters,
        receipt,
        send.as_ref(),
        Some(&prompt.cancellation),
        Some(signal),
    );
    let forward = async {
        let result = accepted.await.unwrap_or_else(|_| {
            Err(failure(
                ProviderOperation::TurnSteer,
                ProviderErrorKind::Transport,
            ))
        });
        if result.is_ok() {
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
            thread
                .native
                .callbacks()
                .discard_steer_consumption(covered.submission_id())
                .await;
            if !matches!(error, ProviderError::InputNotConsumed(None)) {
                prompt.cancellation.seal();
                thread.gate().retain_failure(error).await;
            }
            return;
        }
    };
    prompt.record_end(native_end);
    let submission_id = covered.submission_id().clone();
    let consumed = if let Err(error) = thread.settlements.cover(&scope, covered) {
        Err(error)
    } else if matches!(
        native_end.outcome(),
        crate::transport::response::PromptOutcome::Completed(_)
    ) {
        // No reply boundary placed the steer yet, so its reply is the last point to place it.
        thread
            .native
            .callbacks()
            .consume_steer(&submission_id)
            .await
    } else {
        thread
            .native
            .callbacks()
            .discard_steer_consumption(&submission_id)
            .await;
        Ok(())
    };
    if let Err(error) = consumed {
        thread.gate().retain_failure(error).await;
    }
}
