//! Hand initial input from the admission owner to an installed native worker.

use crate::{error::failure, pending_input::PendingInput, turn_runner::RetainedTurn};
use forge_provider_api::{
    BindingId, PromptInput, PromptRequest, ProviderError, ProviderErrorKind, ProviderOperation,
    ThreadId, forge::TurnInput,
};
use tokio::sync::{Mutex, MutexGuard, oneshot};

/// Hold the gate and acknowledgement while a native collector is installed.
pub struct PromptAdmission {
    start: oneshot::Sender<()>,
    acceptance: oneshot::Receiver<Result<(), ProviderError>>,
}

impl PromptAdmission {
    /// Pair the admission owner with the single-use request the native worker takes.
    pub fn new(request: PromptRequest) -> (Self, PromptInvocation) {
        let (start, admission) = oneshot::channel();
        let (accepted, acceptance) = oneshot::channel();
        (
            Self { start, acceptance },
            PromptInvocation {
                request,
                acceptance: PromptAcceptance(Some(accepted)),
                admission,
            },
        )
    }

    /// Let the prompt run now that its collector is installed, then wait for it to be accepted and
    /// to start.
    pub async fn accept(
        self,
        pending: &PendingInput,
        task: &RetainedTurn,
        operation: MutexGuard<'_, ()>,
    ) -> Result<(), ProviderError> {
        pending.registered();
        let _ = self.start.send(());
        drop(operation);
        match self.acceptance.await {
            Ok(result) => result?,
            Err(source) => {
                task.started().await?;
                return Err(
                    failure(ProviderOperation::TurnStart, ProviderErrorKind::Transport)
                        .with_source(source),
                );
            }
        }
        task.started().await
    }
}

/// Report once whether the provider accepted the prompt.
pub struct PromptAcceptance(Option<oneshot::Sender<Result<(), ProviderError>>>);

impl PromptAcceptance {
    /// Report that the provider took the input.
    pub fn accept(&mut self) {
        self.report(Ok(()));
    }

    /// Report the failure of a prompt that was never accepted.
    pub(crate) fn reject(&mut self, error: &ProviderError) {
        self.report(Err(error.clone()));
    }

    fn report(&mut self, acceptance: Result<(), ProviderError>) {
        if let Some(sender) = self.0.take() {
            let _ = sender.send(acceptance);
        }
    }
}

/// Carry the original request and acceptance sender until the owner allows native dispatch.
pub struct PromptInvocation {
    request: PromptRequest,
    acceptance: PromptAcceptance,
    admission: oneshot::Receiver<()>,
}

impl PromptInvocation {
    /// Consume the one pending request after its admission owner publishes collector handoff.
    pub async fn receive(
        pending: &Mutex<Option<Self>>,
    ) -> Result<(PromptRequest, PromptAcceptance), ProviderError> {
        let Self {
            request,
            acceptance,
            admission,
        } = pending.lock().await.take().ok_or_else(|| {
            failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::WrongInvocation,
            )
        })?;
        let _ = admission.await;
        Ok((request, acceptance))
    }
}

/// Require that the request, binding owner and dispatch receipt identify the same invocation.
pub fn validate_binding(
    request: &PromptRequest,
    binding: &BindingId,
    owner: &ThreadId,
) -> Result<(), ProviderError> {
    if &request.scope.thread_id != owner
        || request.receipt.id() != &request.submission_id
        || request.receipt.attempt_id()? != request.attempt_id
        || !request.send.matches(
            binding,
            &request.scope,
            &request.submission_id,
            &request.attempt_id,
        )
    {
        return Err(failure(
            ProviderOperation::TurnStart,
            ProviderErrorKind::WrongInvocation,
        ));
    }
    Ok(())
}

/// Render the user's own words of one turn input, or nothing for a Harness-started turn.
/// Skills use the slash command form.
pub fn user_text(input: &TurnInput) -> String {
    match input.user_input() {
        Some(PromptInput::Text(text)) => text.clone(),
        Some(PromptInput::Skill { name, arguments }) => format!("/{name} {arguments}"),
        None => String::new(),
    }
}
