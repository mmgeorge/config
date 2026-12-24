//! Hand initial input from the admission owner to an installed native worker.

use crate::{error::failure, pending_input::PendingInput, turn_runner::RetainedTurn};
use forge_provider_api::{
    BindingId, InputAcceptance, PromptRequest, ProviderError, ProviderErrorKind,
    ProviderOperation, ThreadId,
};
use tokio::sync::{Mutex, MutexGuard, oneshot};

type Acceptance = Result<InputAcceptance, ProviderError>;

/// Hold the gate and acknowledgement while a native collector is installed.
pub struct PromptAdmission {
    start: oneshot::Sender<()>,
    acceptance: oneshot::Receiver<Acceptance>,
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
                accepted,
                admission,
            },
        )
    }

    /// Release pending cancellation only after the caller has installed its collector.
    /// Observe native acceptance and native start independently.
    pub async fn accept(
        self,
        pending: &PendingInput,
        task: &RetainedTurn,
        operation: MutexGuard<'_, ()>,
    ) -> Acceptance {
        pending.registered();
        let _ = self.start.send(());
        drop(operation);
        let accepted = match self.acceptance.await {
            Ok(result) => result?,
            Err(source) => {
                task.started().await?;
                return Err(
                    failure(ProviderOperation::TurnStart, ProviderErrorKind::Transport)
                        .with_source(source),
                );
            }
        };
        task.started().await?;
        Ok(accepted)
    }
}

/// Carry the original request and acceptance sender until the owner allows native dispatch.
pub struct PromptInvocation {
    request: PromptRequest,
    accepted: oneshot::Sender<Acceptance>,
    admission: oneshot::Receiver<()>,
}

impl PromptInvocation {
    /// Consume the one pending request after its admission owner publishes collector handoff.
    pub async fn receive(
        pending: &Mutex<Option<Self>>,
    ) -> Result<(PromptRequest, oneshot::Sender<Acceptance>), ProviderError> {
        let Self {
            request,
            accepted,
            admission,
        } = pending.lock().await.take().ok_or_else(|| {
            failure(
                ProviderOperation::TurnStart,
                ProviderErrorKind::WrongInvocation,
            )
        })?;
        let _ = admission.await;
        Ok((request, accepted))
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
