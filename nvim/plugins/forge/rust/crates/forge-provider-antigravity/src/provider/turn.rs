//! Keep prompt execution, interruption and collection on the same native turn.

use super::AcpBinding;
use super::prompt::run_prompt;
use super::steer::join_steer_completions;
use async_trait::async_trait;
use forge_provider_api::session::{InputAcceptance, PromptRequest};
use forge_provider_api::{ProviderError, ProviderFailureKind, ProviderOperation};
use forge_provider_runtime::error::{LockUnpoisoned, failure};
use std::sync::Arc;
use tokio::sync::Mutex;

/// Own one original native prompt and its callback collection under the shared runner.
pub(super) struct AcpTurnDriver {
    pub(super) session: Arc<AcpBinding>,
    pub(super) scope: forge_provider_api::InvocationScope,
    pub(super) invocation: Mutex<Option<PromptInvocation>>,
}

#[async_trait]
impl forge_provider_runtime::turn_runner::NativeTurnDriver for AcpTurnDriver {
    /// Consume original prompt admission once while preserving the separate receipt result.
    async fn run(
        &self,
        start: forge_provider_api::NativeTurnStart,
    ) -> Result<forge_provider_api::TurnResult, ProviderError> {
        let PromptInvocation {
            request,
            accepted,
            admission,
        } = self.invocation.lock().await.take().ok_or_else(|| {
            failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::WrongInvocation,
            )
        })?;
        let _ = admission.await;
        run_prompt(self.session.clone(), request, accepted, start).await
    }

    /// Interrupt only this retained native prompt when its original scope is still active.
    async fn interrupt(&self) -> Result<(), ProviderError> {
        let active = self.session.active.lock_unpoisoned();
        if let Some(active) = active.as_ref().filter(|active| active.scope == self.scope) {
            active.cancellation.stop();
        }
        Ok(())
    }

    /// Join original invocation callbacks and the existing native collection lock before publication.
    async fn collect(&self) -> Result<(), ProviderError> {
        let _steering = self.session.steering.write().await;
        self.session
            .state
            .revoke_invocation_callbacks(&self.scope)
            .await;
        let _operation = self.session.operation.lock().await;
        if let Some(error) = self.session.state.binding_failure().await {
            return Err(error);
        }
        Ok(())
    }
}

/// Retain immutable prompt admission and its independent acceptance response until native run starts.
pub(super) struct PromptInvocation {
    pub(super) request: PromptRequest,
    pub(super) accepted: tokio::sync::oneshot::Sender<Result<InputAcceptance, ProviderError>>,
    pub(super) admission: tokio::sync::oneshot::Receiver<()>,
}

pub(super) struct ActiveExecution {
    pub(super) scope: forge_provider_api::InvocationScope,
    pub(super) steering_end: Option<crate::transport::response::NativePromptEnd>,
    pub(super) cancellation: Arc<crate::transport::PromptCancellation>,
    pub(super) task: Option<Arc<forge_provider_runtime::turn_runner::RetainedTurn>>,
    /// Accepted steers whose own reply, which may end the turn, is still outstanding.
    ///
    /// The turn joins them before it reads `steering_end`, so their replies are never lost.
    pub(super) steer_completions: Vec<tokio::task::JoinHandle<()>>,
}

impl ActiveExecution {
    /// Start tracking a fresh invocation with no steers.
    pub(super) fn new(
        scope: forge_provider_api::InvocationScope,
        cancellation: Arc<crate::transport::PromptCancellation>,
    ) -> Self {
        Self {
            scope,
            steering_end: None,
            cancellation,
            task: None,
            steer_completions: Vec::new(),
        }
    }
}

/// Get all tracked input identities accepted under the exact retained invocation.
pub(super) fn covered_inputs(
    session: &AcpBinding,
    scope: &forge_provider_api::InvocationScope,
) -> Result<Vec<forge_provider_api::CoveredInput>, ProviderError> {
    session
        .covered_inputs
        .lock_unpoisoned()
        .get(scope)
        .cloned()
        .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))
}

/// Retain the shared runner's collected result before releasing prompt admission.
pub(super) async fn collect_invocation(
    session: Arc<AcpBinding>,
    scope: forge_provider_api::InvocationScope,
    task: Arc<forge_provider_runtime::turn_runner::RetainedTurn>,
) {
    let result = task.join().await;
    // A turn that ended early still owns its steers until their replies finish recording.
    join_steer_completions(&session, &scope).await;
    let record = session
        .settlements
        .lock_unpoisoned()
        .get(&scope)
        .cloned()
        .expect("admitted turn retains its collection result");
    session
        .collection_watermarks
        .lock_unpoisoned()
        .insert(scope.clone(), session.sink.watermark());
    {
        let mut active = session.active.lock_unpoisoned();
        if active.as_ref().is_some_and(|active| active.scope == scope) {
            active.take();
        }
    }
    record.complete(result).await;
}
