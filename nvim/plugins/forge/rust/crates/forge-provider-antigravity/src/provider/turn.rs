//! Keep prompt execution, interruption and collection on the same native turn.

use super::AcpBinding;
use super::prompt::run_prompt;
use super::steer::join_steer_tasks;
use async_trait::async_trait;
use forge_provider_api::{ProviderError, ProviderOperation};
use forge_provider_runtime::{error::LockUnpoisoned, prompt::PromptInvocation};
use std::sync::Arc;
use tokio::sync::Mutex;

/// Own one original native prompt and its callback collection under the shared runner.
pub(super) struct AcpTurnDriver {
    pub(super) thread: Arc<AcpBinding>,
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
        let (request, accepted) = PromptInvocation::receive(&self.invocation).await?;
        run_prompt(self.thread.clone(), request, accepted, start).await
    }

    /// Interrupt only this retained native prompt when its original scope is still active.
    async fn interrupt(&self) -> Result<(), ProviderError> {
        let active = self.thread.active.lock_unpoisoned();
        if let Some(active) = active.as_ref().filter(|active| active.scope == self.scope) {
            active.cancellation.stop();
        }
        Ok(())
    }

    /// Join original invocation callbacks and the existing native collection lock before sending the result.
    async fn collect(&self) -> Result<(), ProviderError> {
        let _steering = self.thread.steering.write().await;
        self.thread
            .native
            .callbacks()
            .revoke_invocation_callbacks(&self.scope)
            .await;
        let _operation = self.thread.operation.lock().await;
        if let Some(error) = self.thread.native.callbacks().binding_failure().await {
            return Err(error);
        }
        Ok(())
    }
}

pub(super) struct ActiveInvocation {
    pub(super) scope: forge_provider_api::InvocationScope,
    pub(super) steering_end: Option<crate::transport::response::NativePromptEnd>,
    pub(super) cancellation: Arc<crate::transport::PromptCancellation>,
    pub(super) task: Option<Arc<forge_provider_runtime::turn_runner::RetainedTurn>>,
    /// Accepted steers whose own reply, which may end the turn, is still outstanding.
    ///
    /// The turn joins them before it reads `steering_end`, so their replies are never lost.
    pub(super) steer_tasks: Vec<tokio::task::JoinHandle<()>>,
}

impl ActiveInvocation {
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
            steer_tasks: Vec::new(),
        }
    }
}

/// Retain the shared runner's collected result before releasing prompt admission.
pub(super) async fn collect_invocation(
    thread: Arc<AcpBinding>,
    scope: forge_provider_api::InvocationScope,
    task: Arc<forge_provider_runtime::turn_runner::RetainedTurn>,
) {
    let result = task.join().await;
    // A turn that ended early still owns its steers until their replies finish recording.
    join_steer_tasks(&thread, &scope).await;
    let record = thread
        .settlements
        .record(&scope, ProviderOperation::TurnStart)
        .expect("admitted turn retains its collection result");
    let watermark = thread.sink.watermark();
    {
        let mut active = thread.active.lock_unpoisoned();
        if active.as_ref().is_some_and(|active| active.scope == scope) {
            active.take();
        }
    }
    record.complete(result, watermark);
}
