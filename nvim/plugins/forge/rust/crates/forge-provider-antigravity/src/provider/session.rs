//! Drive one ACP thread through the shared binding lifecycle.

use super::AcpBinding;
use super::prompt::run_prompt;
use super::steer::SteeredPrompt;
use crate::callbacks::PromptCallbacks;
use crate::thread::AcpThread;
use async_trait::async_trait;
use forge_provider_api::session::PromptRequest;
use forge_provider_api::{
    InvocationScope, NativeTurnStart, ProviderError, ProviderErrorKind, ProviderOperation,
    TurnResult,
};
use forge_provider_runtime::dedicated::{CallbackGate, DedicatedThread};
use forge_provider_runtime::error::failure;
use forge_provider_runtime::prompt::PromptAcceptance;
use std::sync::Arc;

/// Leave time within the host drain for process, reader, and profile collection.
const NATIVE_CLOSE_GRACE: std::time::Duration = std::time::Duration::from_millis(500);

#[async_trait]
impl DedicatedThread for AcpThread {
    type Callbacks = PromptCallbacks;
    type Prompt = SteeredPrompt;

    fn gate(&self) -> &CallbackGate<PromptCallbacks> {
        &self.callbacks().gate
    }

    fn stop(prompt: &SteeredPrompt) {
        prompt.cancellation.stop();
    }

    async fn run_prompt(
        binding: Arc<AcpBinding>,
        prompt: SteeredPrompt,
        request: PromptRequest,
        acceptance: &mut PromptAcceptance,
        start: NativeTurnStart,
    ) -> Result<TurnResult, ProviderError> {
        run_prompt(&binding, &prompt, request, acceptance, start).await
    }

    /// Answer pending permission requests, which hold the prompt's reply until they return.
    async fn interrupt(&self, scope: &InvocationScope) {
        self.gate().revoke_invocation(scope).await;
    }

    /// Wait for steers whose replies outlast a turn that ended early.
    async fn join_late_input(prompt: &SteeredPrompt) {
        prompt.join_steers().await;
    }

    async fn request_close(
        binding: &AcpBinding,
        prompt: Option<&SteeredPrompt>,
    ) -> Result<(), ProviderError> {
        if let Some(prompt) = prompt {
            return binding.native.cancel(&prompt.cancellation);
        }
        if !has_live_session(binding).await {
            return Ok(());
        }
        // Configuration can hold the operation lock until transport cleanup unblocks its RPC.
        // Bound the entire graceful attempt so this close always reaches that cleanup.
        let graceful = tokio::time::timeout(NATIVE_CLOSE_GRACE, async {
            let _operation = binding.operation.lock().await;
            if has_live_session(binding).await {
                binding.native.close_native().await?;
            }
            Ok(())
        });
        graceful.await.unwrap_or_else(|source| {
            Err(
                failure(ProviderOperation::ThreadClose, ProviderErrorKind::Timeout)
                    .with_source(source),
            )
        })
    }
}

/// Report whether the agent can still answer `session/close`.
///
/// A forced termination collects the transport while a profile it could not remove stays retained,
/// so the whole graph reads uncollected for a binding whose process is gone. A request sent there
/// would report the dead transport as the close's failure.
async fn has_live_session(binding: &AcpBinding) -> bool {
    !binding.cleanup.natives_collected() && binding.gate().binding_failure().await.is_none()
}
