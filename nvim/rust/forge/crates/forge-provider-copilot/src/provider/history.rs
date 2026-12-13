//! Inspect and rewind persisted conversation history.

use forge_provider_api::{OperationContext, ProviderError, ProviderFailureKind, ProviderOperation};
use forge_provider_api::session::BindingId;
use forge_provider_runtime::error::failure;
use std::sync::atomic::Ordering;
use super::CopilotProvider;

impl CopilotProvider {
    pub(super) async fn contains_checkpoint(
        &self,
        context: OperationContext,
        binding: &BindingId,
        history: &forge_provider_api::ProviderSessionId,
        checkpoint: &forge_provider_api::CheckpointId,
    ) -> Result<bool, ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::Inspect;
        context.check_admission(OPERATION)?;
        let proof = async {
            let source = self.binding(binding, OPERATION).await?;
            let _admission = source.admission.lock().await;
            if self.closed.load(Ordering::Acquire) || source.closing.load(Ordering::Acquire) {
                return Err(failure(OPERATION, ProviderFailureKind::BindingClosed));
            }
            if source.unsafe_history.load(Ordering::Acquire) {
                return Err(failure(OPERATION, ProviderFailureKind::BindingInvalidated));
            }
            source.require_native_idle(OPERATION).await?;
            let session = source.session.read().await.clone();
            if session.id() != history.as_str() {
                return Ok(false);
            }
            session.ensure_healthy()?;
            Ok(session.fork_cut(checkpoint, OPERATION).await?.is_some())
        };
        tokio::select! {
            result = proof => result,
            reason = context.interrupted() => Err(reason.failure(
                OPERATION,
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Unchanged,
            )),
        }
    }

    /// Rewind an idle binding's conversation to a recorded turn checkpoint.
    pub(super) async fn rewind_conversation(
        &self,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        let state = self
            .binding(binding, ProviderOperation::ThreadRewind)
            .await?;
        let _admission = state.admission.lock().await;
        if self.closed.load(Ordering::Acquire) || state.closing.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadRewind,
                ProviderFailureKind::BindingClosed,
            ));
        }
        if state.unsafe_history.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadRewind,
                ProviderFailureKind::BindingInvalidated,
            ));
        }
        state
            .require_native_idle(ProviderOperation::ThreadRewind)
            .await?;
        let session = state.session.read().await.clone();
        session
            .rewind_after(request.after.as_ref().map(|checkpoint| checkpoint.as_str()))
            .await
    }
}
