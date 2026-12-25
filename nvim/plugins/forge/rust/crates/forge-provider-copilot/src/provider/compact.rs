//! Compact the history of an idle session.

use super::CopilotProvider;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    CompactionResult, ProviderError, ProviderOperationError, ProviderErrorKind, ProviderOperation,
};
use forge_provider_runtime::error::failure;
use std::sync::Arc;
use std::sync::atomic::Ordering;

impl CopilotProvider {
    pub(super) async fn compact_history(
        &self,
        binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<CompactionResult, ProviderError> {
        let operation = crate::operation::current().ok_or_else(|| {
            failure(
                ProviderOperation::Inspect,
                ProviderErrorKind::OperationConflict,
            )
        })?;
        let context = operation.context.clone();
        let operation_id = context.id().clone();
        request.validate_context(&context)?;
        let state = self
            .binding(binding, ProviderOperation::ThreadCompact)
            .await?;
        if !matches!(&request.scope, forge_provider_api::EventScope::SessionOperation { thread_id, .. } if thread_id == &state.owner)
        {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderErrorKind::WrongInvocation,
            ));
        }
        let weak_state = Arc::downgrade(&state);
        crate::operation::fence(move || {
            if let Some(state) = weak_state.upgrade() {
                state.closing.store(true, Ordering::Release);
                state.callbacks.close_admission();
            }
        });
        let _admission = state.admission.lock().await;
        if self.closed.load(Ordering::Acquire) || state.closing.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderErrorKind::BindingClosed,
            ));
        }
        if state.unsafe_history.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderErrorKind::BindingInvalidated,
            ));
        }
        state
            .require_native_idle(ProviderOperation::ThreadCompact)
            .await?;
        if let Some(result) = state.compactions.lock().await.get(&operation_id).cloned() {
            return result;
        }
        state.compactions.lock().await.insert(
            operation_id.clone(),
            Err(ProviderError::from(
                ProviderOperationError::new(
                    ProviderOperation::ThreadCompact,
                    ProviderErrorKind::Transport,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::ReadingResult,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
            )),
        );
        let result = self
            .threads
            .compact(&state.owner, operation_id.as_str().to_owned())
            .await
            .map(|compaction| CompactionResult {
                compaction,
                watermark: state.sink.watermark(),
            });
        state
            .compactions
            .lock()
            .await
            .insert(operation_id, result.clone());
        result
    }
}
