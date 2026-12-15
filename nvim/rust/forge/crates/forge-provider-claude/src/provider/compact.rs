//! Request compaction and classify its native outcome.

use super::ClaudeProvider;
use super::interrupt::withdraw_unanswered_request;
use crate::transport::wire::stdin::UserInput;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailure, ProviderFailureKind,
    ProviderOperation, ProviderPhase,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure};

impl ClaudeProvider {
    pub(super) async fn compact_thread(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let binding = binding.clone();
        let cleanup_binding = binding.clone();
        let payload = (binding.clone(), request.clone());
        let worker_context = context.clone();
        self.operations
            .compact
            .observe(
                context,
                ProviderOperation::ThreadCompact,
                payload,
                async move {
                    provider
                        .compact_session(worker_context, &binding, request)
                        .await
                },
                move |interruption| {
                    cleanup_provider.interrupt_binding(
                        cleanup_binding,
                        ProviderOperation::ThreadCompact,
                        interruption,
                        ProviderPhase::Observation,
                    )
                },
            )
            .await
    }

    /// Require positive native compaction completion within the requested operation.
    async fn compact_session(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        context.check_admission(ProviderOperation::ThreadCompact)?;
        request.validate_context(&context)?;
        let session = self.binding(binding, ProviderOperation::ThreadCompact)?;
        session
            .state
            .ensure_admission(ProviderOperation::ThreadCompact)?;
        session
            .require_idle(ProviderOperation::ThreadCompact)
            .await?;
        let _operation = session.operation.lock().await;
        session.sink.check()?;
        context.check_admission(ProviderOperation::ThreadCompact)?;
        session
            .state
            .ensure_admission(ProviderOperation::ThreadCompact)?;
        session
            .require_idle(ProviderOperation::ThreadCompact)
            .await?;
        if request.scope.thread_id() != &session.owner {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        withdraw_unanswered_request(&session, ProviderOperation::ThreadCompact).await?;
        let sink = session.sink.bind_scope(request.scope.clone())?;
        let command_id = uuid::Uuid::new_v4().to_string();
        let ended = session
            .state
            .begin_compaction(sink, &session.owner, context.id().as_str())
            .await?;
        let written = session
            .conversation
            .write(&UserInput::command(command_id, "/compact"))
            .await;
        let ended = match written {
            Ok(()) => match ended.await {
                Ok(ended) => Some(ended),
                Err(error) => {
                    session.state.finish_compaction().await;
                    let cause = failure(
                        ProviderOperation::ThreadCompact,
                        ProviderFailureKind::Protocol,
                    )
                    .with_source(error);
                    session.invalidate(cause.clone()).await;
                    return Err(cause);
                }
            },
            Err(error) => {
                session.state.finish_compaction().await;
                return Err(error.for_operation(ProviderOperation::ThreadCompact));
            }
        };
        session.state.finish_compaction().await;
        // The compaction appended entries after the last known one, which a fork must copy.
        session.fork_point.lock_unpoisoned().take();
        let compaction = ended
            .and_then(|ended| ended.compaction)
            .filter(|compaction| {
                matches!(
                    compaction.state,
                    forge_provider_api::CompactionState::Completed
                        | forge_provider_api::CompactionState::Failed
                )
            });
        let Some(compaction) = compaction else {
            let cause = ProviderError::from(
                ProviderFailure::new(
                    ProviderOperation::ThreadCompact,
                    ProviderFailureKind::Protocol,
                )
                .at_phase(ProviderPhase::Observation, FailureDisposition::Invalidated),
            );
            session.invalidate(cause.clone()).await;
            return Err(cause);
        };
        Ok(forge_provider_api::CompactionResult {
            compaction,
            watermark: session.sink.watermark(),
        })
    }
}
