//! Request compaction and classify its native outcome.

use super::ClaudeProvider;
use super::interrupt::withdraw_unanswered_request;
use crate::transport::wire::stdin::UserInput;
use forge_provider_api::session::BindingId;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderOperationError, ProviderErrorKind,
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
                        .run_compaction(worker_context, &binding, request)
                        .await
                },
                move |interruption| {
                    cleanup_provider.interrupt_binding(
                        cleanup_binding,
                        ProviderOperation::ThreadCompact,
                        interruption,
                        ProviderPhase::ReadingResult,
                    )
                },
            )
            .await
    }

    /// Require positive native compaction completion within the requested operation.
    async fn run_compaction(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        context.check_admission(ProviderOperation::ThreadCompact)?;
        request.validate_context(&context)?;
        let bound = self.binding(binding, ProviderOperation::ThreadCompact)?;
        bound
            .events
            .ensure_admission(ProviderOperation::ThreadCompact)?;
        bound
            .require_idle(ProviderOperation::ThreadCompact)
            .await?;
        let _operation = bound.operation.lock().await;
        bound.sink.check()?;
        context.check_admission(ProviderOperation::ThreadCompact)?;
        bound
            .events
            .ensure_admission(ProviderOperation::ThreadCompact)?;
        bound
            .require_idle(ProviderOperation::ThreadCompact)
            .await?;
        if request.scope.thread_id() != &bound.binding.thread_id {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderErrorKind::WrongInvocation,
            ));
        }
        withdraw_unanswered_request(&bound, ProviderOperation::ThreadCompact).await?;
        let sink = bound.sink.bind_scope(request.scope.clone())?;
        let command_id = uuid::Uuid::new_v4().to_string();
        let ended = bound
            .events
            .begin_compaction(sink, &bound.binding.thread_id, context.id().as_str())
            .await?;
        let written = bound
            .thread
            .write(&UserInput::command(command_id, "/compact"))
            .await;
        if let Err(error) = written {
            bound.events.finish_compaction().await;
            return Err(error.for_operation(ProviderOperation::ThreadCompact));
        }
        let ended = ended.await;
        bound.events.finish_compaction().await;
        let compaction = match ended {
            Ok(compaction) => compaction,
            Err(error) => {
                let cause = failure(ProviderOperation::ThreadCompact, ProviderErrorKind::Protocol)
                    .with_source(error);
                bound.invalidate(cause.clone()).await;
                return Err(cause);
            }
        };
        // The compaction appended entries after the last known one, which a fork must copy.
        bound.fork_point.lock_unpoisoned().take();
        let compaction = compaction.filter(|compaction| {
            matches!(
                compaction.state,
                forge_provider_api::CompactionState::Completed | forge_provider_api::CompactionState::Failed
            )
        });
        let Some(compaction) = compaction else {
            let cause = ProviderError::from(
                ProviderOperationError::new(
                    ProviderOperation::ThreadCompact,
                    ProviderErrorKind::Protocol,
                )
                .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Invalidated),
            );
            bound.invalidate(cause.clone()).await;
            return Err(cause);
        };
        Ok(forge_provider_api::CompactionResult {
            compaction,
            watermark: bound.sink.watermark(),
        })
    }
}
