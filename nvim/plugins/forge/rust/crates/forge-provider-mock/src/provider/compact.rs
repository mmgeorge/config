use super::*;

impl MockProvider {
    pub(super) async fn compact(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        let session = self
            .binding(binding, ProviderOperation::ThreadCompact)
            .await?;
        let _admission = session.admission.lock().await;
        ensure_open(&session, ProviderOperation::ThreadCompact)?;
        request.validate_context(&context)?;
        if request.scope.thread_id() != &session.thread_id {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderErrorKind::WrongInvocation,
            ));
        }
        if session.active.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderErrorKind::ExecutionActive,
            ));
        }
        let _operation = session.operation.lock().await;
        running_operation::start_mutation()?;
        let declined = self
            .control
            .declined_compaction
            .lock_unpoisoned()
            .remove(&session.thread_id);
        let (state, result) = match declined {
            // A declined request reports a failed attempt in the native side's own words and
            // leaves the thread as it was.
            Some(explanation) => (
                CompactionState::Failed,
                CompactionResult {
                    provider_explanation: Some(SanitizedMessage::new(explanation).map_err(
                        |_| {
                            failure(
                                ProviderOperation::ThreadCompact,
                                ProviderErrorKind::Protocol,
                            )
                        },
                    )?),
                    ..Default::default()
                },
            ),
            None => (
                CompactionState::Completed,
                CompactionResult {
                    summary_content: Some(
                        "Mock compacted context preserves the conversation constraints.".into(),
                    ),
                    pre_compaction_tokens: Some(80_000),
                    post_compaction_tokens: Some(20_000),
                    context_tokens_after: Some(20_000),
                    tokens_removed: Some(60_000),
                    ..Default::default()
                },
            ),
        };
        let result = Compaction {
            id: context.id().as_str().to_owned(),
            thread_id: session.thread_id.clone().as_str().to_owned(),
            state,
            manual: true,
            started_at_ms: None,
            completed_at_ms: Some(now_ms()),
            result,
        };
        let sink = session.sink.bind_scope(request.scope)?;
        sink.activity_writer()
            .send_wait(AdapterActivity::Thread {
                thread_id: session.binding.thread_id.clone(),
                event: ThreadEvent::compaction_updated(result.clone()),
            })
            .await?;
        let result = forge_provider_api::CompactionResult {
            compaction: result,
            watermark: sink.watermark(),
        };
        Ok(result)
    }
}
