use super::*;

impl MockProvider {
    pub(super) async fn compact(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        let payload = (binding.clone(), request.clone());
        let operation = MockOperation::new(context.clone());
        let native_operation = operation.clone();
        let native = self.clone();
        let native_binding = binding.clone();
        let cleanup_binding = binding.clone();
        let cleanup = self.clone();
        self.operations
            .thread_compact
            .observe(
                context,
                ProviderOperation::ThreadCompact,
                payload,
                async move {
                    let completed = native_operation.clone();
                    let result = native
                        .session_compact_native(native_operation, &native_binding, request)
                        .await;
                    completed.complete();
                    result
                },
                move |reason| {
                    let (observation, dispatched) =
                        operation.interrupt(reason, ProviderOperation::ThreadCompact);
                    Interruption::new(observation, async move {
                        match dispatched {
                            NativeDispatch::Preparing => Ok(()),
                            NativeDispatch::Dispatched => {
                                cleanup.close_binding(&cleanup_binding).await
                            }
                        }
                    })
                },
            )
            .await
    }

    async fn session_compact_native(
        &self,
        operation: MockOperation,
        binding: &BindingId,
        request: CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        let session = self
            .binding(binding, ProviderOperation::ThreadCompact)
            .await?;
        let _admission = session.admission.lock().await;
        ensure_open(&session, ProviderOperation::ThreadCompact)?;
        request.validate_context(&operation.context)?;
        if request.scope.thread_id() != &session.owner {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        if session.active.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::ExecutionActive,
            ));
        }
        let _operation = session.operation.lock().await;
        operation.dispatch(ProviderOperation::ThreadCompact)?;
        let declined = self
            .control
            .declined_compaction
            .lock_unpoisoned()
            .remove(&session.owner);
        let (state, result) = match declined {
            // A declined request reports a failed attempt in the native side's own words and
            // leaves the conversation as it was.
            Some(explanation) => (
                CompactionState::Failed,
                CompactionResult {
                    provider_explanation: Some(SanitizedMessage::new(explanation).map_err(
                        |_| {
                            failure(
                                ProviderOperation::ThreadCompact,
                                ProviderFailureKind::Protocol,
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
            id: operation.context.id().as_str().to_owned(),
            thread_id: session.owner.clone().as_str().to_owned(),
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
