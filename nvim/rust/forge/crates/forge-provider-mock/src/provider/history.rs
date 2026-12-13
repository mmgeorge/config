use super::*;

impl MockProvider {
    pub(super) async fn contains_checkpoint(
        &self,
        context: OperationContext,
        binding: &BindingId,
        history: &ProviderSessionId,
        checkpoint: &CheckpointId,
    ) -> Result<bool, ProviderError> {
        let operation = ProviderOperation::Inspect;
        context.check_admission(operation)?;
        let source = self.binding(binding, operation).await?;
        let _admission = source.admission.lock().await;
        ensure_open(&source, operation)?;
        if source.binding.provider_session_id.as_ref() != Some(history) {
            return Ok(false);
        }
        Ok(self
            .control
            .histories
            .lock()
            .unwrap()
            .get(&source.owner)
            .is_some_and(|checkpoints| checkpoints.contains(checkpoint)))
    }

    pub(super) async fn rewind(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        let payload = (binding.clone(), request.clone());
        let operation = MockOperation::new(context.clone());
        let native_operation = operation.clone();
        let native = self.clone();
        let native_binding = binding.clone();
        self.operations
            .thread_rewind
            .observe(
                context,
                ProviderOperation::ThreadRewind,
                payload,
                async move {
                    let completed = native_operation.clone();
                    let result = native
                        .thread_rewind_native(native_operation, &native_binding, request)
                        .await;
                    completed.complete();
                    result
                },
                move |reason| {
                    let (observation, _) =
                        operation.interrupt(reason, ProviderOperation::ThreadRewind);
                    Interruption::new(observation, async { Ok(()) })
                },
            )
            .await
    }

    /// Truncate the owner's retained checkpoints after the requested one.
    async fn thread_rewind_native(
        &self,
        operation: MockOperation,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        let session = self
            .binding(binding, ProviderOperation::ThreadRewind)
            .await?;
        self.control.arrive_rewind(&session.owner).await?;
        let _admission = session.admission.lock().await;
        ensure_open(&session, ProviderOperation::ThreadRewind)?;
        if session.active.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::ThreadRewind,
                ProviderFailureKind::ExecutionActive,
            ));
        }
        let retained = {
            let histories = self.control.histories.lock().unwrap();
            let history = histories
                .get(&session.owner)
                .map(Vec::as_slice)
                .unwrap_or(&[]);
            let retained = match &request.after {
                Some(checkpoint) => history
                    .iter()
                    .position(|retained| retained == checkpoint)
                    .map(|index| index + 1)
                    .ok_or_else(|| {
                        failure(
                            ProviderOperation::ThreadRewind,
                            ProviderFailureKind::Rejected,
                        )
                    })?,
                None => 0,
            };
            (retained < history.len()).then_some(retained)
        };
        if let Some(retained) = retained {
            operation.dispatch(ProviderOperation::ThreadRewind)?;
            if let Some(history) = self
                .control
                .histories
                .lock()
                .unwrap()
                .get_mut(&session.owner)
            {
                history.truncate(retained);
            }
            session.history_boundary.lock().await.take();
        }
        Ok(())
    }
}
