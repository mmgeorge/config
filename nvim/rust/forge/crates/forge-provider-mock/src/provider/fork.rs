use super::*;

impl MockProvider {
    pub(super) async fn fork_open(
        &self,
        context: OperationContext,
        request: ForkOpenRequest,
    ) -> Result<ForkOutcome, ProviderError> {
        let fork = request.history_request()?;
        let payload = (request.source, request.target.identity());
        let mut target = request.target;
        let binding = BindingId::new(uuid::Uuid::new_v4().to_string()).expect("UUID is nonempty");
        let cleanup_binding = binding.clone();
        let operation = MockOperation::new(context.clone());
        let native_operation = operation.clone();
        let native = self.clone();
        let cleanup = self.clone();
        self.operations
            .thread_fork_open
            .take(
                context,
                ProviderOperation::ThreadFork,
                payload,
                async move {
                    let _admission = native.admission.lock().await;
                    native
                        .validate_open(&native_operation, &target, ProviderOperation::ThreadFork)
                        .await?;
                    let history = native
                        .session_fork_native(native_operation.clone(), fork)
                        .await?;
                    target.history = SessionHistory::Durable {
                        resume: Some(history.provider_session_id.clone()),
                    };
                    let opened = native
                        .install_session(
                            native_operation.clone(),
                            target,
                            binding,
                            ProviderOperation::ThreadFork,
                        )
                        .await;
                    native_operation.complete();
                    Ok(ForkOutcome::Live {
                        history,
                        opened: Box::new(opened?),
                    })
                },
                move |reason| {
                    let (observation, dispatched) =
                        operation.interrupt(reason, ProviderOperation::ThreadFork);
                    Interruption::new(observation, async move {
                        if matches!(dispatched, NativeDispatch::Dispatched) {
                            // Wait for admission to settle before looking for this result's binding.
                            let admission = cleanup.admission.lock().await;
                            let installed =
                                cleanup.bindings.lock().await.contains_key(&cleanup_binding);
                            drop(admission);
                            if installed {
                                cleanup.close_binding(&cleanup_binding).await?;
                            }
                        }
                        Ok(())
                    })
                },
            )
            .await
    }

    pub(super) async fn fork(
        &self,
        context: OperationContext,
        request: SessionForkRequest,
    ) -> Result<ProviderForkResult, ProviderError> {
        let payload = request.clone();
        let operation = MockOperation::new(context.clone());
        let native_operation = operation.clone();
        let native = self.clone();

        self.operations
            .thread_fork
            .observe(
                context,
                ProviderOperation::ThreadFork,
                payload,
                async move {
                    let completed = native_operation.clone();
                    let result = native.session_fork_native(native_operation, request).await;
                    completed.complete();
                    result
                },
                move |reason| {
                    let (observation, dispatched) =
                        operation.interrupt(reason, ProviderOperation::ThreadFork);
                    Interruption::new(observation, async move {
                        match dispatched {
                            NativeDispatch::Preparing => Ok(()),
                            NativeDispatch::Dispatched => Ok(()),
                        }
                    })
                },
            )
            .await
    }

    async fn session_fork_native(
        &self,
        operation: MockOperation,
        request: SessionForkRequest,
    ) -> Result<ProviderForkResult, ProviderError> {
        let inherited_history = match &request.source {
            session::ForkSource::Binding(binding) => {
                let source = self.binding(binding, ProviderOperation::ThreadFork).await?;
                let _admission = source.admission.lock().await;
                ensure_open(&source, ProviderOperation::ThreadFork)?;
                if source.active.lock().await.is_some() {
                    return Err(failure(
                        ProviderOperation::ThreadFork,
                        ProviderFailureKind::ExecutionActive,
                    ));
                }
                self.control
                    .histories
                    .lock()
                    .unwrap()
                    .get(&source.owner)
                    .cloned()
                    .unwrap_or_default()
            }
            session::ForkSource::BindingCheckpoint {
                binding,
                provider_session_id,
                checkpoint,
            } => {
                let source = self.binding(binding, ProviderOperation::ThreadFork).await?;
                let _admission = source.admission.lock().await;
                ensure_open(&source, ProviderOperation::ThreadFork)?;
                if source.binding.provider_session_id.as_ref() != Some(provider_session_id) {
                    return Err(failure(
                        ProviderOperation::ThreadFork,
                        ProviderFailureKind::HistoryConflict,
                    ));
                }
                if source.active.lock().await.is_some() {
                    return Err(failure(
                        ProviderOperation::ThreadFork,
                        ProviderFailureKind::ExecutionActive,
                    ));
                }
                self.checkpoint_history(&source.owner, checkpoint)?
            }
            // A checkpoint is immutable, so this fork reads it while the source executes.
            session::ForkSource::Checkpoint {
                provider_session_id,
                checkpoint,
            } => {
                let source_owner = self
                    .bindings
                    .lock()
                    .await
                    .values()
                    .find(|session| {
                        session.binding.provider_session_id.as_ref() == Some(provider_session_id)
                    })
                    .map(|session| session.owner.clone())
                    .ok_or_else(|| {
                        failure(
                            ProviderOperation::ThreadFork,
                            ProviderFailureKind::SessionMissing,
                        )
                    })?;
                self.checkpoint_history(&source_owner, checkpoint)?
            }
        };
        validate_model_selection(&request.target.configuration.model)?;
        operation.dispatch(ProviderOperation::ThreadFork)?;
        self.control
            .histories
            .lock()
            .unwrap()
            .insert(request.target.thread_id.clone(), inherited_history);
        let result = ProviderForkResult::unprofiled(
            uuid::Uuid::new_v4()
                .to_string()
                .try_into()
                .expect("UUID is nonempty"),
        );
        Ok(result)
    }

    fn checkpoint_history(
        &self,
        owner: &ThreadId,
        checkpoint: &CheckpointId,
    ) -> Result<Vec<CheckpointId>, ProviderError> {
        let histories = self.control.histories.lock().unwrap();
        let source_history = histories.get(owner).map(Vec::as_slice).unwrap_or(&[]);
        let index = source_history
            .iter()
            .position(|retained| retained == checkpoint)
            .ok_or_else(|| failure(ProviderOperation::ThreadFork, ProviderFailureKind::Rejected))?;
        Ok(source_history[..=index].to_vec())
    }
}
