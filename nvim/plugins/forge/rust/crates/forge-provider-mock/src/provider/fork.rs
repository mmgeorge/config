use super::*;

impl MockProvider {
    pub(super) async fn fork(
        &self,
        request: SessionForkRequest,
    ) -> Result<ProviderSessionId, ProviderError> {
        let inherited_history = match &request.source {
            session::ForkSource::Binding(binding) => {
                let source = self.binding(binding, ProviderOperation::ThreadFork).await?;
                let _admission = source.admission.lock().await;
                ensure_open(&source, ProviderOperation::ThreadFork)?;
                self.control
                    .histories
                    .lock()
                    .unwrap()
                    .get(&source.thread_id)
                    .cloned()
                    .unwrap_or_default()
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
                    .map(|session| session.thread_id.clone())
                    .ok_or_else(|| {
                        failure(
                            ProviderOperation::ThreadFork,
                            ProviderErrorKind::SessionMissing,
                        )
                    })?;
                self.checkpoint_history(&source_owner, checkpoint)?
            }
        };
        validate_model_selection(&request.target.configuration.model)?;
        running_operation::start_mutation()?;
        self.control
            .histories
            .lock()
            .unwrap()
            .insert(request.target.thread_id.clone(), inherited_history);
        Ok(uuid::Uuid::new_v4()
            .to_string()
            .try_into()
            .expect("UUID is nonempty"))
    }

    fn checkpoint_history(
        &self,
        thread_id: &ThreadId,
        checkpoint: &CheckpointId,
    ) -> Result<Vec<CheckpointId>, ProviderError> {
        let histories = self.control.histories.lock().unwrap();
        let source_history = histories.get(thread_id).map(Vec::as_slice).unwrap_or(&[]);
        let index = source_history
            .iter()
            .position(|retained| retained == checkpoint)
            .ok_or_else(|| failure(ProviderOperation::ThreadFork, ProviderErrorKind::Rejected))?;
        Ok(source_history[..=index].to_vec())
    }
}
