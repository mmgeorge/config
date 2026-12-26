use super::*;

impl MockProvider {
    /// Truncate the thread's retained checkpoints after the requested one.
    pub(super) async fn rewind(
        &self,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        let session = self
            .binding(binding, ProviderOperation::ThreadRewind)
            .await?;
        self.control.arrive_rewind(&session.thread_id).await?;
        let _admission = session.admission.lock().await;
        ensure_open(&session, ProviderOperation::ThreadRewind)?;
        if session.active.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::ThreadRewind,
                ProviderErrorKind::ExecutionActive,
            ));
        }
        let retained = {
            let histories = self.control.histories.lock().unwrap();
            let history = histories
                .get(&session.thread_id)
                .map(Vec::as_slice)
                .unwrap_or(&[]);
            let retained = match &request.after {
                Some(checkpoint) => history
                    .iter()
                    .position(|retained| retained == checkpoint)
                    .map(|index| index + 1)
                    .ok_or_else(|| {
                        failure(ProviderOperation::ThreadRewind, ProviderErrorKind::Rejected)
                    })?,
                None => 0,
            };
            (retained < history.len()).then_some(retained)
        };
        if let Some(retained) = retained {
            running_operation::start_mutation()?;
            if let Some(history) = self
                .control
                .histories
                .lock()
                .unwrap()
                .get_mut(&session.thread_id)
            {
                history.truncate(retained);
            }
        }
        Ok(())
    }
}
