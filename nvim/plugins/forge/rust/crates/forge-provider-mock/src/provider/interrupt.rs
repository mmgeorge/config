use super::*;

impl MockProvider {
    /// Request exact interruption only when that invocation was installed by the original attempt.
    pub(super) async fn interrupt_exact(
        &self,
        binding: &BindingId,
        scope: &InvocationScope,
    ) -> Result<(), ProviderError> {
        self.pending_inputs.cancel(binding, scope).await;
        let session = match self
            .binding(binding, ProviderOperation::TurnInterrupt)
            .await
        {
            Ok(session) => session,
            Err(ProviderError::Failure { failure: cause, .. })
                if matches!(
                    cause.kind(),
                    ProviderErrorKind::SessionMissing | ProviderErrorKind::BindingClosed
                ) =>
            {
                return Ok(());
            }
            Err(error) => return Err(error),
        };
        let admission = session.admission.lock().await;
        let active = session
            .active
            .lock()
            .await
            .as_ref()
            .is_some_and(|active| active.scope == *scope);
        drop(admission);
        if active {
            self.cancel_exact(
                binding,
                CancelRequest {
                    scope: scope.clone(),
                },
            )
            .await
            .map(|_| ())
        } else {
            Ok(())
        }
    }

    /// Wait on an interrupt a test has held for this binding's thread.
    ///
    /// A held interrupt answers only once termination has removed its binding, as a killed
    /// process ends the requests still waiting on it.
    async fn hold_interrupt(&self, binding: &BindingId) -> Result<(), ProviderError> {
        let Some(thread_id) = self
            .bindings
            .lock()
            .await
            .get(binding)
            .map(|session| session.thread_id.clone())
        else {
            return Ok(());
        };
        if !self
            .control
            .held_interrupt
            .lock_unpoisoned()
            .contains(&thread_id)
        {
            return Ok(());
        }
        loop {
            let terminated = self.control.terminated.notified();
            tokio::pin!(terminated);
            terminated.as_mut().enable();
            if !self.bindings.lock().await.contains_key(binding) {
                return Err(failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderErrorKind::BindingClosed,
                ));
            }
            terminated.await;
        }
    }

    /// Retain exact native cancellation independently of the observer deadline.
    pub(super) async fn interrupt(
        &self,
        binding: &BindingId,
        request: CancelRequest,
    ) -> Result<forge_provider_api::EventSequence, ProviderError> {
        running_operation::start_mutation()?;
        self.hold_interrupt(binding).await?;
        self.cancel_exact(binding, request).await?;
        let session = self
            .binding(binding, ProviderOperation::TurnInterrupt)
            .await?;
        Ok(session.sink.watermark())
    }

    /// Interrupt only the matching invocation while retaining its collection receiver.
    async fn cancel_exact(
        &self,
        binding: &BindingId,
        request: CancelRequest,
    ) -> Result<CompletedTurn, ProviderError> {
        self.pending_inputs.cancel(binding, &request.scope).await;
        let session = self
            .binding(binding, ProviderOperation::TurnInterrupt)
            .await?;
        let admission = session.admission.lock().await;
        if let Some(result) = session
            .settlements
            .lock()
            .await
            .get(&request.scope)
            .cloned()
        {
            return result;
        }
        let mut settled = {
            let active = session.active.lock().await;
            let invocation = active
                .as_ref()
                .filter(|invocation| invocation.scope == request.scope)
                .ok_or_else(|| {
                    failure(
                        ProviderOperation::TurnInterrupt,
                        ProviderErrorKind::WrongInvocation,
                    )
                })?;
            invocation.cancelled.send_replace(true);
            invocation.settled.subscribe()
        };
        drop(admission);
        wait_settlement(&mut settled).await
    }
}
