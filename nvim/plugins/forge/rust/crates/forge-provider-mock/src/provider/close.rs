use super::*;

impl MockProvider {
    pub(super) async fn close(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        let payload = binding.clone();
        let operation = MockOperation::new(context.clone());
        let native_operation = operation.clone();
        let native = self.clone();
        let native_binding = binding.clone();

        self.operations
            .thread_close
            .observe(
                context,
                ProviderOperation::ThreadClose,
                payload,
                async move {
                    let completed = native_operation.clone();
                    let result = native
                        .session_close_native(native_operation, &native_binding)
                        .await;
                    completed.complete();
                    result
                },
                move |reason| {
                    let (observation, dispatched) =
                        operation.interrupt(reason, ProviderOperation::ThreadClose);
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

    /// Revoke native admission before awaiting any retained binding cleanup.
    async fn session_close_native(
        &self,
        operation: MockOperation,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        operation.dispatch(ProviderOperation::ThreadClose)?;
        self.close_binding(binding).await
    }

    /// Collect a revoked exact binding while preserving its first collected failure.
    pub(super) async fn close_binding(&self, binding: &BindingId) -> Result<(), ProviderError> {
        if let Some(result) = self.closed_bindings.lock().await.get(binding).cloned() {
            return result;
        }
        let session = self
            .binding(binding, ProviderOperation::ThreadClose)
            .await?;
        if self
            .control
            .failing_close
            .lock_unpoisoned()
            .contains(&session.owner)
        {
            return Err(ProviderError::from(
                ProviderFailure::new(ProviderOperation::ThreadClose, ProviderFailureKind::Runtime)
                    .at_phase(
                        forge_provider_api::ProviderPhase::Collection,
                        FailureDisposition::Invalidated,
                    ),
            ));
        }
        *session.state.lock_unpoisoned() = MockBindingState::Closing;
        self.pending_inputs.cancel_binding(binding).await;
        let admission = session.admission.lock().await;
        let active = {
            let active = session.active.lock().await;
            active.as_ref().map(|invocation| {
                invocation.cancelled.send_replace(true);
                invocation.settled.subscribe()
            })
        };
        self.control.cancel_thread(Some(&session.owner));
        drop(admission);
        let settlement_failure = if let Some(mut settled) = active {
            wait_settlement(&mut settled).await.err()
        } else {
            None
        };
        if session.isolated {
            session
                .receipts
                .lock()
                .await
                .retain(|_, owner| Some(&*owner) != session.binding.provider_session_id.as_ref());
        }
        let result = match settlement_failure {
            Some(ProviderError::Failure {
                failure,
                message,
                source,
            }) => Err(ProviderError::Failure {
                failure: failure.at_phase(failure.phase(), FailureDisposition::Closed),
                message,
                source,
            }),
            Some(error) => Err(error),
            None => Ok(()),
        };
        self.closed_bindings
            .lock()
            .await
            .insert(binding.clone(), result.clone());
        self.bindings.lock().await.remove(binding);
        self.release_owner(binding, &session.owner).await;
        result
    }

    pub(super) async fn terminate_instance(&self) -> Result<(), ProviderError> {
        self.shutting_down
            .store(true, std::sync::atomic::Ordering::Release);
        self.operations.identities.close_admission();
        self.control.cancel_thread(None);
        let bindings = {
            let _admission = self.admission.lock().await;
            self.bindings
                .lock()
                .await
                .keys()
                .cloned()
                .collect::<Vec<_>>()
        };
        for binding in bindings {
            self.terminate_binding(&binding).await?;
        }
        Ok(())
    }

    /// Forget a binding at once: cancel its turn and release its owner without settlement.
    ///
    /// The mock has no process, so ending the binding's state is the whole guarantee.
    async fn terminate_binding(&self, binding: &BindingId) -> Result<(), ProviderError> {
        let Some(session) = self.bindings.lock().await.remove(binding) else {
            return Ok(());
        };
        *session.state.lock_unpoisoned() = MockBindingState::Closing;
        drop(self.pending_inputs.cancel_binding(binding));
        if let Some(invocation) = session.active.lock().await.as_ref() {
            invocation.cancelled.send_replace(true);
        }
        self.control.cancel_thread(Some(&session.owner));
        self.control
            .failing_close
            .lock_unpoisoned()
            .remove(&session.owner);
        self.closed_bindings
            .lock()
            .await
            .insert(binding.clone(), Ok(()));
        self.release_owner(binding, &session.owner).await;
        Ok(())
    }

    /// Wake held calls whenever their binding disappears, including after orderly close.
    async fn release_owner(&self, binding: &BindingId, owner: &forge_provider_api::ThreadId) {
        let mut owners = self.owners.lock().await;
        if owners.get(owner) == Some(binding) {
            owners.remove(owner);
            self.control.held_interrupt.lock_unpoisoned().remove(owner);
            self.control.held_steer.lock_unpoisoned().remove(owner);
        }
        self.control.terminated.notify_waiters();
    }
}
