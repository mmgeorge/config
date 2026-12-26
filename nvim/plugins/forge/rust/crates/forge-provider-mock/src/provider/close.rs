use super::*;

impl MockProvider {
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
            .contains(&session.thread_id)
        {
            return Err(ProviderError::from(
                ProviderOperationError::new(
                    ProviderOperation::ThreadClose,
                    ProviderErrorKind::Runtime,
                )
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
        self.control.cancel_thread(Some(&session.thread_id));
        drop(admission);
        let settlement_failure = if let Some(mut settled) = active {
            wait_settlement(&mut settled).await.err()
        } else {
            None
        };
        if session.isolated {
            session
                .accepted_inputs
                .lock()
                .await
                .retain(|_, native_thread| {
                    Some(&*native_thread) != session.binding.provider_session_id.as_ref()
                });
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
        self.remove_thread_binding(binding, &session.thread_id)
            .await;
        result
    }

    /// Close every binding, then join the operations that used them.
    pub(super) async fn shut_down(&self) -> Result<(), ProviderError> {
        let _shutdown = self.shutdown_lock.lock().await;
        self.operations.close_admission();
        self.shutting_down
            .store(true, std::sync::atomic::Ordering::Release);
        let admission = self.admission.lock().await;
        self.control.cancel_thread(None);
        let bindings = self
            .bindings
            .lock()
            .await
            .keys()
            .cloned()
            .collect::<Vec<_>>();
        drop(admission);
        let mut failures = Vec::new();
        for binding in bindings {
            failures.extend(self.close_binding(&binding).await.err());
        }
        failures.extend(self.operations.join_all().await.err());
        combine_errors(failures)
    }

    pub(super) async fn terminate_instance(&self) -> Result<(), ProviderError> {
        self.shutting_down
            .store(true, std::sync::atomic::Ordering::Release);
        self.operations.close_admission();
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

    /// Forget a binding at once: cancel its turn and remove its thread binding without settlement.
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
        self.control.cancel_thread(Some(&session.thread_id));
        self.control
            .failing_close
            .lock_unpoisoned()
            .remove(&session.thread_id);
        self.closed_bindings
            .lock()
            .await
            .insert(binding.clone(), Ok(()));
        self.remove_thread_binding(binding, &session.thread_id)
            .await;
        Ok(())
    }

    /// Wake held calls whenever their binding disappears, including after orderly close.
    async fn remove_thread_binding(
        &self,
        binding: &BindingId,
        thread_id: &forge_provider_api::ThreadId,
    ) {
        let mut thread_bindings = self.thread_bindings.lock().await;
        if thread_bindings.get(thread_id) == Some(binding) {
            thread_bindings.remove(thread_id);
            self.control
                .held_interrupt
                .lock_unpoisoned()
                .remove(thread_id);
            self.control.held_steer.lock_unpoisoned().remove(thread_id);
        }
        self.control.terminated.notify_waiters();
    }
}
