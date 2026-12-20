use super::*;

impl MockProvider {
    pub(super) async fn shut_down(&self, context: OperationContext) -> Result<(), ProviderError> {
        let payload = ();
        let operation = MockOperation::new(context.clone());
        let native_operation = operation.clone();
        let native = self.clone();

        self.operations
            .shutdown
            .observe(
                context,
                ProviderOperation::Shutdown,
                payload,
                async move {
                    let completed = native_operation.clone();
                    let result = native.shutdown_native(native_operation).await;
                    completed.complete();
                    result
                },
                move |reason| {
                    let (observation, dispatched) =
                        operation.interrupt(reason, ProviderOperation::Shutdown);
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

    async fn shutdown_native(&self, operation: MockOperation) -> Result<(), ProviderError> {
        let _shutdown = self.shutdown_lock.lock().await;
        operation.dispatch(ProviderOperation::Shutdown)?;
        self.operations.identities.close_admission();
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
            if let Err(error) = self.close_binding(&binding).await {
                failures.push(error);
            }
        }
        if let Err(error) = self
            .operations
            .join_all_except(operation.context.id())
            .await
        {
            failures.push(error);
        }
        match failures.split_first() {
            None => Ok(()),
            Some((first, rest)) => Err(ProviderError::Combined {
                primary: Box::new(first.clone()),
                secondary: rest.to_vec(),
            }),
        }
    }
}
