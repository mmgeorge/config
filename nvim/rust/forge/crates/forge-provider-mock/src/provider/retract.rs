use super::*;

impl MockProvider {
    pub(super) async fn retract(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: InputRetractRequest,
    ) -> Result<InputRetractOutcome, ProviderError> {
        let payload = (binding.clone(), request.clone());
        let operation = MockOperation::new(context.clone());
        let native_operation = operation.clone();
        let native = self.clone();
        let native_binding = binding.clone();

        self.operations
            .input_retract
            .observe(
                context,
                ProviderOperation::InputRetract,
                payload,
                async move {
                    let completed = native_operation.clone();
                    let result = native
                        .input_retract_native(native_operation, &native_binding, request)
                        .await;
                    completed.complete();
                    result
                },
                move |reason| {
                    let (observation, dispatched) =
                        operation.interrupt(reason, ProviderOperation::InputRetract);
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

    async fn input_retract_native(
        &self,
        operation: MockOperation,
        binding: &BindingId,
        request: InputRetractRequest,
    ) -> Result<InputRetractOutcome, ProviderError> {
        let session = self
            .binding(binding, ProviderOperation::InputRetract)
            .await?;
        let _admission = session.admission.lock().await;
        ensure_open(&session, ProviderOperation::InputRetract)?;
        if session.active.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::InputRetract,
                ProviderFailureKind::ExecutionActive,
            ));
        }
        match request.authorization {
            RetractionAuthorization::OutputFreeCancellation => {}
        }
        let settled = session.settlements.lock().await;
        let outcome = match settled.get(&request.scope) {
            None => InputRetractOutcome::Unavailable(InputRetractUnavailable::WrongInvocation),
            Some(Err(_)) => InputRetractOutcome::Unavailable(InputRetractUnavailable::NotCancelled),
            Some(Ok(settlement)) => {
                if !matches!(settlement.result().outcome(), TurnOutcome::Interrupted) {
                    InputRetractOutcome::Unavailable(InputRetractUnavailable::NotCancelled)
                } else if !session
                    .receipts
                    .lock()
                    .await
                    .contains_key(&(request.submission_id.clone(), request.attempt_id.clone()))
                {
                    InputRetractOutcome::Unavailable(InputRetractUnavailable::WrongInvocation)
                } else if session.history_boundary.lock().await.as_ref() != Some(&request.boundary)
                    || request.boundary.as_str() != request.submission_id.as_str()
                {
                    InputRetractOutcome::Unavailable(
                        InputRetractUnavailable::HistoryBoundaryChanged,
                    )
                } else if session.cancelled_submission.lock().await.as_ref()
                    != Some(&request.submission_id)
                {
                    InputRetractOutcome::Unavailable(InputRetractUnavailable::WrongInvocation)
                } else {
                    InputRetractOutcome::Retracted {
                        boundary: request.boundary.clone(),
                    }
                }
            }
        };
        if matches!(outcome, InputRetractOutcome::Retracted { .. }) {
            operation.dispatch(ProviderOperation::InputRetract)?;
            session.history_boundary.lock().await.take();
        }
        Ok(outcome)
    }
}
