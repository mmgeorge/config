use super::*;

impl MockProvider {
    pub(super) async fn start(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<InputAcceptance, ProviderError> {
        request.validate_turn_identity()?;
        let payload = (binding.clone(), request.identity());
        let pending = self
            .pending_inputs
            .register(binding, &request.scope, context.id());
        let operation = MockOperation::new(context.clone());
        let native_operation = operation.clone();
        let native = self.clone();
        let native_binding = binding.clone();
        let cleanup_binding = binding.clone();
        let cleanup_scope = request.scope.clone();
        let cleanup = self.clone();
        self.operations
            .turn_start
            .observe(
                context,
                ProviderOperation::TurnStart,
                payload,
                async move {
                    let completed = native_operation.clone();
                    let result = native
                        .submit(native_operation, &native_binding, request, &pending)
                        .await;
                    completed.complete();
                    result
                },
                move |reason| {
                    let (observation, dispatched) =
                        operation.interrupt(reason, ProviderOperation::TurnStart);
                    Interruption::new(observation, async move {
                        match dispatched {
                            NativeDispatch::Preparing => {
                                cleanup
                                    .pending_inputs
                                    .cancel(&cleanup_binding, &cleanup_scope)
                                    .await;
                                Ok(())
                            }
                            NativeDispatch::Dispatched => {
                                cleanup
                                    .interrupt_exact(&cleanup_binding, &cleanup_scope)
                                    .await
                            }
                        }
                    })
                },
            )
            .await
    }

    /// Install cancellation and collection ownership before confirming transport handoff.
    async fn submit(
        &self,
        operation: MockOperation,
        binding: &BindingId,
        request: PromptRequest,
        pending: &PendingInput,
    ) -> Result<InputAcceptance, ProviderError> {
        let session = self.binding(binding, ProviderOperation::TurnStart).await?;
        ensure_open(&session, ProviderOperation::TurnStart)?;
        pending.check_admission(ProviderOperation::TurnStart)?;
        let _admission = tokio::select! {
            admission = session.admission.lock() => admission,
            () = pending.cancelled() => return Err(pending.check_admission(ProviderOperation::TurnStart)
                .expect_err("pending cancellation is sticky before admission")),
        };
        pending.check_admission(ProviderOperation::TurnStart)?;
        operation
            .admit(ProviderOperation::TurnStart)
            .map_err(|cause| ProviderError::InputNotConsumed(Some(Box::new(cause))))?;
        ensure_open(&session, ProviderOperation::TurnStart)?;
        if request.scope.thread_id != session.owner
            || request.receipt.id() != &request.submission_id
            || request.receipt.attempt_id()? != request.attempt_id
            || !request.dispatch.matches(
                binding,
                &request.scope,
                &request.submission_id,
                &request.attempt_id,
            )
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        if session
            .receipts
            .lock()
            .await
            .contains_key(&(request.submission_id.clone(), request.attempt_id.clone()))
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::HistoryConflict,
            ));
        }
        if session
            .settlements
            .lock()
            .await
            .contains_key(&request.scope)
        {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        if session.isolated && (!request.tools.is_empty() || request.tool_endpoint.is_some()) {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Policy,
            ));
        }
        if let Err(error) = validate_invocation(&request) {
            return Err(reject_before_dispatch(&request.receipt, error).await);
        }
        let preparation = tokio::select! {
            result = request.turn_control.before_send(&request.scope) => result,
            () = pending.cancelled() => return Err(pending.check_admission(ProviderOperation::TurnStart)
                .expect_err("pending cancellation is sticky during preparation")),
        };
        if let Err(error) = preparation {
            return Err(reject_before_dispatch(&request.receipt, error).await);
        }
        pending.check_admission(ProviderOperation::TurnStart)?;
        ensure_open(&session, ProviderOperation::TurnStart)?;
        // Admission serializes replacement, so reject occupied sessions before
        // consuming the scenario reserved for the next admissible prompt.
        if session.active.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::ExecutionActive,
            ));
        }
        let script = self.control.take_script(&session.owner);
        if let Some(script) = &script {
            match &script.terminal {
                TestPromptTerminal::RejectedBeforeDispatch(kind) => {
                    let error = failure(ProviderOperation::TurnStart, *kind);
                    return match request.receipt.clone().record_rejected(error.clone()).await {
                        Ok(()) => Err(ProviderError::InputNotConsumed(Some(Box::new(error)))),
                        Err(cleanup) => Err(ProviderError::OperationAndCleanupFailed {
                            cause: Box::new(error),
                            cleanup: Box::new(cleanup),
                        }),
                    };
                }
                TestPromptTerminal::AcknowledgementDisconnected => {
                    let token = RecoveryToken::new(
                        format!(
                            "mock-sending\n{}\n{}\n{}",
                            request.submission_id.as_str(),
                            request.attempt_id.as_str(),
                            session
                                .binding
                                .provider_session_id
                                .as_ref()
                                .map(ProviderSessionId::as_str)
                                .unwrap_or_default()
                        )
                        .into_bytes(),
                    )
                    .map_err(|_| {
                        failure(ProviderOperation::TurnStart, ProviderFailureKind::Unknown)
                    })?;
                    request.receipt.clone().record_sending(Some(token)).await?;
                    if let Err(error) = operation.dispatch(ProviderOperation::TurnStart) {
                        return Err(reject_before_dispatch(&request.receipt, error).await);
                    }
                    request.dispatch.confirm();
                    let error = ProviderError::Execution(
                        forge_provider_api::ExecutionFault::EventStreamClosed,
                    );
                    request
                        .receipt
                        .clone()
                        .record_failure(error.clone())
                        .await?;
                    return Err(error);
                }
                TestPromptTerminal::Completed
                | TestPromptTerminal::Cancelled
                | TestPromptTerminal::Failed(_)
                | TestPromptTerminal::FailedWithMessage { .. }
                | TestPromptTerminal::ExecutionFailed(_) => {}
            }
        }
        pending.check_admission(ProviderOperation::TurnStart)?;
        operation
            .dispatch(ProviderOperation::TurnStart)
            .map_err(|cause| ProviderError::InputNotConsumed(Some(Box::new(cause))))?;
        let (cancelled, cancel_receiver) = watch::channel(false);
        let (settled, _) = watch::channel(None);
        let (accepted, acceptance) = tokio::sync::oneshot::channel();
        let scope = request.scope.clone();
        *session.invocation_model.lock().await = request.configuration.model.model.clone();
        *session.terminal.lock().await = None;
        *session.cancelled_submission.lock().await = None;
        *session.active.lock().await = Some(MockInvocation {
            scope: scope.clone(),
            cancelled,
            settled: settled.clone(),
            phase: MockInputPhase::Receiving(Vec::new()),
        });
        if pending.is_cancelled() {
            session
                .active
                .lock()
                .await
                .as_ref()
                .expect("the invocation was installed under admission")
                .cancelled
                .send_replace(true);
        }
        let address = TurnAddress {
            scope: scope.clone(),
            thread_id: request.thread_id.clone(),
            turn_id: request.turn_id.clone(),
        };
        let driver = Arc::new(MockTurnDriver {
            session: session.clone(),
            scope: scope.clone(),
            input: Mutex::new(Some(MockRun {
                control: self.control.clone(),
                request,
                script,
                cancelled: cancel_receiver,
                accepted,
            })),
        });
        let runner = Arc::new(forge_provider_runtime::turn_runner::RetainedTurn::spawn(
            driver,
            session.sink.clone(),
            address,
        )?);
        let for_collection = session.clone();
        let for_start = runner.clone();
        tokio::spawn(async move {
            let result = runner.join().await;
            let _admission = for_collection.admission.lock().await;
            if result.is_err() {
                *for_collection.state.lock_unpoisoned() = MockBindingState::Invalidated;
            }
            for_collection
                .settlements
                .lock()
                .await
                .insert(scope, result.clone());
            if result.is_ok() {
                for_collection.active.lock().await.take();
            }
            settled.send_replace(Some(result));
        });
        pending.registered();
        drop(_admission);
        let accepted = acceptance.await.unwrap_or_else(|_| {
            Err(ProviderError::Execution(
                forge_provider_api::ExecutionFault::EventStreamClosed,
            ))
        });
        for_start.started().await?;
        accepted
    }
}

/// Reject unsupported mock input configuration before the receipt records dispatch.
fn validate_invocation(request: &PromptRequest) -> Result<(), ProviderError> {
    request.validate_turn_identity()?;
    validate_model_selection(&request.configuration.model)
}

/// Retain the native scripted operation without coupling its worker to a result waiter.
struct MockTurnDriver {
    session: Arc<MockSession>,
    scope: InvocationScope,
    input: Mutex<Option<MockRun>>,
}

struct MockRun {
    control: Arc<MockControl>,
    request: PromptRequest,
    script: Option<TestPromptScript>,
    cancelled: watch::Receiver<bool>,
    accepted: tokio::sync::oneshot::Sender<Result<InputAcceptance, ProviderError>>,
}

#[async_trait]
impl forge_provider_runtime::turn_runner::NativeTurnDriver for MockTurnDriver {
    /// Run the one admitted native script and retain exact terminal evidence.
    async fn run(&self, start: NativeTurnStart) -> Result<TurnResult, ProviderError> {
        let input = self
            .input
            .lock()
            .await
            .take()
            .expect("the retained runner starts its native driver once");
        let MockRun {
            control,
            request,
            script,
            cancelled,
            accepted,
        } = input;
        script::run_prompt(
            self.session.clone(),
            control,
            request,
            script,
            cancelled,
            accepted,
            start,
        )
        .await?;
        self.session
            .terminal
            .lock()
            .await
            .clone()
            .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol))
    }
    /// Signal the original script's cancellation channel without changing its result.
    async fn interrupt(&self) -> Result<(), ProviderError> {
        if let Some(active) = self
            .session
            .active
            .lock()
            .await
            .as_ref()
            .filter(|active| active.scope == self.scope)
        {
            active.cancelled.send_replace(true);
        }
        Ok(())
    }
    /// Collect the original script's resources independently of its terminal event.
    async fn collect(&self) -> Result<(), ProviderError> {
        if let Some(id) = self.session.collection_barrier.lock().await.take() {
            let hold = self.session.control.find(&self.session.owner, &id)?;
            self.session
                .control
                .arrive_hold(
                    hold,
                    &self.session.owner,
                    ExecutionMode::Default,
                    "Native collection".into(),
                )
                .await?;
        }
        Ok(())
    }
}
