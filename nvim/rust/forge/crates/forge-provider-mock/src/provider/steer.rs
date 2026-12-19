use super::*;

impl MockProvider {
    pub(super) async fn steer(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<SteeringAcceptance, ProviderError> {
        let payload = (binding.clone(), request.identity());
        let operation = MockOperation::new(context.clone());
        let native_operation = operation.clone();
        let native = self.clone();
        let native_binding = binding.clone();
        let cleanup_binding = binding.clone();
        let cleanup_scope = request.scope.clone();
        let cleanup = self.clone();
        self.operations
            .turn_steer
            .observe(
                context,
                ProviderOperation::TurnSteer,
                payload,
                async move {
                    let completed = native_operation.clone();
                    let result = native
                        .input_steer_native(native_operation, &native_binding, request)
                        .await;
                    completed.complete();
                    result
                },
                move |reason| {
                    let (observation, dispatched) =
                        operation.interrupt(reason, ProviderOperation::TurnSteer);
                    Interruption::new(observation, async move {
                        match dispatched {
                            NativeDispatch::Preparing => Ok(()),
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

    async fn input_steer_native(
        &self,
        operation: MockOperation,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<session::SteeringAcceptance, ProviderError> {
        let session = self.binding(binding, ProviderOperation::TurnSteer).await?;
        // A held steer answers once its turn ends or is interrupted, as a provider does that
        // answers a steer only when the turn ends, or once termination has removed its binding, as
        // a killed process ends the requests still waiting on it.
        if self
            .control
            .held_steer
            .lock_unpoisoned()
            .contains(&session.owner)
        {
            let active_turn = session
                .active
                .lock()
                .await
                .as_ref()
                .filter(|invocation| invocation.scope == request.scope)
                .map(|invocation| (invocation.cancelled.subscribe(), invocation.settled.subscribe()));
            if let Some((mut cancelled, mut settled)) = active_turn {
                loop {
                    let terminated = self.control.terminated.notified();
                    tokio::pin!(terminated);
                    terminated.as_mut().enable();
                    if !self.bindings.lock().await.contains_key(binding) {
                        return Err(failure(
                            ProviderOperation::TurnSteer,
                            ProviderFailureKind::BindingClosed,
                        ));
                    }
                    if *cancelled.borrow() || settled.borrow().is_some() {
                        // The interrupted or settled turn refuses the steer below.
                        break;
                    }
                    tokio::select! {
                        () = &mut terminated => {}
                        changed = cancelled.changed() => {
                            if changed.is_err() {
                                break;
                            }
                        }
                        changed = settled.changed() => {
                            if changed.is_err() {
                                break;
                            }
                        }
                    }
                }
            }
        }
        let _admission = session.admission.lock().await;
        ensure_open(&session, ProviderOperation::TurnSteer)?;
        {
            let active = session.active.lock().await;
            if active.as_ref().is_none_or(|invocation| {
                invocation.scope != request.scope
                    || *invocation.cancelled.borrow()
                    || !matches!(invocation.phase, MockInputPhase::Receiving(_))
            }) {
                return Err(failure(
                    ProviderOperation::TurnSteer,
                    ProviderFailureKind::WrongInvocation,
                ));
            }
        }
        let submission_id = request.delivery.submission_id().cloned();
        let sending = if let Some(receipt) = request.delivery.receipt() {
            let attempt = receipt.attempt_id()?;
            if session
                .receipts
                .lock()
                .await
                .contains_key(&(receipt.id().clone(), attempt.clone()))
            {
                return Err(failure(
                    ProviderOperation::TurnSteer,
                    ProviderFailureKind::HistoryConflict,
                ));
            }
            let history = session
                .binding
                .provider_session_id
                .as_ref()
                .map(ProviderSessionId::as_str)
                .unwrap_or_default();
            let token = RecoveryToken::new(
                format!(
                    "mock-sending\n{}\n{}\n{history}",
                    receipt.id().as_str(),
                    attempt.as_str()
                )
                .into_bytes(),
            )
            .map_err(|_| failure(ProviderOperation::TurnSteer, ProviderFailureKind::Protocol))?;
            receipt.clone().record_sending(Some(token)).await?;
            Some((receipt.clone(), attempt))
        } else {
            None
        };
        let mut text = render_turn(&request.input);
        if !request.attachments.is_empty() {
            let attachments = request
                .attachments
                .iter()
                .map(|attachment| attachment.context.as_str())
                .collect::<Vec<_>>()
                .join("\n");
            text = format!("{attachments}\n\n{text}");
        }
        {
            let mut active = session.active.lock().await;
            ensure_open(&session, ProviderOperation::TurnSteer)?;
            let invocation = active
                .as_mut()
                .filter(|invocation| {
                    invocation.scope == request.scope && !*invocation.cancelled.borrow()
                })
                .ok_or_else(|| {
                    failure(
                        ProviderOperation::TurnSteer,
                        ProviderFailureKind::WrongInvocation,
                    )
                })?;
            let MockInputPhase::Receiving(pending) = &mut invocation.phase else {
                return Err(failure(
                    ProviderOperation::TurnSteer,
                    ProviderFailureKind::WrongInvocation,
                ));
            };
            if let Err(error) = operation.dispatch(ProviderOperation::TurnSteer) {
                drop(active);
                return Err(match request.delivery.receipt() {
                    Some(receipt) => reject_before_dispatch(receipt, error).await,
                    None => error,
                });
            }
            pending.push(MockSteering {
                text,
                submission: submission_id.clone(),
                covered: sending.as_ref().map(|(receipt, attempt)| {
                    CoveredInput::new(receipt.id().clone(), attempt.clone())
                }),
            });
        }
        if let Some((receipt, attempt)) = sending {
            let history = session
                .binding
                .provider_session_id
                .clone()
                .expect("mock history is allocated before input");
            let token = RecoveryToken::new(
                format!(
                    "mock-accepted\n{}\n{}\n{}",
                    receipt.id().as_str(),
                    attempt.as_str(),
                    history.as_str()
                )
                .into_bytes(),
            )
            .map_err(|_| failure(ProviderOperation::TurnSteer, ProviderFailureKind::Protocol))?;
            session
                .receipts
                .lock()
                .await
                .insert((receipt.id().clone(), attempt), history);
            receipt.record_accepted(Some(token)).await?;
        }
        Ok(match submission_id {
            Some(submission_id) => session::SteeringAcceptance::Tracked { submission_id },
            None => session::SteeringAcceptance::Context,
        })
    }
}
