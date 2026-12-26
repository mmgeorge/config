use super::*;

impl MockProvider {
    pub(super) async fn steer(
        &self,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<(), ProviderError> {
        let session = self.binding(binding, ProviderOperation::TurnSteer).await?;
        // A held steer answers once its turn ends or is interrupted, as a provider does that
        // answers a steer only when the turn ends, or once termination has removed its binding, as
        // a killed process ends the requests still waiting on it.
        if self
            .control
            .held_steer
            .lock_unpoisoned()
            .contains(&session.thread_id)
        {
            let active_turn = session
                .active
                .lock()
                .await
                .as_ref()
                .filter(|invocation| invocation.scope == request.scope)
                .map(|invocation| {
                    (
                        invocation.cancelled.subscribe(),
                        invocation.settled.subscribe(),
                    )
                });
            if let Some((mut cancelled, mut settled)) = active_turn {
                loop {
                    let terminated = self.control.terminated.notified();
                    tokio::pin!(terminated);
                    terminated.as_mut().enable();
                    if !self.bindings.lock().await.contains_key(binding) {
                        return Err(failure(
                            ProviderOperation::TurnSteer,
                            ProviderErrorKind::BindingClosed,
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
                    ProviderErrorKind::WrongInvocation,
                ));
            }
        }
        let receipt = &request.receipt;
        let attempt = receipt.attempt_id()?;
        if session
            .accepted_inputs
            .lock()
            .await
            .contains_key(&(receipt.id().clone(), attempt.clone()))
        {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderErrorKind::HistoryConflict,
            ));
        }
        receipt.clone().record_sending().await?;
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
                        ProviderErrorKind::WrongInvocation,
                    )
                })?;
            let MockInputPhase::Receiving(pending) = &mut invocation.phase else {
                return Err(failure(
                    ProviderOperation::TurnSteer,
                    ProviderErrorKind::WrongInvocation,
                ));
            };
            if let Err(error) = running_operation::start_mutation() {
                drop(active);
                return Err(reject_before_send(receipt, error).await);
            }
            pending.push(MockSteering {
                text,
                covered: CoveredInput::new(receipt.id().clone(), attempt.clone()),
            });
        }
        let history = session
            .binding
            .provider_session_id
            .clone()
            .expect("mock history is allocated before input");
        session
            .accepted_inputs
            .lock()
            .await
            .insert((receipt.id().clone(), attempt), history);
        receipt.clone().record_accepted().await?;
        Ok(())
    }
}
