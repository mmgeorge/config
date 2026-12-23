//! Admit caller intent and internal facts into the driver at the start of each step.

use super::*;

impl Session {
    /// Admit caller intent and internal evidence without running nested lifecycle commands.
    pub(super) async fn receive(
        &mut self,
        event: OwnerEvent,
        pending: &mut VecDeque<QueuedTurn>,
        admission: OwnerIntake<'_>,
        messages: &mut Option<MessageSender>,
        broker: &Mutex<HarnessBroker>,
        context: OwnerUpdateContext<'_>,
    ) {
        let OwnerIntake {
            checks_pending,
            active,
            foreground_target,
            steering: steering_admission,
        } = admission;
        let OwnerUpdateContext {
            services,
            session,
            step,
        } = context;
        // Resolve readiness under the owner before consuming any capability-bearing delivery offer.
        let event = match event {
            OwnerEvent::InputReady {
                id,
                messages: output,
                reply,
            } => {
                *messages = Some(output.clone());
                match self
                    .prepare_candidate_offer(
                        &output,
                        active.is_some() || !pending.is_empty(),
                        checks_pending,
                        steering_admission,
                        broker,
                        OwnerUpdateContext {
                            services,
                            session,
                            step,
                        },
                    )
                    .await
                {
                    Ok(CandidateAdmission::Foreground(offer)) => OwnerEvent::InputOffer {
                        offer,
                        messages: output,
                        reply: InputOfferReply::Ready { id, reply },
                    },
                    Ok(CandidateAdmission::Steering(offer)) => OwnerEvent::SteeringOffer {
                        offer,
                        messages: output,
                        reply: InputOfferReply::Ready { id, reply },
                    },
                    Ok(CandidateAdmission::Waiting) => {
                        notify_input_readiness(
                            id,
                            reply,
                            Ok(InputReadiness::Waiting),
                            session,
                            None,
                            step,
                        );
                        return;
                    }
                    Ok(CandidateAdmission::WaitExecution) => {
                        notify_input_readiness(
                            id,
                            reply,
                            Ok(InputReadiness::WaitExecution),
                            session,
                            None,
                            step,
                        );
                        return;
                    }
                    Err(error) => {
                        notify_input_readiness(id, reply, Err(error), session, None, step);
                        return;
                    }
                }
            }
            event => event,
        };
        match event {
            OwnerEvent::PlanQuestionAnswer { answer, reply } => {
                if self.inbox.commands.storage_unavailable() {
                    let _ = reply.send(Err(crate::session::QuestionEventError::AdmissionClosed));
                    return;
                }
                let operation = answer.operation_id().to_owned();
                let permit = QuestionUpdatePermit::for_update_step(session);
                let result = crate::session::plan_question::commit(&permit, &answer, services);
                if result.is_ok() {
                    self.question_inputs.request();
                    services.input.changed.notify_one();
                }
                let code = result
                    .as_ref()
                    .err()
                    .map(crate::session::QuestionEventError::code);
                let observed = reply.send(result).is_ok();
                tracing::debug!(
                    session,
                    step,
                    ?operation,
                    ?code,
                    observed,
                    "plan question answer resolved"
                );
            }
            OwnerEvent::QuestionChange { change, reply } => {
                if self.inbox.commands.storage_unavailable() {
                    let _ = reply.send(Err(crate::session::QuestionEventError::AdmissionClosed));
                    return;
                }
                if change.tool_call().is_some() {
                    self.stage_question_tool(crate::session::question_tool::QuestionTool::Change {
                        change,
                        reply,
                    });
                    return;
                }
                if let Err(error) = self.question_waits.update(services, session, step)
                    && error.error().requires_storage_fence()
                {
                    self.inbox.commands.retention_failed(session, step);
                    services.execution.close();
                }
                let result = change.apply(&services.questions, &services.tasks);
                if result.is_ok() {
                    self.question_inputs.request();
                    services.input.changed.notify_one();
                    let _ = crate::session::question_input::present_question_change(services);
                }
                let _ = reply.send(result);
            }
            OwnerEvent::QuestionCreate { creation, reply } => {
                self.stage_question_tool(crate::session::question_tool::QuestionTool::Create {
                    creation,
                    reply,
                });
            }
            OwnerEvent::QuestionWait { creation, reply } => {
                self.stage_question_tool(crate::session::question_tool::QuestionTool::Wait {
                    creation: creation.waiting(),
                    reply,
                });
            }
            #[cfg(test)]
            OwnerEvent::QuestionsReady {
                messages: output,
                reply,
            } => {
                if let Some(output) = output {
                    *messages = Some(output);
                }
                self.question_inputs.request();
                let result = self
                    .question_inputs
                    .update(services, messages.as_ref())
                    .and_then(|progress| {
                        progress.ok_or(crate::session::QuestionInputError::ObservationLost)
                    });
                let _ = reply.send(result);
            }

            OwnerEvent::InputReady { .. } => {
                unreachable!("readiness is resolved before delivery admission")
            }
            OwnerEvent::SteeringOffer {
                offer,
                messages: output,
                reply,
            } => {
                let SteeringOffer {
                    input,
                    direct,
                    control,
                    order,
                } = offer;
                *messages = Some(output.clone());
                let unavailable = active.is_some()
                    || matches!(steering_admission, SteeringAdmission::Closed)
                    || self.inbox.receiver.is_closed()
                    || self.inbox.commands.has_pending()
                    || services.binding_lost()
                    || services.tasks.configuration_is_uncertain()
                    || self.inbox.commands.storage_unavailable()
                    || !pending.is_empty()
                    || self
                        .inputs
                        .prompt
                        .as_ref()
                        .is_some_and(InputSend::blocks_input_admission)
                    || self.inputs.steering.len()
                        >= crate::session::provider::SteeringLane::CAPACITY
                    || self.inputs.steering.contains_key(&input.id)
                    || !matches!(self.execution_state, ExecutionState::Ready);
                let outcome = async {
                    if unavailable {
                        return Ok(false);
                    }
                    let store = &services.input;
                    let snapshot = store.snapshot().map_err(InputOfferError::Queue)?;
                    let outbox_reply = direct.is_some();
                    let Some(message) = direct.map(|message| *message).or_else(|| {
                        snapshot
                            .messages
                            .iter()
                            .find(|message| {
                                message.id == input.id.as_str()
                                    && message.revision == input.revision
                            })
                            .cloned()
                    }) else {
                        return Ok(false);
                    };
                    if !steering_input_eligible(
                        &message,
                        services,
                        outbox_reply,
                        steering_admission,
                    )? || snapshot.suspended
                        && !outbox_reply
                        && !matches!(
                            message.purpose,
                            crate::session::input::InputPurpose::Question { .. }
                                | crate::session::input::InputPurpose::Clarification { .. }
                        )
                        || *services.cancellation.subscribe().borrow()
                    {
                        return Ok(false);
                    }
                    if !crate::session::question_input::delivery_is_current(
                        services,
                        &message,
                        outbox_reply,
                    )
                    .map_err(InputOfferError::Queue)?
                    {
                        return Ok(false);
                    }
                    let mut broker = broker.lock().await;
                    let Some(parent) = broker
                        .parent_input
                        .capture()
                        .filter(crate::session::provider::SteeringTarget::is_open)
                    else {
                        return Ok(false);
                    };
                    if let crate::session::input::InputPurpose::CheckResult { exchange_id, .. } =
                        &message.purpose
                        && parent
                            .exchange()
                            .is_none_or(|owner| owner.as_str() != exchange_id)
                    {
                        return Ok(false);
                    }
                    let view = broker
                        .owner_control_view()
                        .map_err(InputOfferError::Queue)?;
                    publish_input_events(
                        view.events,
                        Some(&output),
                        services,
                        session,
                        &input,
                        step,
                    );
                    let target = SteeringRoute::parent(
                        parent,
                        broker.execution_registry(),
                        crate::session::provider::ThreadOwner::root(session),
                    );
                    if outbox_reply {
                        self.inputs.steering.insert(
                            input.id.clone(),
                            InputSend::start_steering(
                                message,
                                control,
                                order,
                                target,
                                output.clone(),
                                services,
                            ),
                        );
                        return Ok(true);
                    }
                    let Some(claim) = store
                        .claim(
                            input.id.as_str(),
                            input.revision,
                            crate::session::input::InputRoute::Steering,
                        )
                        .map_err(InputOfferError::Queue)?
                    else {
                        return Ok(false);
                    };
                    let message = claim.message;
                    self.inputs.steering.insert(
                        input.id.clone(),
                        InputSend::start_steering(
                            message,
                            control,
                            order,
                            target,
                            output.clone(),
                            services,
                        ),
                    );
                    if let Some(update) = claim.update {
                        publish_input_observation(update, Some(&output), services, session, step);
                    }
                    Ok(true)
                }
                .await;
                notify_input_offer(reply, outcome, session, &input, step);
            }
            OwnerEvent::InputOffer {
                offer,
                messages: output,
                reply,
            } => {
                let PromptOffer {
                    input,
                    direct,
                    execution,
                    control,
                } = offer;
                *messages = Some(output.clone());
                if active.is_some()
                    || self.inbox.receiver.is_closed()
                    || self.inbox.commands.has_pending()
                    || services.binding_lost()
                    || services.tasks.configuration_is_uncertain()
                    || self.inbox.commands.storage_unavailable()
                    || self.inputs.prompt.is_some()
                    || !self.inputs.steering.is_empty()
                    || !pending.is_empty()
                    || !matches!(self.execution_state, ExecutionState::Ready)
                {
                    drop(control);
                    drop(execution);
                    notify_input_offer(reply, Ok(false), session, &input, step);
                    return;
                }
                if let Some(selected) = direct {
                    let result = async {
                        let mut broker = broker.lock().await;
                        let view = broker
                            .owner_control_view()
                            .map_err(InputOfferError::Queue)?;
                        let open = view.selection.is_some();
                        let result_delivery = matches!(
                            selected.purpose,
                            crate::session::input::InputPurpose::CheckResult { .. }
                        );
                        publish_input_events(
                            view.events,
                            Some(&output),
                            services,
                            session,
                            &input,
                            step,
                        );
                        if !result_delivery
                            && (checks_pending
                                || open
                                    && !matches!(
                                        selected.purpose,
                                        crate::session::input::InputPurpose::Question { .. }
                                            | crate::session::input::InputPurpose::Clarification { .. }
                                    ))
                        {
                            return Ok(false);
                        }
                        let snapshot = services.input.snapshot().map_err(InputOfferError::Queue)?;
                        let current = match &selected.purpose {
                            crate::session::input::InputPurpose::CheckResult { exchange_id, .. } => {
                                if broker.waiting_exchange_id() != Some(exchange_id.as_str()) {
                                    return Ok(false);
                                }
                                crate::session::deliverable::pending(
                                    services,
                                    exchange_id,
                                    None,
                                    |_| false,
                                )
                                .map_err(InputOfferError::Queue)?
                            }
                            crate::session::input::InputPurpose::Question { .. } => {
                                crate::session::question_input::pending_reply(
                                    services,
                                    None,
                                    |_| false,
                                )
                                .map_err(InputOfferError::Queue)?
                            }
                            crate::session::input::InputPurpose::Clarification { .. } => {
                                crate::session::question_input::pending_clarification(services)
                                    .map_err(InputOfferError::Queue)?
                            }
                            crate::session::input::InputPurpose::QuestionContinuation { .. }
                            | crate::session::input::InputPurpose::ExplicitQuestionContinuation { .. } => {
                                crate::session::question_input::pending_continuation(
                                    services, &snapshot,
                                )
                                .map_err(InputOfferError::Queue)?
                            }
                            _ => {
                                let current =
                                    services.tasks.current().map_err(InputOfferError::Queue)?;
                                crate::session::task_input::pending(
                                    services,
                                    current.as_ref(),
                                    &snapshot,
                                )?
                            }
                        };
                        let Some(current) = current else {
                            return Ok(false);
                        };
                        if current.id != selected.id
                            || !crate::session::question_input::delivery_is_current(
                                services, &current, true,
                            )
                            .map_err(InputOfferError::Queue)?
                        {
                            return Ok(false);
                        }
                        services.cancellation.arm();
                        self.inputs.prompt = Some(InputSend::start(
                            current,
                            execution,
                            control,
                            Some(output.clone()),
                            None,
                            services,
                        ));
                        Ok(true)
                    }
                    .await;
                    notify_input_offer(reply, result, session, &input, step);
                    return;
                }
                let selected =
                    (|| -> Result<Option<crate::session::input::InputMessage>, InputOfferError> {
                        let snapshot = services.input.snapshot().map_err(InputOfferError::Queue)?;
                        let Some(message) = snapshot.messages.iter().find(|message| {
                            message.id == input.id.as_str() && message.revision == input.revision
                        }) else {
                            return Ok(None);
                        };
                        if !crate::session::input::input_purpose_is_current(
                            &services.tasks,
                            &services.questions,
                            &message.purpose,
                            &services.root,
                            services.observer.session_id(),
                        )
                        .map_err(InputOfferError::Authority)?
                        {
                            return Ok(None);
                        }
                        let ready = services
                            .observer
                            .input_readiness()
                            .map_err(InputOfferError::Queue)?;
                        if !ready.turn_offer_gates().admit(message) {
                            return Ok(None);
                        }
                        Ok(Some(message.clone()))
                    })();
                match selected {
                    Ok(Some(message)) => {
                        let mut check_owner = None;
                        if message.purpose.is_composer_input() {
                            let gate = broker.lock().await.exchange_waiting_for_deliverables();
                            match gate {
                                Ok(None) => {}
                                Ok(Some(owner))
                                    if foreground_target.is_none()
                                        && message.steering_kind()
                                            == Some(
                                                crate::session::input::SteeringInputKind::User,
                                            ) =>
                                {
                                    check_owner = Some(owner);
                                }
                                other => {
                                    let outcome =
                                        other.map(|_| false).map_err(InputOfferError::Queue);
                                    notify_input_offer(reply, outcome, session, &input, step);
                                    return;
                                }
                            }
                        }
                        if message.intent == crate::session::input::InputIntent::Queue {
                            let view = broker.lock().await.owner_control_view();
                            match view {
                                Ok(view) => {
                                    publish_input_events(
                                        view.events,
                                        Some(&output),
                                        services,
                                        session,
                                        &input,
                                        step,
                                    );
                                }
                                Err(error) => {
                                    drop(control);
                                    drop(execution);
                                    notify_input_offer(
                                        reply,
                                        Err(InputOfferError::Queue(error)),
                                        session,
                                        &input,
                                        step,
                                    );
                                    return;
                                }
                            }
                        }
                        let store = &services.input;
                        let claim = if check_owner.is_some() {
                            store.claim_steering_turn(input.id.as_str(), input.revision)
                        } else {
                            store.claim(
                                input.id.as_str(),
                                input.revision,
                                crate::session::input::InputRoute::Turn,
                            )
                        };
                        let claim = match claim {
                            Ok(Some(claim)) => claim,
                            Ok(None) => {
                                drop(control);
                                drop(execution);
                                notify_input_offer(reply, Ok(false), session, &input, step);
                                return;
                            }
                            Err(error) => {
                                drop(control);
                                drop(execution);
                                notify_input_offer(
                                    reply,
                                    Err(InputOfferError::Queue(error)),
                                    session,
                                    &input,
                                    step,
                                );
                                return;
                            }
                        };
                        if let Some(update) = claim.update {
                            publish_input_observation(
                                update,
                                Some(&output),
                                services,
                                session,
                                step,
                            );
                        }
                        let message = claim.message;
                        services.cancellation.arm();
                        self.inputs.prompt = Some(InputSend::start(
                            message,
                            execution,
                            control,
                            Some(output.clone()),
                            check_owner,
                            services,
                        ));
                        notify_input_offer(reply, Ok(true), session, &input, step);
                    }
                    Ok(None) => {
                        drop(control);
                        drop(execution);
                        notify_input_offer(reply, Ok(false), session, &input, step);
                    }
                    Err(error) => {
                        drop(control);
                        drop(execution);
                        notify_input_offer(reply, Err(error), session, &input, step);
                    }
                }
            }
            OwnerEvent::CommandStorageFailed(reason) => {
                tracing::error!(session, step, ?reason, "command storage failed");
                self.inbox.commands.retention_failed(session, step);
            }
            OwnerEvent::Command {
                request,
                messages: output,
                reply,
            } => {
                let request = *request;
                if let Some(output) = output {
                    *messages = Some(output);
                }
                let observed = active.map(|command| command.observer_command(&request.id));
                let stop_target = if matches!(&request.command, Command::CancelExchange(cancel) if cancel.steering.is_empty())
                {
                    foreground_target
                } else {
                    None
                };
                self.inbox.commands.admit(
                    CommandAdmission {
                        stop_target,
                        request,
                        reply,
                    },
                    observed,
                    session,
                    step,
                );
            }
            OwnerEvent::ApprovalTimeout { schedule_revision } => {
                self.pending_approval_timeout = Some(schedule_revision);
            }
            OwnerEvent::RecoverObservation { inbox, reply } => {
                // A failed owner never reopens execution, so a recovery would restart the
                // provider for nothing and leave the caller waiting on it; report the cause.
                if self.execution_state == ExecutionState::Failed {
                    let reason = self
                        .failure_reason
                        .clone()
                        .expect("failed execution retains its cause");
                    let _ = reply.send(Err(
                        crate::session::provider_lifecycle::ProviderLifecycleFailure::SessionUnavailable(
                            reason,
                        ),
                    ));
                    return;
                }
                self.restart
                    .request(inbox, &services.observer.session_events(), reply);
            }
            OwnerEvent::ProviderInitialized {
                initialized,
                messages: output,
                reply,
            } => {
                if let Some(output) = output.as_ref() {
                    *messages = Some(output.clone());
                }
                let mut result = if self.inbox.commands.storage_unavailable() {
                    Err(crate::session::provider_lifecycle::ProviderLifecycleFailure::StateUnavailable)
                } else {
                    let mut broker = broker.lock().await;
                    initialized.and_then(|initialized| initialized.commit(&mut broker))
                };
                if result.is_ok() {
                    let catalog = { broker.lock().await.provider_session_settings() };
                    match catalog {
                        Ok(catalog) => {
                            services.provider.publish(catalog).await;
                        }
                        Err(_) => result = Err(
                            crate::session::provider_lifecycle::ProviderLifecycleFailure::StateUnavailable,
                        ),
                    }
                }
                if matches!(
                    &result,
                    Err(crate::session::provider_lifecycle::ProviderLifecycleFailure::StateUnavailable)
                ) {
                    self.execution_fail(services);
                }
                let _ = reply.send(result);
            }
            OwnerEvent::AttachPublications { messages: output } => {
                if messages.as_ref().is_none_or(MessageSender::is_closed) {
                    *messages = Some(output);
                }
            }
            OwnerEvent::ProviderReady {
                messages: output,
                reply,
            } => {
                if messages.is_none() {
                    *messages = output.clone();
                }
                let observed = {
                    let mut broker = broker.lock().await;
                    self.inputs
                        .pending
                        .observe_acceptance(services)
                        .map_err(crate::error::HarnessError::from)
                        .and_then(|()| broker.drain_session_events())
                };
                let observed = observed
                    .and_then(|events| {
                        for event in events {
                            retain_publication(event, output.as_ref(), services, session, step)?;
                        }
                        Ok(())
                    })
                    .map_err(ProviderObservationError::Commit);
                if let Err(ProviderObservationError::Commit(error)) = &observed
                    && error.chain().any(|cause| {
                        cause.downcast_ref::<forge_provider_api::ExecutionFault>()
                            == Some(&forge_provider_api::ExecutionFault::ExecutionOwnershipConflict)
                    })
                {}
                let _ = reply.send(observed);
            }
            OwnerEvent::ReconnectSnapshot { reply } => {
                if self.reconnect_requests.len() >= OWNER_QUEUE_CAPACITY {
                    let _ = reply.send(Err(crate::session::ReconnectError::QueueFull));
                } else {
                    self.reconnect_requests.push_back(reply);
                }
            }
            OwnerEvent::ReconnectConfirmed {
                confirmation,
                messages: output,
                reply,
            } => {
                let result = confirmation.confirm(services);
                if result.is_ok() && output.is_some() {
                    *messages = output;
                }
                let _ = reply.send(result);
            }
            OwnerEvent::Status { id, reply } => {
                let _ = reply.send(
                    self.inbox
                        .commands
                        .committed(&id)
                        .map_err(|_| ExecuteCommandError::ObservationLost),
                );
            }
            OwnerEvent::Close => {
                for request in self.reconnect_requests.drain(..) {
                    let _ = request.send(Err(crate::session::ReconnectError::OwnerClosed));
                }
                self.question_waits.close();
                self.inbox.receiver.close();
                self.inbox.commands.close(session, step);
            }
        }
    }
}
