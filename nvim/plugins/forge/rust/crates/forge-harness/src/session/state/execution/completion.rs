use crate::session::state::*;

impl SessionState {
    /// Stage clarification feedback and retain the original invocation's tool authority.
    pub(crate) fn prepare_owned_clarification(
        &mut self,
        interaction: &mut Exchange,
        previous: &ProviderRequest,
        admission: &mut ForegroundAdmission,
    ) -> Result<Option<(ProviderRequest, Vec<SessionEvent>)>> {
        let Some(clarification) = &admission.clarification else {
            return Ok(None);
        };
        let now = self.clock.now_ms();
        let mut events = Vec::new();
        let (prompt, mode) = match clarification {
            execution::admission::ClarificationContext::Interaction => {
                if self.active_plan_has_review_questions()? || self.active_plan_awaits_input()? {
                    return Ok(None);
                }
                let Some(elicitation) = self.questions.interaction(&interaction.id) else {
                    return Ok(None);
                };
                if elicitation.current_question().is_some() {
                    return Ok(None);
                }
                let mut candidate = interaction.clone();
                candidate.set_elicitation(None);
                let feedback = elicitation.feedback();
                if candidate.check_setup.is_some()
                    && elicitation.answer.iter().any(|answer| {
                        answer.source == crate::session::ResolutionSource::User
                            && !matches!(answer.response, PlanQuestionResponse::Skipped)
                    })
                {
                    candidate.check_setup = Some(crate::session::checks::CheckSetupState::Reviewed);
                }
                candidate.set_awaiting_input(false);
                candidate.node_list.visit_mut(|node| {
                    if let ExchangeNode::QuestionPresented {
                        question, answer, ..
                    } = node
                        && question.id == elicitation.question_set.id
                    {
                        *answer = Some(feedback.as_str().into());
                    }
                });
                candidate.append_question_input(
                    crate::session::InputIntent::Answer,
                    feedback.clone(),
                    crate::session::QuestionInput {
                        set_id: elicitation.question_set.id.clone(),
                        question_id: None,
                        answer: elicitation.answer.clone(),
                    },
                    now,
                )?;
                self.store
                    .settle_interaction_question(&candidate, None, now)?;
                events.push(self.event(
                    forge_protocol::contract::SessionEventName::QuestionAnswered,
                    QuestionAnswered {
                        exchange_id: &candidate.id,
                        question: &elicitation.question_set,
                        answer: &elicitation.answer,
                    },
                )?);
                *interaction = candidate;
                (
                    match crate::session::planning::resolved_questions(&elicitation) {
                        Some(answers) => forge_provider_api::forge::TurnInput::new(
                            forge_provider_api::forge::TurnKind::WorkflowAnswers { answers },
                        ),
                        None => crate::session::planning::task_step(
                            forge_provider_api::forge::TaskStep::AnswersResolved,
                        ),
                    },
                    self.task_prompt_mode()?,
                )
            }
            execution::admission::ClarificationContext::Plan { plan_id } => {
                let mut plan = self.resident_foreground_plan()?;
                crate::error::ensure!(
                    plan.id == *plan_id,
                    "active plan changed after clarification"
                );
                if plan.elicitation.is_none()
                    && matches!(plan.state, PlanState::Generating | PlanState::Revising)
                {
                    let runtime = self.observer.admission.runtime()?;
                    let withdrawal = runtime
                        .plan_lifecycle
                        .question_withdrawal
                        .as_deref()
                        .filter(|item| {
                            item.plan_id == *plan_id && item.model_revision == plan.model_revision
                        })
                        .context("withdrawn planning question has no lifecycle record")?;
                    (
                        PlanPrompt::withdrawn(
                            withdrawal
                                .answer
                                .as_deref()
                                .unwrap_or("no material decision remains"),
                        ),
                        PromptMode::Plan,
                    )
                } else {
                    let Some(elicitation) = plan.elicitation.as_ref() else {
                        return Ok(None);
                    };
                    if elicitation.current_question().is_some() {
                        return Ok(None);
                    }
                    let elicitation = plan
                        .elicitation
                        .take()
                        .context("active plan has no elicitation state")?;
                    let feedback = elicitation.feedback();
                    let question = elicitation.question_set.clone();
                    for pending in &question.questions {
                        let response = Some(
                            elicitation
                                .answer
                                .iter()
                                .find(|item| item.question_id == pending.id)
                                .map(|item| item.response.clone())
                                .unwrap_or(PlanQuestionResponse::Skipped),
                        );
                        plan.question_ledger.resolve(pending, response, now);
                    }
                    PlanStateMachine::apply(&mut plan, PlanEvent::FeedbackConsumed, now)?;
                    plan.generation.reset_no_progress();
                    let task = self
                        .task_controller
                        .current()?
                        .context("planning task disappeared")?;
                    let permit = task.permit();
                    let document = self
                        .plan_file
                        .read_working_document(&self.session.id, plan_id)?;
                    let event = interaction.commit_question_feedback(
                        feedback.clone(),
                        crate::session::QuestionInput {
                            set_id: question.id.clone(),
                            question_id: None,
                            answer: elicitation.answer.clone(),
                        },
                        now,
                        |staged| {
                            let lifecycle = PlanLifecycleRecord {
                                title: plan.title.clone(),
                                anchor: Some(crate::session::planning::ExchangeAnchor::capture(
                                    staged,
                                )),
                                id: Uuid::new_v4().to_string(),
                                session_id: self.session.id.clone(),
                                plan_id: plan.id.clone(),
                                kind: PlanLifecycleKind::QuestionAnswered,
                                model_revision: plan.model_revision,
                                user_revision: plan.user_revision,
                                overall_comment: None,
                                annotation: Vec::new(),
                                question: Some(question),
                                answer: Some(feedback),
                                created_at_ms: now,
                            };
                            let event = self.event(
                                forge_protocol::contract::SessionEventName::PlanQuestionAnswered,
                                PlanLifecycle {
                                    plan: Some(&plan),
                                    lifecycle: Some(&lifecycle),
                                },
                            )?;
                            self.task_controller.apply_with_plan_document(
                                &mut self.store,
                                &permit,
                                self.plan_file.guard_working_document(&document),
                                crate::session::tasks::TaskEvent::PlanArtifactUpdated(Box::new(
                                    plan,
                                )),
                                crate::history::TaskEffects {
                                    lifecycle: vec![lifecycle],
                                    borrowed_exchange: Some(staged),
                                    ..Default::default()
                                },
                                now,
                            )?;
                            Ok::<_, crate::HarnessError>(event)
                        },
                    )?;
                    events.push(event);
                    (
                        match crate::session::planning::resolved_questions(&elicitation) {
                            Some(answers) => PlanPrompt::feedback(answers),
                            None => PlanPrompt::withdrawn("no questions were recorded"),
                        },
                        PromptMode::Plan,
                    )
                }
            }
        };
        if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) {
            let task = self
                .task_controller
                .current()?
                .context("planning task disappeared")?;
            admission.planning = Some(
                self.planning_context(&task, mode)?
                    .context("planning continuation lost its task")?,
            );
        }
        let request =
            self.refresh_owned_continuation_request(previous, ProviderInput::new(prompt), mode)?;
        Ok(Some((request, events)))
    }

    /// Refresh control state while preserving the retained invocation's tool and completion scopes.
    pub(crate) fn refresh_owned_continuation_request(
        &self,
        previous: &ProviderRequest,
        input: ProviderInput,
        mode: PromptMode,
    ) -> Result<ProviderRequest> {
        let mut request = self.provider_request(input, mode)?;
        if let (Some(current), Some(old)) =
            (&mut request.control_context, &previous.control_context)
        {
            current.provider_completion = old.provider_completion.clone();
            current.checkpoint = old.checkpoint.clone();
            current.tool_admission = old.tool_admission.clone();
            current.checks = old.checks.clone();
            current.repository = old.repository.clone();
            current.harness = old.harness.clone();
            current.lsp = old.lsp.clone();
            current.execution = old.execution.clone();
        }
        request.provider_session_id = previous
            .provider_session_id
            .clone()
            .or(request.provider_session_id);
        request.submission = None;
        request.pending_inputs = Default::default();
        request.pending_message_ids.clear();
        Ok(request)
    }

    /// Finalize a synchronous session command and stage its ordered presentation.
    pub(crate) fn prepare_foreground_command(
        &mut self,
        admission: &mut ForegroundAdmission,
    ) -> Result<ForegroundAction> {
        let mut result = admission
            .command_result
            .take()
            .context("foreground command result is missing")?;
        let admitted = result.is_ok();
        let submission_update = self.prepare_prompt_admission(admitted)?;
        let _submission = admission.take_submission()?;
        if let Err(error) = self.refresh_input_schedule() {
            result = Err(error.context("publish input deadline"));
        }
        let patch = self.reconcile_timeline()?;
        let id = admission.request.id;
        let (response, events) = match result {
            Ok((value, events)) => (PreparedResponse::Success(value), events),
            Err(error) => (
                PreparedResponse::Failure(Response::failure(
                    id,
                    crate::session::state::request_failure_code(&error),
                    error.display_message(),
                )),
                Vec::new(),
            ),
        };
        let delivery = self.prepare_provider_delivery(AppliedProviderEvent::Effects(vec![
            submission_update,
            AppliedProviderEvent::Timeline(patch.into_change()),
        ]))?;
        admission.command_response = Some(ForegroundResult {
            response,
            event: Vec::new(),
        });
        if events.is_empty() {
            Ok(ForegroundAction::Effect(ForegroundJob::CommandPublication(
                delivery,
            )))
        } else {
            admission.command_delivery = Some(delivery);
            Ok(ForegroundAction::Effect(ForegroundJob::CommandEvents(
                events,
            )))
        }
    }

    /// Continue the retained invocation until all accepted inputs settle.
    pub(crate) fn complete_foreground_native(
        &mut self,
        dispatch: &mut TurnTransaction,
        outcome: ForegroundOutcome,
    ) -> Result<ForegroundAction> {
        let TurnTransaction::Running {
            transaction,
            admission,
        } = dispatch
        else {
            crate::error::bail!("native completion has no running owner");
        };
        let (mut output, question_override) = match outcome {
            ForegroundOutcome::NativeReady(Ok(output)) => (output, None),
            ForegroundOutcome::NativeReady(Err(error))
                if error.is_clean_cancellation()
                    || matches!(error, ProviderError::Interrupted)
                    || (self.provider_runtime.provider.session_lost()
                        && matches!(error.outcome(), ProviderError::InputNotConsumed(None))) =>
            {
                let stopped = if transaction.collection.is_some() || error.is_clean_cancellation() {
                    ProviderError::Cancelled
                } else {
                    if self.provider_runtime.provider.session_lost() {
                        self.reject_terminal_requests(
                            transaction,
                            "provider session binding was lost",
                        )?;
                    }
                    ProviderError::Interrupted
                };
                if matches!(stopped, ProviderError::Cancelled)
                    && (super::cancellation::restores_prompt(transaction)
                        || (transaction.engine.forced_stop_requested()
                            && matches!(
                                transaction.collection,
                                Some(ForegroundCollection::Cancel(_))
                            )))
                {
                    return self.settle_collected_cancellation(dispatch);
                }
                let paused = transaction.state.interaction.present_clock_stop(self)?;
                let paused = self.prepare_provider_delivery(AppliedProviderEvent::Timeline(
                    paused.into_change(),
                ))?;
                transaction.observation_publication_in_flight = true;
                if let Some(finalization) = transaction.finalization.as_mut() {
                    // A continuation turn reuses the envelope that already owns the submission.
                    finalization.mode = transaction.mode;
                    finalization.resume_stopped(stopped)?;
                } else {
                    let submission = admission.take_submission()?;
                    let events = std::mem::take(&mut admission.events);
                    transaction.finalization =
                        Some(execution::settlement::ForegroundFinalization::new(
                            submission,
                            transaction.mode,
                            events,
                            Err(stopped),
                            transaction.settlement.clone(),
                            None,
                            transaction.collection,
                        ));
                }
                let old = std::mem::replace(dispatch, TurnTransaction::Transitioning);
                let TurnTransaction::Running {
                    transaction,
                    admission,
                } = old
                else {
                    unreachable!("running owner checked above")
                };
                *dispatch = TurnTransaction::Finalizing {
                    transaction,
                    admission,
                };
                return Ok(ForegroundAction::Effect(
                    ForegroundJob::ObservationPublication(paused),
                ));
            }
            ForegroundOutcome::NativeReady(Err(error)) => {
                self.reject_terminal_requests(
                    transaction,
                    "native turn failed before terminal settlement",
                )?;
                let recovery = crate::session::recovery::Recovery::native(
                    &error,
                    transaction.settlement.checkout()?.ticket(),
                );
                return self.fail_foreground_with(transaction, error.into(), recovery);
            }
            ForegroundOutcome::RequiredQuestion {
                ready: Ok(mut ready),
                completion,
            } => {
                ready.merge_native(completion.native.clone());
                (ready, Some(*completion))
            }
            ForegroundOutcome::RequiredQuestion {
                ready: Err(error),
                completion,
            } if error.is_clean_cancellation() => {
                let native = completion.native.clone();
                let mut retained = (*completion).clone();
                for batch in transaction.settlement.batches()? {
                    retained.merge_execution(batch.completion);
                }
                retained.merge_native(native);
                (retained, Some(*completion))
            }
            ForegroundOutcome::RequiredQuestion {
                ready: Err(error), ..
            } => return self.fail_foreground(transaction, error.into()),
        };
        output.dispatched_task_permit = transaction.dispatched_task_permit.clone();
        output.dispatched_execution_id = transaction.dispatched_execution_id.clone();
        output.dispatched_entry_id = transaction.dispatched_entry_id.clone();
        let explicit_continuation =
            self.requires_explicit_continuation(transaction.state.interaction.record())?;
        let user_decision = question_override.is_some()
            || output.plan_question.is_some()
            || output.question_withdrawal.is_some()
            || output.plan_submit.is_some()
            || output.control_error.is_some()
            || output.evidence.structured_blocked
            || transaction.state.interaction.record().awaiting_input();
        transaction.request.provider_session_id = output
            .provider_session_id
            .clone()
            .or(transaction.request.provider_session_id.clone());
        if !user_decision && transaction.collection.is_none() {
            if !explicit_continuation {
                while let Some(input) = transaction.steering.active.try_receive() {
                    transaction.steering.deferred.push_back(input);
                }
                // Generated inputs can continue this exchange. Return ordinary follow-ups to
                // the owner so their next admission allocates a new exchange.
                let deferred = &mut transaction.steering.deferred;
                for _ in 0..deferred.len() {
                    let input = deferred.pop_front().expect("deferred input");
                    if let Some(input) = input.release_as_follow_up()? {
                        deferred.push_back(input);
                    }
                }
            }
            if !explicit_continuation
                && let Some(command) = transaction.steering.deferred.pop_front()
            {
                transaction.request.input = if let Some(submission) = command.input.submission() {
                    submission.record()?.request.input
                } else {
                    ProviderInput::from_user_text(command.input.text().to_owned())
                        .with_attachments(command.input.attachments().to_vec())
                };
                transaction.request.submission = command.input.submission();
                transaction.request.pending_inputs = Default::default();
                transaction.request.pending_message_ids.clear();
                if let Some(submission) = &transaction.request.submission
                    && let Some(id) = submission.record()?.input_message_id
                    && self.pending.contains(&id)
                {
                    transaction.request.pending_message_ids.push(id);
                }
                let provider = ProviderSubmission {
                    request: transaction.request.clone(),
                    engine: transaction.engine.clone(),
                    sink: transaction.provider_event_sink.clone(),
                    store: self.submission_store.clone(),
                    continuation: Some(command),
                    settlement: transaction.settlement.clone(),
                    retry: Default::default(),
                };
                transaction.native.restart(provider.run())?;
                transaction.native_open = true;
                transaction.question_enabled = true;
                return Ok(ForegroundAction::Wait);
            }
        }
        // Close parent admission before checkpoint work can make this exchange terminal.
        // Retain queued, undispatched inputs for the final settlement to return safely.
        transaction.steering.active.retire();
        crate::error::ensure!(
            self.host_settlement()
                .as_ref()
                .is_some_and(|cell| Arc::ptr_eq(cell, &transaction.settlement)),
            "foreground settlement owner changed"
        );
        // Native work is over, so the exchange's clock stops here. Finalization still captures
        // a checkpoint before the exchange settles, and an unpublished pause would leave the
        // editor counting from the last running snapshot until then, above the settled duration.
        // The paused snapshot is published before host effects run, which wait for it to drain.
        let paused = transaction.state.interaction.present_clock_stop(self)?;
        let paused =
            self.prepare_provider_delivery(AppliedProviderEvent::Timeline(paused.into_change()))?;
        transaction.observation_publication_in_flight = true;
        if let Some(finalization) = transaction.finalization.as_mut() {
            finalization.mode = transaction.mode;
            finalization.resume_native(output, question_override)?;
        } else {
            let submission = admission.take_submission()?;
            let events = std::mem::take(&mut admission.events);
            transaction.finalization = Some(execution::settlement::ForegroundFinalization::new(
                submission,
                transaction.mode,
                events,
                Ok(output),
                transaction.settlement.clone(),
                question_override,
                transaction.collection,
            ));
        }
        let old = std::mem::replace(dispatch, TurnTransaction::Transitioning);
        let TurnTransaction::Running {
            transaction,
            admission,
        } = old
        else {
            unreachable!("running owner checked above")
        };
        *dispatch = TurnTransaction::Finalizing {
            transaction,
            admission,
        };
        Ok(ForegroundAction::Effect(
            ForegroundJob::ObservationPublication(paused),
        ))
    }
}
