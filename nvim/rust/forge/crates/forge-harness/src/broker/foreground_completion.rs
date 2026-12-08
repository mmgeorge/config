use super::*;

impl HarnessBroker {
    /// Stage clarification feedback and retain the original invocation's tool authority.
    pub(crate) fn prepare_owned_clarification(
        &mut self,
        interaction: &mut Exchange,
        previous: &ProviderRequest,
        admission: &mut foreground_dispatch::ForegroundAdmission,
    ) -> Result<Option<(ProviderRequest, Vec<SessionEvent>)>> {
        let Some(clarification) = &admission.clarification else {
            return Ok(None);
        };
        let now = self.clock.now_ms();
        let mut events = Vec::new();
        let (prompt, mode) = match clarification {
            foreground_dispatch::ClarificationContext::Interaction => {
                if self.active_plan_has_review_questions()? || self.active_plan_awaits_input()? {
                    return Ok(None);
                }
                let Some(mut candidate) = self.find_active_interaction_elicitation()? else {
                    return Ok(None);
                };
                anyhow::ensure!(
                    candidate.id == interaction.id,
                    "clarification exchange changed"
                );
                if candidate
                    .elicitation()
                    .is_none_or(|elicitation| elicitation.current_question().is_some())
                {
                    return Ok(None);
                }
                let elicitation = candidate
                    .take_elicitation()
                    .context("active interaction has no elicitation state")?;
                let feedback = elicitation.feedback();
                if candidate.check_setup.is_some()
                    && elicitation.answer.iter().any(|answer| {
                        answer.source == crate::session::ResolutionSource::User
                            && !matches!(answer.response, PlanQuestionResponse::Skipped)
                    })
                {
                    candidate.check_setup = Some(crate::checks::CheckSetupState::Reviewed);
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
                    crate::exchange::InputIntent::Answer,
                    feedback.clone(),
                    crate::exchange::QuestionInput {
                        set_id: elicitation.question_set.id.clone(),
                        question_id: None,
                        answer: elicitation.answer.clone(),
                    },
                    now,
                )?;
                self.store
                    .settle_interaction_question(&candidate, None, now)?;
                events.push(self.event(
                    "question_answered",
                    json!({"exchange_id":candidate.id,
                    "question":elicitation.question_set,"answer":elicitation.answer}),
                )?);
                *interaction = candidate;
                (
                    match crate::plan::resolved_questions(&elicitation) {
                        Some(answers) => forge_provider_api::forge::TurnInput::new(
                            forge_provider_api::forge::TurnKind::WorkflowAnswers { answers },
                        ),
                        None => crate::plan::task_step(
                            forge_provider_api::forge::TaskStep::AnswersResolved,
                        ),
                    },
                    self.task_prompt_mode()?,
                )
            }
            foreground_dispatch::ClarificationContext::Plan { plan_id } => {
                let mut plan = self
                    .store
                    .load_plan(plan_id)?
                    .context("active plan record is missing after clarification")?;
                if plan.elicitation.is_none()
                    && matches!(plan.state, PlanState::Generating | PlanState::Revising)
                {
                    let withdrawal = self
                        .store
                        .list_plan_lifecycle(&self.session.id)?
                        .into_iter()
                        .rev()
                        .find(|item| {
                            item.plan_id == *plan_id
                                && item.kind == PlanLifecycleKind::QuestionWithdrawn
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
                        crate::exchange::QuestionInput {
                            set_id: question.id.clone(),
                            question_id: None,
                            answer: elicitation.answer.clone(),
                        },
                        now,
                        |staged| {
                            let lifecycle = PlanLifecycleRecord {
                                title: plan.title.clone(),
                                anchor: Some(crate::plan::ExchangeAnchor::capture(staged)),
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
                                "plan_question_answered",
                                json!({"plan":plan,"lifecycle":lifecycle}),
                            )?;
                            self.task_controller.apply_with_plan_document(
                                &mut self.store,
                                &permit,
                                self.plan_file.guard_working_document(&document),
                                crate::task::TaskEvent::PlanArtifactUpdated(Box::new(plan)),
                                crate::storage::TaskEffects {
                                    lifecycle: vec![lifecycle],
                                    borrowed_exchange: Some(staged),
                                    ..Default::default()
                                },
                                now,
                            )?;
                            Ok(event)
                        },
                    )?;
                    events.push(event);
                    (
                        match crate::plan::resolved_questions(&elicitation) {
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
            current.tool_watchdog = old.tool_watchdog.clone();
            current.agent = old.agent.clone();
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
        request.recovered_input = Default::default();
        Ok(request)
    }

    /// Finalize a synchronous session command and stage its ordered presentation.
    pub(crate) fn prepare_foreground_command(
        &mut self,
        admission: &mut foreground_dispatch::ForegroundAdmission,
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
        self.active_wait_projection = None;
        let patch = self.reconcile_after_dispatch()?;
        let id = admission.request.id;
        let (response, events) = match result {
            Ok((value, events)) => (Response::success(id, value)?, events),
            Err(error) => (
                Response::failure(
                    id,
                    super::request_failure_code(&error),
                    crate::storage::error_message(&error),
                ),
                Vec::new(),
            ),
        };
        let delivery = self.prepare_provider_delivery(AppliedProviderEvent::Effects(vec![
            submission_update,
            AppliedProviderEvent::Timeline(patch),
        ]))?;
        admission.command_response = Some(DispatchResult {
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

    /// Continue the retained invocation until its child and user inputs are settled.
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
            anyhow::bail!("native completion has no running owner");
        };
        self.acknowledge_user_child_reports(&transaction.state.scope)?;
        if let Some(timeout) = transaction.native.watchdog.timeout()? {
            if transaction.collection.is_none() {
                return self.handle_foreground_timeout(transaction, timeout);
            }
            // A cancel or restart took this turn before its elapsed deadline was examined, so the
            // collected outcome settles it and a cancelled prompt can still be restored. Claiming
            // the report keeps the session's tool monitor from later publishing a stale timeout
            // and collecting the already settled invocation.
            timeout.claim_report();
        }
        // A restart that finds the parent waiting for its children wakes the result the parent
        // parked for them. The parent's request is unfinished, because the reports it waited for
        // never arrive, so the result settles as the stopped turn the restart runs again, exactly
        // as a running turn's restart does. Finalizing it as complete captured a checkpoint over
        // the delegation tree and ended the exchange with nothing left to continue it.
        // The restart settles the children before this result wakes, and their last report
        // clears the wait projection, so the projection alone missed a result that woke late:
        // it finalized, and the exchange ended cancelled without running the parent again.
        let waiting_for_children = transaction.collection_met_parked_result
            || self
                .active_wait_projection
                .as_ref()
                .is_some_and(|wait| wait.exchange_id == transaction.state.interaction.id);
        let outcome = match outcome {
            ForegroundOutcome::NativeReady(Ok(_))
                if waiting_for_children
                    && transaction.collection == Some(ForegroundCollection::Restart) =>
            {
                ForegroundOutcome::NativeReady(Err(ProviderError::Cancelled))
            }
            outcome => outcome,
        };
        let (mut output, question_override) = match outcome {
            ForegroundOutcome::NativeReady(Ok(output)) => (output, None),
            ForegroundOutcome::NativeReady(Err(error))
                if error.is_clean_cancellation() || matches!(error, ProviderError::Interrupted) =>
            {
                let stopped = if transaction.collection.is_some() || error.is_clean_cancellation() {
                    ProviderError::Cancelled
                } else {
                    ProviderError::Interrupted
                };
                if matches!(stopped, ProviderError::Cancelled)
                    && Self::cancellation_restores_prompt(transaction)
                {
                    return self.settle_collected_cancellation(dispatch);
                }
                let paused = self.present_clock_stop(&mut transaction.state.interaction)?;
                let paused =
                    self.prepare_provider_delivery(AppliedProviderEvent::Timeline(paused))?;
                transaction.observation_publication_in_flight = true;
                if let Some(finalization) = transaction.finalization.as_mut() {
                    // A continuation turn reuses the envelope that already owns the submission.
                    finalization.mode = transaction.mode;
                    finalization.resume_stopped(stopped)?;
                } else {
                    let submission = admission.take_submission()?;
                    let events = std::mem::take(&mut admission.events);
                    transaction.finalization =
                        Some(foreground_finalization::ForegroundFinalization::new(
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
                return self.fail_foreground(transaction, error.into());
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
        for task in &transaction.attached_results {
            self.acknowledge_agent_result(task)?;
        }
        transaction.attached_results.clear();
        // Native readiness follows the drained observations. Those reductions have already
        // persisted the exchange, and acknowledging child reports updates only their tasks.
        self.store
            .verify_committed_exchange(&transaction.state.interaction)?;
        let stopped_child = self.requires_explicit_continuation(&transaction.state.interaction)?;
        let user_decision = question_override.is_some()
            || output.plan_question.is_some()
            || output.question_withdrawal.is_some()
            || output.plan_submit.is_some()
            || output.control_error.is_some()
            || output.evidence.structured_blocked
            || transaction.state.interaction.awaiting_input();
        transaction.request.provider_session_id = output
            .provider_session_id
            .clone()
            .or(transaction.request.provider_session_id.clone());
        // A cancellation marks this turn collecting when it is admitted, before its acquisition
        // has interrupted the children, so a result the parent had parked for its children wakes
        // here with them still running. Finalization captures a checkpoint that requires a
        // settled delegation tree, so the result stays parked until the interrupted children
        // settle; their completions bump the agent revision that unparks it. Finalizing at once
        // failed the cancelled turn on the descendant guard instead of cancelling it.
        if matches!(
            transaction.collection,
            Some(ForegroundCollection::Cancel(_))
        ) && self
            .agent_coordinator
            .has_active_task(&transaction.state.interaction.id)
        {
            transaction.pending_native_ready = Some(Ok(output));
            transaction.native_ready_awaits_children = true;
            return Ok(ForegroundAction::Wait);
        }
        // A child stop that requires authorization suppresses automatic continuation, but running
        // siblings still own the exchange: finalizing now would capture an unsettled tree.
        if !user_decision && transaction.collection.is_none() {
            if !stopped_child {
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
            if self.agent_coordinator.is_quiescing() {
                // Quiescence release bumps the agent revision, which unparks this result.
                transaction.pending_native_ready = Some(Ok(output));
                transaction.native_ready_parked = true;
                return Ok(ForegroundAction::Wait);
            }
            let exchange = &transaction.state.interaction;
            let ready_reports = if stopped_child {
                Vec::new()
            } else {
                self.store
                    .ready_child_reports(&exchange.session_id, &exchange.id)?
            };
            let waiting_for_children = if stopped_child {
                self.agent_coordinator.has_active_task(&exchange.id)
            } else {
                self.store
                    .has_open_child_work(&exchange.session_id, &exchange.id)?
            };
            let resume_input = !stopped_child && !transaction.steering.deferred.is_empty();
            let child_continuation = !resume_input && !ready_reports.is_empty();
            if (resume_input || child_continuation || !waiting_for_children)
                && self
                    .active_wait_projection
                    .as_ref()
                    .is_some_and(|wait| wait.exchange_id == transaction.state.interaction.id)
            {
                transaction.pending_native_ready = Some(Ok(output));
                let delivery = self
                    .publish_child_wait(transaction, crate::provider::ChildWaitEvent::Finished)?;
                return Ok(ForegroundAction::Effect(ForegroundJob::Publication(
                    delivery,
                )));
            }
            if resume_input || child_continuation {
                let reports = ready_reports
                    .iter()
                    .map(|(child_exchange_id, _)| {
                        let task = self
                            .agent_coordinator
                            .task_handle(child_exchange_id.as_str())
                            .context("ready child report has no restored assignment")?;
                        self.agent_result(&task)
                    })
                    .collect::<Result<Vec<_>>>()?;
                if child_continuation {
                    anyhow::ensure!(
                        transaction.continuation_count < self.goal_max_turns,
                        "child-result continuation reached the session turn limit"
                    );
                    transaction.continuation_count += 1;
                }
                let command = transaction.steering.deferred.pop_front();
                // The deferred input keeps the typed request its receipt owns. Child results join
                // that request or continue the parent's work on their own.
                let (input, submission) = if let Some(command) = &command {
                    let mut input = if let Some(submission) = &command.submission {
                        submission.record()?.request.input
                    } else {
                        ProviderInput::from_user_text(command.text.clone())
                            .with_attachments(command.attachments.clone())
                    };
                    input.push_child_results(reports);
                    (input, command.submission.clone())
                } else {
                    (
                        ProviderInput::new(
                            forge_provider_api::forge::TurnInput::child_continuation(reports)
                                .context("child continuation has no settled results")?,
                        ),
                        None,
                    )
                };
                transaction.request.input = input;
                transaction.request.submission = submission;
                transaction.request.recovered_input = Default::default();
                transaction.request.acknowledged_child_reports.clear();
                transaction.request.child_report_delivery_ids = ready_reports
                    .into_iter()
                    .map(|(_, delivery_id)| delivery_id)
                    .collect();
                let provider = ProviderSubmission {
                    request: transaction.request.clone(),
                    engine: transaction.engine.clone(),
                    sink: transaction.provider_event_sink.clone(),
                    trace: self.trace.clone(),
                    store: self.submission_store.clone(),
                    continuation: command,
                    settlement: transaction.settlement.clone(),
                    retry: Default::default(),
                };
                transaction.native.restart(provider.run())?;
                transaction.native_open = true;
                transaction.question_enabled = true;
                return Ok(ForegroundAction::Wait);
            }
            if waiting_for_children {
                transaction.pending_native_ready = Some(Ok(output));
                transaction.native_ready_parked = true;
                let agent_count = self.agent_coordinator.active_count();
                let prior = self
                    .active_wait_projection
                    .as_ref()
                    .filter(|wait| wait.exchange_id == transaction.state.interaction.id);
                let event = match prior {
                    Some(wait) if wait.agent_count == agent_count => {
                        return Ok(ForegroundAction::Wait);
                    }
                    Some(_) => crate::provider::ChildWaitEvent::Updated { agent_count },
                    None => crate::provider::ChildWaitEvent::Started { agent_count },
                };
                let delivery = self.publish_child_wait(transaction, event)?;
                return Ok(ForegroundAction::Effect(ForegroundJob::Publication(
                    delivery,
                )));
            }
        }
        // Close parent admission before checkpoint work can make this exchange terminal.
        // Retain queued, undispatched inputs for the final settlement to return safely.
        transaction.steering.active.retire();
        anyhow::ensure!(
            self.host_settlement()
                .as_ref()
                .is_some_and(|cell| Arc::ptr_eq(cell, &transaction.settlement)),
            "foreground settlement owner changed"
        );
        // Native work is over, so the exchange's clock stops here. Finalization still captures
        // a checkpoint before the exchange settles, and an unpublished pause would leave the
        // editor counting from the last running snapshot until then, above the settled duration.
        // The paused snapshot is published before host effects run, which wait for it to drain.
        let paused = self.present_clock_stop(&mut transaction.state.interaction)?;
        let paused = self.prepare_provider_delivery(AppliedProviderEvent::Timeline(paused))?;
        transaction.observation_publication_in_flight = true;
        if let Some(finalization) = transaction.finalization.as_mut() {
            finalization.mode = transaction.mode;
            finalization.resume_native(output, question_override)?;
        } else {
            let submission = admission.take_submission()?;
            let events = std::mem::take(&mut admission.events);
            transaction.finalization = Some(foreground_finalization::ForegroundFinalization::new(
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
