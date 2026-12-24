use super::*;

impl Session {
    /// Stage clarification feedback and retain the original invocation's tool authority.
    pub(crate) fn prepare_owned_clarification(
        &mut self,
        interaction: &mut Exchange,
        previous: &ProviderRequest,
        start: &mut TurnStart,
    ) -> Result<Option<(ProviderRequest, Vec<SessionEvent>)>> {
        let Some(clarification) = &start.clarification else {
            return Ok(None);
        };
        let now = self.clock.now_ms();
        let mut events = Vec::new();
        let (prompt, mode) = match clarification {
            super::start::ClarificationContext::Interaction => {
                if self.active_plan_has_review_questions()? || self.active_plan_awaits_input()? {
                    return Ok(None);
                }
                let Some(elicitation) = self.observer.questions.interaction(&interaction.id) else {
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
            super::start::ClarificationContext::Plan { plan_id } => {
                let mut plan = self.foreground_plan()?;
                crate::error::ensure!(
                    plan.id == *plan_id,
                    "active plan changed after clarification"
                );
                if plan.elicitation.is_none()
                    && matches!(plan.state, PlanState::Generating | PlanState::Revising)
                {
                    let runtime = self.observer.session_cache.runtime()?;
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
                        .tasks
                        .current()?
                        .context("planning task disappeared")?;
                    let permit = task.permit();
                    let document = self
                        .observer.plan_file
                        .read_working_document(&self.info.id, plan_id)?;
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
                                session_id: self.info.id.clone(),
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
                            self.tasks.apply_with_plan_document(
                                &mut self.store,
                                &permit,
                                self.observer.plan_file.guard_working_document(&document),
                                crate::session::tasks::TaskEvent::PlanArtifactUpdated(Box::new(
                                    plan,
                                )),
                                crate::history::TaskRecords {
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
                .tasks
                .current()?
                .context("planning task disappeared")?;
            start.planning = Some(
                self.planning_context(&task, mode)?
                    .context("planning continuation lost its task")?,
            );
        }
        let request =
            self.continuation_request(previous, ProviderInput::new(prompt), mode)?;
        Ok(Some((request, events)))
    }

    /// Refresh the task settings and keep the open turn's tool scopes and callback channel.
    pub(crate) fn continuation_request(
        &self,
        previous: &ProviderRequest,
        input: ProviderInput,
        mode: PromptMode,
    ) -> Result<ProviderRequest> {
        let mut request = self.provider_request(input, mode)?;
        if let (Some(current), Some(old)) =
            (&mut request.control_context, &previous.control_context)
        {
            current.turn_updates = old.turn_updates.clone();
            current.tool_callbacks = old.tool_callbacks.clone();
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

    /// Apply a provider reply once earlier events, steering and question stops have settled.
    pub(super) fn apply_provider_reply(
        &mut self,
        foreground: &mut ForegroundTurn,
    ) -> Result<ForegroundAction> {
        let ForegroundTurn::Active { phase: TurnPhase::Running, transaction, .. } = foreground else {
            crate::error::bail!("provider reply has no running turn");
        };
        let reply = match transaction.native.take_reply()? {
            ProviderAttempt::Stale(pending) => {
                return self.refresh_stale_continuation(foreground, *pending);
            }
            ProviderAttempt::Ready(reply) => reply,
        };
        if let Err(error) = self.collect_foreground_observations(transaction) {
            return self.fail_foreground(transaction, error);
        }
        if transaction.question_stop_pending
            || !transaction.steering.pending.is_empty()
            || transaction.observation_publication_in_flight
            || !transaction.pending_session_observations.is_empty()
        {
            transaction.native.defer_reply(reply);
            return Ok(ForegroundAction::Wait);
        }
        if transaction.steering.refresh_readiness {
            transaction.wait_for_steering()?;
            return Ok(ForegroundAction::Wait);
        }
        self.finish_provider_turn(foreground, *reply)
    }

    fn finish_provider_turn(
        &mut self,
        foreground: &mut ForegroundTurn,
        reply: Result<TurnReport, ProviderError>,
    ) -> Result<ForegroundAction> {
        let ForegroundTurn::Active {
            phase: phase @ TurnPhase::Running,
            transaction,
            start,
        } = foreground else {
            crate::error::bail!("provider reply has no running turn");
        };
        let question = transaction.question_override.take();
        let outcome = match (reply, question.as_ref()) {
            (Ok(mut report), question) => {
                if let Some(question) = question {
                    report.merge_native(question.native.clone());
                }
                Ok(report)
            }
            (Err(error), Some(question)) if error.is_clean_cancellation() => {
                Ok(transaction.settlement.interrupted_report(question.clone())?)
            }
            (Err(error), Some(_)) => return self.fail_foreground(transaction, error.into()),
            (Err(error), None)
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
                    return self.settle_collected_cancellation(foreground);
                }
                Err(stopped)
            }
            (Err(error), None) => {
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
        };
        if let Ok(report) = &outcome {
            if self.continue_steering(transaction, report, question.is_some())? {
                return Ok(ForegroundAction::Wait);
            }
            // Close parent admission before checkpoint work can make this exchange terminal.
            // Retain queued, unsent inputs for the final settlement to return safely.
            transaction.steering.active.retire();
            crate::error::ensure!(
                self.turn_settlement.owns(&transaction.settlement),
                "foreground settlement owner changed"
            );
        }
        // Publish the paused clock before checkpointing can delay the final reply.
        let paused = self.pause_exchange(&mut transaction.context.exchange)?;
        let paused =
            self.pending_updates(vec![SessionUpdate::DocumentChanged(paused)])?;
        transaction.observation_publication_in_flight = true;
        if let Some(finalization) = transaction.finalization.as_mut() {
            finalization.mode = transaction.mode;
            finalization.resume(outcome, question)?;
        } else {
            let submission = start.take_submission()?;
            let events = std::mem::take(&mut start.events);
            transaction.finalization = Some(super::settlement::ForegroundFinalization::new(
                submission,
                transaction.mode,
                events,
                outcome,
                transaction.settlement.clone(),
                question,
                transaction.collection,
            ));
        }
        *phase = TurnPhase::Finalizing;
        Ok(ForegroundAction::Run(
            ForegroundJob::Publish(TurnPublication::Observation, paused),
        ))
    }

    fn continue_steering(
        &self,
        transaction: &mut RunningTurn,
        report: &TurnReport,
        question_pending: bool,
    ) -> Result<bool> {
        if let Some(id) = &report.provider_session_id {
            transaction.request.provider_session_id = Some(id.clone());
        }
        let exchange = transaction.context.exchange.record();
        if question_pending
            || report.plan_submit.is_some()
            || report.control_error.is_some()
            || exchange.awaiting_input()
            || transaction.collection.is_some()
            || exchange.requires_explicit_continuation()
        {
            return Ok(false);
        }
        let Some(command) = transaction.steering.next_continuation()? else {
            return Ok(false);
        };
        transaction.request.submission = command.input.submission();
        let record = transaction.request.submission.as_ref()
            .map(|submission| submission.record()).transpose()?;
        transaction.request.input = if let Some(record) = &record {
            record.request.input.clone()
        } else {
            ProviderInput::from_user_text(command.input.text().to_owned())
                .with_attachments(command.input.attachments().to_vec())
        };
        transaction.request.pending_inputs = Default::default();
        transaction.request.pending_message_ids.clear();
        if let Some(id) = record.as_ref().and_then(|record| record.input_message_id.as_ref())
            && self.observer.input.pending.contains(id)
        {
            transaction.request.pending_message_ids.push(id.clone());
        }
        transaction.queue_continuation(self, Some(command), Default::default())?;
        Ok(true)
    }
}

impl ProviderSteering {
    fn next_continuation(&mut self) -> Result<Option<crate::session::provider::SteerCommand>> {
        while let Some(input) = self.active.try_receive() {
            self.deferred.push_back(input);
        }
        // Generated inputs continue this exchange. Ordinary follow-ups start their own.
        for _ in 0..self.deferred.len() {
            let input = self.deferred.pop_front().expect("deferred input");
            if let Some(input) = input.release_as_follow_up()? {
                self.deferred.push_back(input);
            }
        }
        Ok(self.deferred.pop_front())
    }
}

impl RunningTurn {
    /// Wait for steering accepted before its start and terminal events reached the stream.
    fn wait_for_steering(&mut self) -> Result<()> {
        let mut checkout = self.settlement.checkout()?;
        drop(checkout.take());
        let engine = self.engine.clone();
        let scope = self.context.scope.clone();
        let settlement = self.settlement.clone();
        self.native.spawn(async move {
            let refreshed = engine.wait_ready(scope).await?;
            settlement.set_batches(refreshed.batches)?;
            checkout.replace(refreshed.ticket);
            Ok(ProviderAttempt::Ready(Box::new(refreshed.outcome)))
        });
        self.steering.refresh_readiness = false;
        Ok(())
    }

    pub(super) fn queue_continuation(
        &mut self,
        session: &Session,
        command: Option<crate::session::provider::SteerCommand>,
        retry: crate::session::provider::retry::RetryState,
    ) -> Result<()> {
        self.native.queue(ProviderSubmission {
            request: self.request.clone(),
            engine: self.engine.clone(),
            sink: self.provider_event_sink.clone(),
            store: session.submission_store.clone(),
            continuation: command,
            settlement: self.settlement.clone(),
            retry,
        })?;
        self.question_enabled = true;
        Ok(())
    }
}
