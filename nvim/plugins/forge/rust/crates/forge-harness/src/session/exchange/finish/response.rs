use super::*;

/// Finish the reply after sending the turn's editor updates.
pub(super) fn prepare(
    session: &mut Session,
    active: &mut ActiveExchange,
    stream: &mut ProviderStream,
    start: &mut InputStart,
) -> Result<ExchangeAction> {
    let finalization = stream
        .finalization
        .as_mut()
        .context("finalization is missing")?;
    crate::error::ensure!(
        finalization.phase == FinalizationPhase::PreparingFinalResponse,
        "final response was not requested"
    );
    finish_input(session, finalization, start)?;
    let exchange = active.record();
    let value = CommandReply::Prompt(Box::new(PromptReceipt {
        exchange: SettledExchange {
            id: exchange.id.clone(),
            state: exchange.state(),
        },
        session: session.live_session_view()?,
        capability: session.capability.clone(),
    }));
    let mut events = std::mem::take(&mut finalization.events);
    if !finalization.exchange_event_queued {
        events.push(session.event(
            if exchange.awaiting_input() || !exchange.is_finished() {
                forge_protocol::contract::SessionEventName::ExchangeUpdated
            } else {
                forge_protocol::contract::SessionEventName::ExchangeComplete
            },
            ExchangeStatus {
                id: &exchange.id,
                state: exchange.state(),
            },
        )?);
        finalization.exchange_event_queued = true;
    }
    if !finalization.waiting_for_checks && matches!(stream.state, PromptState::Retry { .. }) {
        finalization.events = events;
        finalization.phase = FinalizationPhase::ResumeStale;
        return Ok(ExchangeAction::Wait);
    }
    prepare_final_response(
        session,
        finalization,
        active,
        value,
        events,
    )
}

/// Decide whether to keep the exchange open once the editor has its updates.
pub(super) fn updates_sent(
    session: &mut Session,
    active: &mut ActiveExchange,
    stream: &mut ProviderStream,
    start: &mut InputStart,
) -> Result<ExchangeAction> {
    let finalization = stream
        .finalization
        .as_mut()
        .context("finalization is missing")?;
    if finalization.phase == FinalizationPhase::FinalDrain {
        return after_reply(
            session,
            finalization,
            active.record(),
            &stream.prompt.request,
            &mut stream.steering,
        );
    }
    let exchange = active.record();
    let native_stopped = exchange.requires_user_input();
    let unknown_outcome = exchange.turn.last().is_some_and(|turn| {
        matches!(
            turn.state(),
            forge_exchange::turn::TurnState::Finished {
                outcome: forge_exchange::turn::TurnOutcome::Unknown,
            }
        )
    });
    if start.resume_when_answered
        && !native_stopped
        && !unknown_outcome
        && let Some(job) = send_ready_answers(session, active, &stream.prompt, start)?
    {
        finalization.phase = FinalizationPhase::SendingAnswers;
        return Ok(ExchangeAction::Run(job));
    }
    // A cancel can arrive after the last turn completes but before the exchange settles.
    let cancelled = matches!(
        finalization.collection,
        Some(StopReason::Cancel(_))
    );
    let outcome = match &finalization.outcome {
        Ok(_) if cancelled => crate::session::ExchangeOutcome::Cancelled,
        Ok(_) if unknown_outcome => crate::session::ExchangeOutcome::Unknown,
        Ok(_) if native_stopped => crate::session::ExchangeOutcome::Interrupted,
        Ok(_) => crate::session::ExchangeOutcome::Complete,
        Err(ProviderError::Cancelled) => crate::session::ExchangeOutcome::Cancelled,
        Err(ProviderError::Interrupted) => crate::session::ExchangeOutcome::Interrupted,
        Err(_) => crate::session::ExchangeOutcome::Failed,
    };
    if outcome == crate::session::ExchangeOutcome::Complete
        && let Some(planning) = start.planning.as_ref()
    {
        let exchange = active.record();
        let turn = crate::task::TaskTurnId {
            exchange_ordinal: exchange.ordinal,
            turn_ordinal: exchange.turn.len(),
        };
        if finalization.planning_progress_turn.as_ref() != Some(&turn) {
            save_plan_progress(session, planning, exchange, &turn)?;
            finalization.planning_progress_turn = Some(turn);
        }
    }
    use forge_provider_api::forge::TurnKind;
    let question_replies_sent = match stream.prompt.request.input.turn().kind() {
        TurnKind::QuestionResponse { response } => std::slice::from_ref(response),
        TurnKind::QuestionBatch { responses } => responses.as_slice(),
        _ => &[],
    };
    finalization.after_updates(
        session,
        &mut stream.checkpoint,
        active,
        outcome,
        question_replies_sent,
    )
}

/// Retain progress from the recorded planning response for exchange close.
fn save_plan_progress(
    session: &mut Session,
    context: &start::PlanningContext,
    exchange: &Exchange,
    turn: &crate::task::TaskTurnId,
) -> Result<()> {
    let Some(current) = session.tasks.current()? else {
        return Ok(());
    };
    let crate::task::WorkflowSnapshot::Plan { plan } = &current.workflow else {
        return Ok(());
    };
    if plan.artifact.id != context.plan_id || plan.paused
        || context.permit.validate_turn(Some(&current)).is_err()
    {
        return Ok(());
    }
    if context.discussion && plan.artifact.state == PlanState::AwaitingReview {
        return Ok(());
    }
    let snapshot = session.view.questions.snapshot();
    if snapshot.required_pending() || snapshot.required_in_exchange(&exchange.id) {
        return Ok(());
    }
    // Incomplete turns cannot advance check setup or planning.
    if !crate::session::tasks::latest_turn_completed_normally(exchange) {
        return Ok(());
    }
    let configured = context.configures_checks
        && (session.advance_configured_plan_now(Some(turn.clone()))?
            || !session.plan_is_configuring_checks()?);
    let Some(current) = session.tasks.current()? else {
        return Ok(());
    };
    let document = session.view.plan_file
        .read_working_document(&session.info.id, &context.plan_id)?;
    let progressed = configured
        || (!context.configures_checks && document.version != context.before_version);
    let (draft_changed, _) = session
        .view.plan_file
        .authoring_progress(&session.info.id, &document)?;
    match session.tasks.retain_plan_progress(
        &mut session.store,
        &current.permit(),
        exchange,
        progressed || draft_changed,
        session.clock.now_ms(),
    ) {
        Err(error) if matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_)) => {
            Ok(())
        }
        result => result,
    }
}

/// Save answers that arrived while the provider was explaining a choice.
fn send_ready_answers(
    session: &mut Session,
    active: &mut ActiveExchange,
    previous: &ProviderPrompt,
    start: &mut InputStart,
) -> Result<Option<ExchangeJob>> {
    if session.active_plan_has_review_questions()? || session.active_plan_awaits_input()? {
        return Ok(None);
    }
    let exchange = active.record();
    let Some(questions) = session.view.questions.interaction(&exchange.id) else {
        return Ok(None);
    };
    if questions.current_question().is_some() {
        return Ok(None);
    }
    #[derive(serde::Serialize)]
    struct QuestionAnswered<'a> {
        exchange_id: &'a str,
        question: &'a crate::plan::PlanQuestionSet,
        answer: &'a [crate::plan::PlanQuestionAnswer],
    }
    let event = session.event(
        forge_protocol::contract::SessionEventName::QuestionAnswered,
        QuestionAnswered {
            exchange_id: &exchange.id,
            question: &questions.question_set,
            answer: &questions.answer,
        },
    )?;
    let input = PlanPrompt::workflow_answers(&questions);
    let answered = exchange.with_question_answers(questions, session.clock.now_ms())?;
    session.store.consume_exchange_answers(&answered)?;
    active.attach(Arc::new(answered));

    let mode = session.task_prompt_mode()?;
    if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) {
        let task = session.tasks.current()?.context("planning task disappeared")?;
        start.planning = Some(
            session.planning_context(&task, mode)?
                .context("planning question lost its task")?,
        );
    }
    let prompt = session.prompt_for_answers(previous, ProviderInput::new(input), mode)?;
    Ok(Some(ExchangeJob::SendAnswers {
        updates: session.pending_updates_with_events(Vec::new(), vec![event])?,
        prompt: Box::new(prompt),
    }))
}

/// Start the answer prompt only once the editor has the answer and Stop is still clear.
pub(super) fn answers_sent(
    session: &mut Session,
    stream: &mut ProviderStream,
    start: &mut InputStart,
    prompt: ProviderPrompt,
) -> Result<ExchangeAction> {
    let finalization = stream.finalization.as_mut().context("finalization is missing")?;
    crate::error::ensure!(
        finalization.phase == FinalizationPhase::SendingAnswers,
        "no answer update was pending"
    );
    start.resume_when_answered = false;
    if finalization.collection.is_some() {
        finalization.resume(Err(ProviderError::Cancelled), None)?;
        return Ok(ExchangeAction::Wait);
    }
    let task = session
        .tasks
        .current()?
        .filter(|task| task.entry_accepted());
    stream.task = task.as_ref().map(PromptTask::from);
    stream.prompt = prompt;
    stream.queue_prompt(None, RetryState::default());
    Ok(ExchangeAction::Wait)
}

/// Record the reply before waiting for the last updates.
pub(super) fn reply_sent(
    session: &mut Session,
    finalization: &mut ExchangeFinish,
    result: Result<()>,
    pinned_diff: Option<forge_exchange::change::PinnedDiffRevisions>,
) -> Result<ExchangeAction> {
    result?;
    if let Some(pinned) = pinned_diff {
        session.store.stage_diff_revisions(pinned);
    }
    crate::error::ensure!(
        finalization.phase == FinalizationPhase::SendingReply,
        "unexpected final reply"
    );
    finalization.phase = FinalizationPhase::FinalDrain;
    Ok(ExchangeAction::WaitForUpdates)
}

fn finish_input(
    session: &mut Session,
    finalization: &mut ExchangeFinish,
    start: &mut InputStart,
) -> Result<()> {
    if finalization.input_finalized {
        return Ok(());
    }
    if start.reset_check_setup {
        session.check_setup = false;
        start.reset_check_setup = false;
    }
    if let Some(discussion) = start.question_discussion.take() {
        session.finish_question_discussion(discussion)?;
    }
    if let crate::session::input::InputKind::QuestionFollowUp { exchange_id } = &start.kind {
        session.view.questions.finish_follow_up(exchange_id)?;
    }
    finalization.input_finalized = true;
    Ok(())
}

fn prepare_final_response(
    session: &mut Session,
    finalization: &mut ExchangeFinish,
    active: &mut ActiveExchange,
    value: CommandReply,
    events: Vec<SessionEvent>,
) -> Result<ExchangeAction> {
    session.refresh_input_schedule()?;
    let response = if matches!(finalization.outcome, Err(ProviderError::Interrupted)) {
        let (code, message) = if session.provider_runtime.provider.session_lost() {
            ("provider_session_lost", "Provider session binding was lost")
        } else {
            ("turn_interrupted", "Provider turn interrupted")
        };
        Err(ProtocolError::new(code, message))
    } else if matches!(finalization.outcome, Err(ProviderError::Cancelled)) {
        let message = if finalization.collection == Some(StopReason::Pause) {
            "Turn interrupted to apply configuration"
        } else {
            "Turn cancelled by user"
        };
        let code = if finalization.collection == Some(StopReason::Pause) {
            "turn_reconfigured"
        } else {
            "turn_cancelled"
        };
        Err(ProtocolError::new(code, message))
    } else {
        Ok(value)
    };
    let published = session.live_exchange(&active.record().id)?;
    let still_live = published.is_some();
    let patch = match published {
        Some(published) if std::ptr::eq(published.as_ref(), active.record()) => {
            session.update_exchange_status(active.record())?
        }
        Some(_) => session.update_shared_exchange(active.shared_mut())?,
        None => session.idle_status_change()?,
    };
    let linked_diff = if still_live && finalization.outcome.is_ok() {
        prepare_linked_diff(session, active.record())
    } else {
        None
    };
    let updates = session.pending_updates_with_events(
        vec![SessionUpdate::DocumentChanged(patch)],
        events,
    )?;
    finalization.reply = Some(response);
    finalization.phase = FinalizationPhase::SendingReply;
    Ok(ExchangeAction::Run(
        ExchangeJob::SendResponse(updates, linked_diff),
    ))
}

fn prepare_linked_diff(
    session: &Session,
    exchange: &Exchange,
) -> Option<Box<crate::session::timeline::linked_diff::Capture>> {
    let crate::workspace::WorkspaceKind::Git(workspace) = &session.runtime.workspace_kind else {
        return None;
    };
    if session.info.purpose != crate::session::SessionPurpose::Chat {
        return None;
    }
    crate::session::timeline::linked_diff::Capture::prepare(
        workspace,
        &session.runtime.repositories,
        exchange,
    )
    .map(Box::new)
}

fn after_reply(
    session: &mut Session,
    finalization: &mut ExchangeFinish,
    exchange: &Exchange,
    request: &ProviderRequest,
    steering: &mut ProviderSteering,
) -> Result<ExchangeAction> {
    if session.checkpoint.is_some()
        && finalization.closing_checkpoint.is_none()
        && exchange.state() == ExchangeState::Finalizing
        && exchange.finalization_error.is_none()
    {
        let outcome = exchange.finalization_outcome().context("missing admitted close outcome")?;
        let job = session.prepare_final_checkpoint(exchange, outcome)?;
        finalization.phase = FinalizationPhase::SettlementCheckpoint;
        return Ok(ExchangeAction::Run(ExchangeJob::FinalCheckpoint(Box::new(job))));
    }
    finalization.begin_acknowledgment()?;
    let requirement = settlement_requirement(session, finalization, request)?;
    // Stop accepting input before draining the queue.
    steering.active.retire();
    let mut unsent: Vec<_> = steering.deferred.drain(..).collect();
    while let Some(input) = steering.active.try_receive() {
        unsent.push(input);
    }
    Ok(ExchangeAction::Run(ExchangeJob::AcknowledgeTurn {
        cell: finalization.settlement.clone(), requirement, unsent,
    }))
}

fn settlement_requirement(
    session: &Session,
    finalization: &ExchangeFinish,
    request: &ProviderRequest,
) -> Result<SettlementRequirement> {
    use crate::session::provider::submission::SubmissionRetirement;
    let mut requirement = SettlementRequirement::Native;
    if finalization.collection.is_some()
        && matches!(finalization.outcome, Err(ProviderError::Cancelled))
        && let Some(receipt) = &request.submission
        && matches!(receipt.retire_prepared()?, SubmissionRetirement::Cancelled)
    {
        requirement = SettlementRequirement::CancelledBeforeSend;
    }
    if matches!(finalization.outcome, Err(ProviderError::Interrupted | ProviderError::Cancelled))
        && session.provider_runtime.provider.session_lost()
    {
        return Ok(SettlementRequirement::LostBinding(session.provider_runtime.provider.clone()));
    }
    Ok(requirement)
}
