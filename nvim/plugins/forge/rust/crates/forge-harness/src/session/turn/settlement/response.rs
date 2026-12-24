use super::*;

/// Prepare the response after publishing turn updates.
pub(super) fn prepare(
    session: &mut Session,
    transaction: &mut RunningTurn,
    start: &mut TurnStart,
) -> Result<ForegroundAction> {
    let finalization = transaction
        .finalization
        .as_mut()
        .context("finalization is missing")?;
    crate::error::ensure!(
        finalization.phase == FinalizationPhase::PreparingFinalResponse,
        "final response was not requested"
    );
    finish_input(session, finalization, start)?;
    let exchange = transaction.context.exchange.record();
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
    if !finalization.waiting_for_checks && finalization.pending_stale_continuation.is_some() {
        finalization.events = events;
        finalization.phase = FinalizationPhase::ResumeStale;
        return Ok(ForegroundAction::Wait);
    }
    prepare_final_response(
        session,
        finalization,
        &mut transaction.context.exchange,
        value,
        events,
    )
}

/// Continue the turn or close it after publication drains.
pub(super) fn publication_drained(
    session: &mut Session,
    transaction: &mut RunningTurn,
    start: &mut TurnStart,
) -> Result<ForegroundAction> {
    let finalization = transaction
        .finalization
        .as_mut()
        .context("finalization is missing")?;
    if finalization.phase == FinalizationPhase::FinalDrain {
        return after_final_publication(
            session,
            finalization,
            transaction.context.exchange.record(),
            &transaction.request,
            &mut transaction.steering,
        );
    }
    let exchange = transaction.context.exchange.record();
    let native_stopped = exchange.requires_explicit_continuation();
    let unknown_outcome = exchange.turn.last().is_some_and(|turn| {
        matches!(
            turn.state(),
            forge_exchange::turn::TurnState::Finished {
                outcome: forge_exchange::turn::TurnOutcome::Unknown,
            }
        )
    });
    if !native_stopped
        && !unknown_outcome
        && let Some((request, events)) = session.prepare_owned_clarification(
            transaction.context.exchange.record_mut(),
            &transaction.request,
            start,
        )?
    {
        let pending_updates = session.pending_updates_with_events(Vec::new(), events)?;
        finalization.clarification_request = Some(request);
        finalization.phase = FinalizationPhase::ClarificationPublication;
        return Ok(ForegroundAction::Run(
            ForegroundJob::Publish(TurnPublication::Clarification, pending_updates),
        ));
    }
    // A cancel can arrive after the last turn completes but before the exchange settles.
    let cancelled = matches!(
        finalization.collection,
        Some(ForegroundCollection::Cancel(_))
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
        let exchange = transaction.context.exchange.record();
        let turn = crate::session::tasks::TaskTurnId {
            exchange_ordinal: exchange.ordinal,
            turn_ordinal: exchange.turn.len(),
        };
        if finalization.planning_progress_turn.as_ref() != Some(&turn) {
            plan::retain_progress(session, planning, exchange)?;
            finalization.planning_progress_turn = Some(turn);
        }
    }
    let runtime = transaction
        .context
        .runtime
        .as_mut()
        .context("finalization runtime is missing")?;
    use forge_provider_api::forge::TurnKind;
    let question_replies_sent = match transaction.request.input.turn().kind() {
        TurnKind::QuestionResponse { response } => std::slice::from_ref(response),
        TurnKind::QuestionBatch { responses } => responses.as_slice(),
        _ => &[],
    };
    finalization.after_host_publications(
        session,
        runtime,
        &mut transaction.context.exchange,
        outcome,
        question_replies_sent,
    )
}

/// Record final notifications before requesting the close barrier.
pub(super) fn published(
    session: &mut Session,
    finalization: &mut ForegroundFinalization,
    result: Result<()>,
    pinned_diff: Option<forge_exchange::change::PinnedDiffRevisions>,
) -> Result<ForegroundAction> {
    result?;
    if let Some(pinned) = pinned_diff {
        session.store.stage_diff_revisions(pinned);
    }
    crate::error::ensure!(
        finalization.phase == FinalizationPhase::FinalPublication,
        "unexpected final response publication"
    );
    finalization.phase = FinalizationPhase::FinalDrain;
    Ok(ForegroundAction::WaitForPublicationDrain)
}

fn finish_input(
    session: &mut Session,
    finalization: &mut ForegroundFinalization,
    start: &mut TurnStart,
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
    if let crate::session::input::InputKind::QuestionContinuation { exchange_id } = &start.kind {
        session.observer.questions.chat_continuation_completed(exchange_id)?;
    }
    finalization.input_finalized = true;
    Ok(())
}

fn prepare_final_response(
    session: &mut Session,
    finalization: &mut ForegroundFinalization,
    active: &mut ActiveExchange,
    value: CommandReply,
    events: Vec<SessionEvent>,
) -> Result<ForegroundAction> {
    session.refresh_input_schedule()?;
    let response = if matches!(finalization.outcome, Err(ProviderError::Interrupted)) {
        let (code, message) = if session.provider_runtime.provider.session_lost() {
            ("provider_session_lost", "Provider session binding was lost")
        } else {
            ("turn_interrupted", "Provider turn interrupted")
        };
        Err(ProtocolError::new(code, message))
    } else if matches!(finalization.outcome, Err(ProviderError::Cancelled)) {
        let message = if finalization.collection == Some(ForegroundCollection::Restart) {
            "Turn interrupted to apply configuration"
        } else {
            "Turn cancelled by user"
        };
        let code = if finalization.collection == Some(ForegroundCollection::Restart) {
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
        Some(_) => session.publish_exchange(active.shared_mut())?,
        None => session.publish_idle_status()?,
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
    finalization.phase = FinalizationPhase::FinalPublication;
    Ok(ForegroundAction::Run(
        ForegroundJob::FinalResponsePublication(updates, linked_diff),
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

fn after_final_publication(
    session: &mut Session,
    finalization: &mut ForegroundFinalization,
    exchange: &Exchange,
    request: &ProviderRequest,
    steering: &mut ProviderSteering,
) -> Result<ForegroundAction> {
    if session.checkpoint.is_some()
        && finalization.closing_checkpoint.is_none()
        && exchange.state() == ExchangeState::Finalizing
        && exchange.finalization_error.is_none()
    {
        let outcome = exchange.finalization_outcome().context("missing admitted close outcome")?;
        let job = session.prepare_final_checkpoint(exchange, outcome)?;
        finalization.phase = FinalizationPhase::SettlementCheckpoint;
        return Ok(ForegroundAction::Run(ForegroundJob::FinalCheckpoint(Box::new(job))));
    }
    finalization.begin_acknowledgment()?;
    let requirement = settlement_requirement(session, finalization, request)?;
    // Stop accepting input before draining the queue.
    steering.active.retire();
    let mut unsent: Vec<_> = steering.deferred.drain(..).collect();
    while let Some(input) = steering.active.try_receive() {
        unsent.push(input);
    }
    Ok(ForegroundAction::Run(ForegroundJob::AcknowledgeTurn {
        cell: finalization.settlement.clone(), requirement, unsent,
    }))
}

fn settlement_requirement(
    session: &Session,
    finalization: &ForegroundFinalization,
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
