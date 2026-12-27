//! Apply an input or provider event while holding the session lock.

use super::*;

pub(super) fn start_input(
    input_request: &mut InputRequest,
    event: ExchangeEvent,
) -> Result<ExchangeAction> {
    let stop = &mut input_request.opening()?.draft.stop;
    match event {
        ExchangeEvent::Stop(StopUpdate::Started(reason)) => {
            RequestedStop::record(stop, reason, StopStatus::Pending)?;
            Ok(ExchangeAction::Wait)
        }
        ExchangeEvent::Stop(StopUpdate::Confirmed(reason)) => {
            RequestedStop::record(stop, reason, StopStatus::Confirmed)?;
            super::end_input::end_input(input_request, TurnCancelledError.into())
        }
        ExchangeEvent::Stop(StopUpdate::Failed) if stop.is_some() => {
            RequestedStop::fail(stop);
            super::end_input::end_input(input_request, TurnCancelledError.into())
        }
        ExchangeEvent::Stop(StopUpdate::Failed | StopUpdate::Overdue) => {
            Ok(ExchangeAction::Wait)
        }
        ExchangeEvent::JobFailed(error) => super::end_input::end_input(input_request, error),
        event => crate::error::bail!(
            "unexpected {} event while opening the exchange",
            event.diagnostic_name()
        ),
    }
}

pub(super) fn apply_exchange_event(
    session: &mut Session,
    active: &mut ActiveExchange,
    input_request: &mut InputRequest,
    event: ExchangeEvent,
) -> Result<ExchangeAction> {
    let InputStage::Turn { running, finished } = &mut input_request.stage else {
        crate::error::bail!("the input has no running turn");
    };
    let running = &mut **running;
    let input = &mut input_request.input;
    let draining = running.turn.draining();
    let finishing = finished.is_some();
    let event = match event {
        ExchangeEvent::ToolCallback(request) => {
            return crate::session::tool_callback::apply_callback(session, active, running, *request);
        }
        ExchangeEvent::PlanSubmissionCompleted(result) if running.tools.is_busy() => {
            return crate::session::tool_callback::complete_live_plan_submission(session, active, running, result);
        }
        ExchangeEvent::MutationSent { result, .. } if running.tools.is_busy() => {
            return crate::session::tool_callback::finish_callback(running, result.map(drop));
        }
        ExchangeEvent::QuestionChanged
            if matches!(input_request.deferred.as_deref(), Some(ExchangeStep::Finish(finish_turn::FinishStep::Answer))) =>
        {
            return Ok(ExchangeAction::Wait);
        }
        ExchangeEvent::ProviderReady => {
            return super::provider_reply::apply_provider_reply(session, active, input_request);
        }
        event => event,
    };
    match event {
        ExchangeEvent::TodosRead => {
            let Some(change) = todos::complete(
                &session.provider_runtime.provider,
                active.record(),
                &running.turn,
                &mut running.todos,
            )?
            else {
                return Ok(ExchangeAction::Wait);
            };
            let updates = crate::session::pending_updates::pending_updates(session, vec![SessionUpdate::DocumentChanged(change)])?;
            Ok(send_events(&mut running.turn.events, updates))
        }
        ExchangeEvent::ProviderEvent(queued) => {
            // Apply through the merged queue so queued session events with earlier native
            // sequences are not overtaken by this sink event.
            running.turn.events.push(queued);
            apply_events(session, active, running)
        }
        ExchangeEvent::QuestionChanged => update_questions(session, active, running),
        ExchangeEvent::CheckpointReady => super::save_ready_checkpoint(session, active),
        ExchangeEvent::UserInput(steer) => {
            Ok(running.turn.steer(steer, session.capability.native_steer))
        }
        ExchangeEvent::SteeringFinished(refused, flight) => {
            running.turn.steering.finish(refused);
            drop(flight);
            Ok(ExchangeAction::Wait)
        }
        ExchangeEvent::PlanToolRequest(request) => {
            Ok(super::plan_submission::start_plan_tool(session, active, running, request))
        }
        ExchangeEvent::PlanToolEvidence { response, result } => {
            super::plan_submission::finish_plan_tool(session, active, running, response, *result)
        }
        ExchangeEvent::Stop(StopUpdate::Started(reason)) => {
            running.turn.record_stop(reason, StopStatus::Pending)?;
            if reason == StopReason::Cancel && !active.record().is_finished() {
                let exchange = active.record();
                crate::history::exchange::writes::save_stop_cause(
                    &mut session.store,
                    &exchange.session_id,
                    &exchange.id,
                    exchange.elapsed(session.clock.now_ms()),
                )?;
            }
            record_stop(session, active, running, crate::session::ExchangeCollection::Pending)
        }
        ExchangeEvent::Stop(StopUpdate::Overdue) => {
            if !running.turn.stopping() {
                return Ok(ExchangeAction::Wait);
            }
            record_stop(session,
                active,
                running,
                crate::session::ExchangeCollection::TimedOut,
            )
        }
        ExchangeEvent::Stop(StopUpdate::Confirmed(reason)) => {
            running.turn.record_stop(reason, StopStatus::Confirmed)?;
            if !finishing {
                running.turn.cancel_unsent();
            }
            running.turn.drain_events()?;
            // Keep the stop label until the command resumes or closes this exchange.
            if !active.record().is_finished() {
                active.record_mut().collection =
                    Some(crate::session::ExchangeCollection::Settling);
            }
            Ok(ExchangeAction::Wait)
        }
        ExchangeEvent::Stop(StopUpdate::Failed) => {
            running.turn.stop_failed();
            if draining || finishing {
                return Ok(ExchangeAction::Wait);
            }
            // A prompt cancelled before it was sent has no provider result to wait for.
            // End the turn now so the session can restart the provider.
            Err(crate::session::command::CommandError::StopFailed.into())
        }
        ExchangeEvent::EventsReady if running.turn.events.sending() => {
            running.turn.drain_events()?;
            Ok(ExchangeAction::Wait)
        }
        ExchangeEvent::EventsReady => apply_events(session, active, running),
        ExchangeEvent::UpdateFailed(error) => Err(error.into()),
        ExchangeEvent::JobFailed(error)
            if running.turn.stopping()
                && (matches!(
                    error.kind(),
                    crate::error::HarnessError::TurnCancelledError(_)
                ) || matches!(
                    error.kind(),
                    crate::error::HarnessError::ProviderError(provider_error)
                        if provider_error.is_clean_cancellation()
                )) =>
        {
            if finishing {
                return Err(error);
            }
            running.turn.cancel_unsent();
            Ok(ExchangeAction::Wait)
        }
        ExchangeEvent::JobFailed(error) => Err(error),
        ExchangeEvent::EventsSent(result) => {
            running.turn.events.set_sending(false);
            result?;
            if running.turn.events.has_pending() {
                apply_events(session, active, running)
            } else {
                Ok(ExchangeAction::Wait)
            }
        }
        ExchangeEvent::Streamed(events) => {
            input.events.extend(events);
            if !running.turn.events.sending() && running.turn.events.has_pending() {
                apply_events(session, active, running)
            } else {
                Ok(ExchangeAction::Wait)
            }
        }
        event => {
            crate::error::bail!("unexpected {} event during a turn", event.diagnostic_name())
        }
    }
}

/// Pause the exchange clock while the user owes an answer.
///
/// A required question leaves the model idle until the user answers, so it suspends the clock
/// as an approval does.
fn update_questions(
    session: &mut Session,
    exchange: &mut ActiveExchange,
    running: &mut RunningTurn,
) -> Result<ExchangeAction> {
    let questions = session
        .view
        .questions
        .exchange_questions(&exchange.record().id)?;
    let awaited = questions
        .iter()
        .filter(|question| {
            question.pending()
                && question.requirement
                    == crate::session::questions::QuestionRequirement::Required
        })
        .map(|question| question.id.as_str().to_owned())
        .collect::<std::collections::BTreeSet<_>>();
    let mut timeline = SessionTimeline::lock(&session.view.timeline)?;
    let rows_changed = exchange.update(&mut timeline, |record| {
        if !record.set_question_waits(&awaited, session.clock.now_ms()) {
            return Ok(None);
        }
        let rows = crate::session::questions::QuestionRows::for_exchange(record, &questions)?;
        Ok(Some(rows.is_some_and(|rows| rows.apply(record))))
    })?;
    let Some(rows_changed) = rows_changed else {
        return Ok(ExchangeAction::Wait);
    };
    let status = session.view.exchange_status(Some(exchange.record()))?;
    let patch = timeline.update_question_wait(exchange.record(), rows_changed, &status)?;
    drop(timeline);
    let updates = crate::session::provider_events::content_updates(session, exchange, patch, None)?;
    let updates = crate::session::pending_updates::pending_updates(session, updates)?;
    running.turn.events.set_sending(true);
    Ok(ExchangeAction::Run(ExchangeJob::SendEvents(updates)))
}

/// Drain retained session events in one batch, stopping early only at interactive boundaries.
fn apply_events(
    session: &mut Session,
    active: &mut ActiveExchange,
    running: &mut RunningTurn,
) -> Result<ExchangeAction> {
    running.turn.drain_events()?;
    let mut combined: Option<PendingUpdates> = None;
    while let Some(queued) = running.turn.events.pop() {
        if todos::apply_change(
            &session.provider_runtime.provider,
            &session.view.timeline,
            active.record(),
            &running.turn,
            &mut running.todos,
            &queued,
        ) {
            continue;
        }
        let is_root_turn_completed = matches!(
            &queued,
            QueueItem::Event(HarnessEvent::Native { scope, event, .. })
                if scope.thread_id() == running.turn.scope().thread_id()
                && matches!(
                    event.as_ref(),
                    ProviderEvent::Turn {
                        event: forge_provider_api::TurnEvent::Completed(_),
                        ..
                    }
                )
        );
        let pending_updates = route_turn_event(session, active, running, queued)?;
        let has_approval = pending_updates.as_ref().is_some_and(|pending_updates| {
            pending_updates
                .updates
                .iter()
                .any(|update| matches!(update, SessionUpdate::Approval { .. }))
        });
        if let Some(pending_updates) = pending_updates {
            pending_updates.append_to(&mut combined);
        }
        let interactive_boundary = is_root_turn_completed
            || has_approval
            || active.record().is_finished()
            || running.questions.has_changed();
        if interactive_boundary {
            break;
        }
    }
    let Some(pending_updates) = combined else {
        return Ok(ExchangeAction::Wait);
    };
    Ok(send_events(&mut running.turn.events, pending_updates))
}

fn route_turn_event(
    session: &mut Session,
    active: &mut ActiveExchange,
    running: &mut RunningTurn,
    queued: QueueItem,
) -> Result<Option<PendingUpdates>> {
    let root = running.turn.scope().thread_id();
    if let QueueItem::Event(event) = &queued
        && (agent_events::is_lifecycle(event)
            || (event.scope().thread_id() != root && !event.scope().thread().is_root()))
    {
        let updates = crate::session::agent_events::apply_child_event(session, event)?;
        return crate::session::pending_updates::pending_updates(session, updates).map(Some);
    }
    let root_update = matches!(&queued,
        QueueItem::Event(HarnessEvent::Native { event, scope, .. })
            if scope.thread_id() == root && matches!(event.as_ref(),
                ProviderEvent::Thread {
                    event: forge_provider_api::ThreadEvent::ContextUsage(_)
                        | forge_provider_api::ThreadEvent::CompactionUpdated { turn_id: None, .. },
                    ..
                }
            )
    );
    if root_update
        || queued
            .invocation()
            .is_some_and(|scope| scope.exchange_id.as_str() == active.record().id)
    {
        return super::apply_root_event(session, active, running, queued).map(Some);
    }
    match &queued {
        QueueItem::HostFileChange {
            binding_id,
            scope,
            change,
        } => {
            let updates = crate::session::agent_events::apply_child_file_change(session, binding_id, scope, change)?;
            crate::session::pending_updates::pending_updates(session, updates).map(Some)
        }
        QueueItem::Event(HarnessEvent::Native { scope, event, .. })
            if matches!(event.as_ref(), ProviderEvent::Item { .. }) =>
        {
            tracing::debug!(session_id = %session.info.id, ?scope, "dropping item after its turn settled");
            Ok(None)
        }
        QueueItem::Event(_) | QueueItem::InputAccepted(_) => {
            let events = crate::session::provider_events::apply_session_event(session, queued)?;
            if events.is_empty() {
                return Ok(None);
            }
            crate::session::pending_updates::pending_updates_with_events(session, Vec::new(), events)
                .map(Some)
        }
    }
}

/// Freeze elapsed time while the provider finishes stopping the turn.
fn record_stop(
    session: &mut Session,
    active: &mut ActiveExchange,
    running: &mut RunningTurn,
    collection: crate::session::ExchangeCollection,
) -> Result<ExchangeAction> {
    if active.record().is_finished() {
        return Ok(ExchangeAction::Wait);
    }
    let cancel = running.turn.cancelling();
    super::timeline_updates::update_paused_exchange(session, active, |exchange, now_ms| {
        exchange.collection = Some(collection);
        exchange.cancellation_requested |= cancel;
        exchange.pause(now_ms);
    })?;
    Ok(ExchangeAction::Wait)
}

/// Show the timeout even when the turn has already left the request.
pub(in crate::session) fn record_collection_timeout(
    session: &mut Session,
    exchange_id: &crate::session::provider::ExchangeId,
) -> Result<()> {
    if let Some(exchange) = super::open_exchange::live_exchange(session, exchange_id.as_str())? {
        super::timeline_updates::update_paused_exchange(session, &mut ActiveExchange::new(exchange), |exchange, now_ms| {
            exchange.collection = Some(crate::session::ExchangeCollection::TimedOut);
            exchange.pause(now_ms);
        })?;
    }
    Ok(())
}

/// Keep streaming updates in memory and wait for explicit events before reading more.
fn send_events(events: &mut TurnEvents, updates: PendingUpdates) -> ExchangeAction {
    if updates.events.is_empty() {
        return ExchangeAction::Run(ExchangeJob::Stream(updates));
    }
    events.set_sending(true);
    ExchangeAction::Run(ExchangeJob::SendEvents(updates))
}
