//! Apply an input or provider event while holding the session lock.

use super::*;

impl Session {
    pub(super) fn start_input(
        &mut self,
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
                self.fail_input(input_request, TurnCancelledError.into())
            }
            ExchangeEvent::Stop(StopUpdate::Failed) if stop.is_some() => {
                RequestedStop::fail(stop);
                self.fail_input(input_request, TurnCancelledError.into())
            }
            ExchangeEvent::Stop(StopUpdate::Failed | StopUpdate::Overdue) => {
                Ok(ExchangeAction::Wait)
            }
            ExchangeEvent::JobFailed(error) => self.fail_input(input_request, error),
            ExchangeEvent::JobDone => Ok(ExchangeAction::Wait),
            event => crate::error::bail!(
                "unexpected {} event while opening the exchange",
                event.diagnostic_name()
            ),
        }
    }

    pub(super) fn apply_exchange_event(
        &mut self,
        active: &mut ActiveExchange,
        input_request: &mut InputRequest,
        event: ExchangeEvent,
    ) -> Result<ExchangeAction> {
        let InputStage::Turn { running, finished } = &mut input_request.stage else {
            crate::error::bail!("the input has no running turn");
        };
        let running = &mut **running;
        let input = &mut input_request.input;
        let failing = running.turn.failing();
        let finishing = finished.is_some();
        let event = match event {
            ExchangeEvent::JobDone => return Ok(ExchangeAction::Wait),
            ExchangeEvent::ToolCallback(request) => {
                return self.apply_callback(active, running, *request);
            }
            ExchangeEvent::PlanSubmissionCompleted(result) if running.tools.is_busy() => {
                return self.complete_live_plan_submission(active, running, result);
            }
            ExchangeEvent::MutationSent { result, .. } if running.tools.is_busy() => {
                return self.finish_callback(running, result.map(drop));
            }
            ExchangeEvent::QuestionChanged
                if finished
                    .as_ref()
                    .is_some_and(|finished| finished.waiting_for_answer) =>
            {
                return Ok(ExchangeAction::Wait);
            }
            ExchangeEvent::ProviderReady => {
                return self.apply_provider_reply(active, input_request);
            }
            event => event,
        };
        match event {
            ExchangeEvent::TodosRead => {
                let Some(change) =
                    todos::complete(&self.provider_runtime.provider, active.record(), running)?
                else {
                    return Ok(ExchangeAction::Wait);
                };
                let updates = self.pending_updates(vec![SessionUpdate::DocumentChanged(change)])?;
                Ok(running.send_events(updates))
            }
            ExchangeEvent::ProviderEvent(queued) => {
                // Apply through the merged queue so queued session events with earlier native
                // sequences are not overtaken by this sink event.
                running.turn.events.push(queued);
                self.apply_events(active, running)
            }
            ExchangeEvent::Cancelled if running.turn.stopping() => {
                // Stop already started cleanup. A second interrupt could drop unread events.
                Ok(ExchangeAction::Wait)
            }
            ExchangeEvent::Cancelled => Err(TurnCancelledError.into()),
            ExchangeEvent::QuestionChanged => self.update_questions(active, running),
            ExchangeEvent::CheckpointReady => self.save_ready_checkpoint(active),
            ExchangeEvent::UserInput(steer) => {
                Ok(running.turn.steer(steer, self.capability.native_steer))
            }
            ExchangeEvent::SteeringFinished(refused, flight) => {
                running.turn.steering_finished(refused);
                drop(flight);
                Ok(ExchangeAction::Wait)
            }
            ExchangeEvent::PlanToolRequest(request) => {
                Ok(self.start_plan_tool(active, running, request))
            }
            ExchangeEvent::PlanToolEvidence { response, result } => {
                self.finish_plan_tool(active, running, response, *result)
            }
            ExchangeEvent::Stop(StopUpdate::Started(reason)) => {
                running.turn.record_stop(reason, StopStatus::Pending)?;
                if reason == StopReason::Cancel && !active.record().is_finished() {
                    let exchange = active.record();
                    self.store.save_stop_cause(
                        &exchange.session_id,
                        &exchange.id,
                        exchange.elapsed(self.clock.now_ms()),
                    )?;
                }
                self.record_stop(active, running, crate::session::ExchangeCollection::Pending)
            }
            ExchangeEvent::Stop(StopUpdate::Overdue) => {
                if !running.turn.stopping() {
                    return Ok(ExchangeAction::Wait);
                }
                self.record_stop(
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
                if failing || finishing {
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
            ExchangeEvent::EventsReady => self.apply_events(active, running),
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
                    self.apply_events(active, running)
                } else {
                    Ok(ExchangeAction::Wait)
                }
            }
            ExchangeEvent::Streamed(events) => {
                input.events.extend(events);
                if !running.turn.events.sending() && running.turn.events.has_pending() {
                    self.apply_events(active, running)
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
        &mut self,
        exchange: &mut ActiveExchange,
        running: &mut RunningTurn,
    ) -> Result<ExchangeAction> {
        let questions = self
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
        let mut timeline = SessionTimeline::lock(&self.view.timeline)?;
        let rows_changed = exchange.update(&mut timeline, |record| {
            if !record.set_question_waits(&awaited, self.clock.now_ms()) {
                return Ok(None);
            }
            let rows = crate::session::questions::QuestionRows::for_exchange(record, &questions)?;
            Ok(Some(rows.is_some_and(|rows| rows.apply(record))))
        })?;
        let Some(rows_changed) = rows_changed else {
            return Ok(ExchangeAction::Wait);
        };
        let status = self.exchange_status(Some(exchange.record()))?;
        let patch = timeline.update_question_wait(exchange.record(), rows_changed, &status)?;
        drop(timeline);
        let updates = self.content_updates(exchange, patch, None)?;
        let updates = self.pending_updates(updates)?;
        running.turn.events.set_sending(true);
        Ok(ExchangeAction::Run(ExchangeJob::SendEvents(updates)))
    }

    /// Drain retained session events in one batch, stopping early only at interactive boundaries.
    pub(in crate::session) fn apply_events(
        &mut self,
        active: &mut ActiveExchange,
        running: &mut RunningTurn,
    ) -> Result<ExchangeAction> {
        running.turn.drain_events()?;
        let mut combined: Option<PendingUpdates> = None;
        while let Some(queued) = running.turn.events.pop() {
            if todos::apply_change(
                &self.provider_runtime.provider,
                &self.view.timeline,
                active.record(),
                running,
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
            let pending_updates = self.route_turn_event(active, running, queued)?;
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
        Ok(running.send_events(pending_updates))
    }

    fn route_turn_event(
        &mut self,
        active: &mut ActiveExchange,
        running: &mut RunningTurn,
        queued: QueueItem,
    ) -> Result<Option<PendingUpdates>> {
        let root = running.turn.scope().thread_id();
        if let QueueItem::Event(event) = &queued
            && (agent_events::is_lifecycle(event)
                || (event.scope().thread_id() != root && !event.scope().thread().is_root()))
        {
            let updates = self.apply_child_event(event)?;
            return self.pending_updates(updates).map(Some);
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
            return self.apply_root_event(active, running, queued).map(Some);
        }
        match &queued {
            QueueItem::HostFileChange {
                binding_id,
                scope,
                change,
            } => {
                let updates = self.apply_child_file_change(binding_id, scope, change)?;
                self.pending_updates(updates).map(Some)
            }
            QueueItem::Event(HarnessEvent::Native { scope, event, .. })
                if matches!(event.as_ref(), ProviderEvent::Item { .. }) =>
            {
                tracing::debug!(session_id = %self.info.id, ?scope, "dropping item after its turn settled");
                Ok(None)
            }
            QueueItem::Event(_) | QueueItem::InputAccepted(_) => {
                let events = self.apply_session_event(queued)?;
                if events.is_empty() {
                    return Ok(None);
                }
                self.pending_updates_with_events(Vec::new(), events)
                    .map(Some)
            }
        }
    }

    /// Freeze elapsed time while the provider finishes stopping the turn.
    fn record_stop(
        &mut self,
        active: &mut ActiveExchange,
        running: &mut RunningTurn,
        collection: crate::session::ExchangeCollection,
    ) -> Result<ExchangeAction> {
        if active.record().is_finished() {
            return Ok(ExchangeAction::Wait);
        }
        let cancel = running.turn.cancelling();
        self.update_paused_exchange(active, |exchange, now_ms| {
            exchange.collection = Some(collection);
            exchange.cancellation_requested |= cancel;
            exchange.pause(now_ms);
        })?;
        Ok(ExchangeAction::Wait)
    }

    /// Show the timeout even when the turn has already left the request.
    pub(crate) fn record_collection_timeout(
        &mut self,
        exchange_id: &crate::session::provider::ExchangeId,
    ) -> Result<()> {
        if let Some(exchange) = self.live_exchange(exchange_id.as_str())? {
            self.update_paused_exchange(&mut ActiveExchange::new(exchange), |exchange, now_ms| {
                exchange.collection = Some(crate::session::ExchangeCollection::TimedOut);
                exchange.pause(now_ms);
            })?;
        }
        Ok(())
    }
}

impl RunningTurn {
    /// Keep streaming updates in memory and wait for explicit events before reading more.
    fn send_events(&mut self, updates: PendingUpdates) -> ExchangeAction {
        if updates.events.is_empty() {
            return ExchangeAction::Run(ExchangeJob::Stream(updates));
        }
        self.turn.events.set_sending(true);
        ExchangeAction::Run(ExchangeJob::SendEvents(updates))
    }
}
