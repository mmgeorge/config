//! Apply an input or provider event while holding the session lock.

use super::*;

impl Session {
    pub(super) fn start_input(
        &mut self,
        input_request: &mut InputRequest,
        event: ExchangeEvent,
    ) -> Result<ExchangeAction> {
        let start = &mut input_request.start;
        match event {
            ExchangeEvent::StartCleanupCompleted(result) => {
                return self.staged_turn_closed(input_request, result);
            }
            ExchangeEvent::StartFailureCheckpointCompleted(result) => {
                return self.finish_start_failure_checkpoint(input_request, result);
            }
            ExchangeEvent::OpeningErrorSent(result) => {
                return self.start_failure_events_sent(input_request, result.map(drop));
            }
            ExchangeEvent::FailureSent(result) => self.failure_sent(input_request, result.map(drop)),
            ExchangeEvent::UpdatesDrained if start.failure.is_some() => self.finish_failure(input_request),
            ExchangeEvent::CollectionStarted(reason) => {
                start.record_stop(reason, start::StopStatus::Pending)?;
                Ok(ExchangeAction::Wait)
            }
            ExchangeEvent::CollectionCompleted(reason, _) => {
                start.record_stop(reason, start::StopStatus::Confirmed)?;
                self.fail_turn(input_request, TurnCancelledError.into())?;
                Ok(ExchangeAction::WaitForUpdates)
            }
            ExchangeEvent::CollectionFailed if start.stop_requested() => {
                start.fail_stop();
                self.fail_turn(input_request, TurnCancelledError.into())?;
                Ok(ExchangeAction::WaitForUpdates)
            }
            ExchangeEvent::CollectionFailed | ExchangeEvent::CollectionTimedOut => Ok(ExchangeAction::Wait),
            ExchangeEvent::JobFailed(error) => self.fail_turn(input_request, error),
            ExchangeEvent::UpdateFailed(error) if start.failure.is_some() => self.fail_turn(input_request, error.into()),
            ExchangeEvent::InputStaged => self.start_staged_turn(input_request),
            event => self.advance_turn_start(start, event),
        }
    }

    pub(super) fn apply_exchange_event(
        &mut self,
        active: &mut ActiveExchange,
        input_request: &mut InputRequest,
        event: ExchangeEvent,
    ) -> Result<ExchangeAction> {
        let stream = input_request.stream.as_deref_mut().expect("provider stream");
        let start = &mut input_request.start;
        let failure_waiting = start.failure.is_some();
        let already_finalizing = stream.finishing();
        let event = match event {
            ExchangeEvent::ToolCallback(request) => {
                return self.apply_callback(active, stream, *request);
            }
            ExchangeEvent::PlanSubmissionCompleted(result) if stream.callback.is_some() => {
                return self.complete_live_plan_submission(active, stream, result);
            }
            ExchangeEvent::MutationSent { result, .. } if stream.callback.is_some() => {
                return self.finish_callback(stream, result.map(drop));
            }
            ExchangeEvent::FailureSent(result) => {
                return self.failure_sent(input_request, result.map(drop));
            }
            ExchangeEvent::FailureCheckpointCompleted(result) => {
                return self.save_failure_checkpoint(active, input_request, result);
            }
            ExchangeEvent::FailureBaselineCompleted(result) => {
                return self.complete_failure_baseline(active, input_request, result);
            }
            ExchangeEvent::UpdatesDrained if failure_waiting => return self.finish_failure(input_request),
            ExchangeEvent::JobFailed(error) if failure_waiting => return self.fail_turn(input_request, error),
            ExchangeEvent::UpdateFailed(error) if failure_waiting => return self.fail_turn(input_request, error.into()),
            ExchangeEvent::TurnAcknowledged(result) if failure_waiting => {
                return self.finish_failure_acknowledgment(input_request, result);
            }
            ExchangeEvent::Checkpoint(result) if stream.failure.is_some() => {
                self.save_failure_baseline(active, stream, result)?;
                return self.finish_failed_call(active, input_request);
            }
            ExchangeEvent::QuestionChanged if already_finalizing && stream.finalization.as_ref()
                .is_some_and(|finish| finish.phase() == finish::FinalizationPhase::WaitingStaleQuestion) => {
                return self.resume_retry(active, stream);
            }
            ExchangeEvent::QuestionChanged if already_finalizing
                && stream.finalization.as_ref().is_some_and(|finish| finish.goal_waiting_questions) =>
            {
                return self.resume_goal(active, stream, start);
            }
            ExchangeEvent::ProviderReady => return self.apply_provider_reply(active, input_request),
            ExchangeEvent::QuestionStopped(result) => {
                stream.question_stop_pending = false;
                match *result {
                    Ok(report) => stream.question_override = Some(report),
                    Err(error) => return self.fail_request(stream, error),
                }
                return Ok(ExchangeAction::Wait);
            }
            ExchangeEvent::CleanupCompleted(cleanup) => {
                return self.provider_stopped(active, input_request, cleanup);
            }
            event => event,
        };
        let action = match event {
            ExchangeEvent::TodosRead => {
                let Some(change) = todos::complete(&self.provider_runtime.provider, active.record(), stream)? else {
                    return Ok(ExchangeAction::Wait);
                };
                let updates = self.pending_updates(vec![SessionUpdate::DocumentChanged(change)])?;
                Ok(stream.send_events(updates))
            }
            ExchangeEvent::ProviderEvent(queued) => {
                // Apply through the merged queue so queued session events with earlier native
                // sequences are not overtaken by this sink event.
                stream
                    .pending_events
                    .push_back(queued);
                self.apply_events(active, stream)
            }
            ExchangeEvent::Cancelled if stream.collection.is_some() => {
                // Stop already started cleanup. A second interrupt could drop unread events.
                Ok(ExchangeAction::Wait)
            }
            ExchangeEvent::Cancelled => {
                self.fail_request(stream, TurnCancelledError.into())
            }
            ExchangeEvent::QuestionChanged => {
                self.update_questions(active, stream)
            }
            ExchangeEvent::Checkpoint(result) if !already_finalizing => {
                self.save_checkpoint(active, stream, result)
            }
            ExchangeEvent::UserInput(input) => {
                Ok(self.steer(stream, input))
            }
            ExchangeEvent::SteeringFinished(input, flight) => {
                if let Some(input) = input {
                    stream.steering.deferred.push_back(input);
                } else {
                    // Only sent messages can extend the provider's accepted input range.
                    stream.steering.refresh_readiness = true;
                }
                drop(flight);
                Ok(ExchangeAction::Wait)
            }
            ExchangeEvent::PlanToolRequest(request) => {
                Ok(self.start_plan_tool(active, stream, request))
            }
            ExchangeEvent::PlanToolEvidence {
                response,
                result,
            } => self.finish_plan_tool(active, stream, response, *result),
            // Stopping blocks new scans. Waiting for one here would also block finalization.
            ExchangeEvent::PlanScan if stream.plan_scan_hold().is_some() => {
                Ok(ExchangeAction::Wait)
            }
            ExchangeEvent::PlanScan => Ok(ExchangeAction::Run(
                self.start_plan_scan(stream)?,
            )),
            ExchangeEvent::PlanScanned(result) => {
                self.apply_plan_scan(active, stream, *result)
            }
            ExchangeEvent::CollectionStarted(disposition) => {
                start.record_stop(disposition, start::StopStatus::Pending)?;
                if matches!(disposition, StopReason::Cancel(_))
                    && !active.record().is_finished()
                {
                    let exchange = active.record();
                    self.store.save_stop_cause(
                        &exchange.session_id,
                        &exchange.id,
                        exchange.elapsed(self.clock.now_ms()),
                    )?;
                }
                stream.collection = Some(disposition);
                if let Some(finalization) = stream.finalization.as_mut() {
                    finalization.set_collection(disposition);
                }
                self.record_stop(
                    active,
                    stream,
                    crate::session::ExchangeCollection::Pending,
                )
            }
            ExchangeEvent::CollectionTimedOut => {
                if stream.collection.is_none() {
                    return Ok(ExchangeAction::Wait);
                }
                self.record_stop(
                    active,
                    stream,
                    crate::session::ExchangeCollection::TimedOut,
                )
            }
            ExchangeEvent::CollectionCompleted(disposition, withdrawn) => {
                stream.withdrawn_input = withdrawn;
                start.record_stop(disposition, start::StopStatus::Confirmed)?;
                stream.collection = Some(disposition);
                if let Some(finalization) = stream.finalization.as_mut() {
                    finalization.set_collection(disposition);
                }
                if !already_finalizing {
                    stream.state.cancel_unsent();
                }
                stream.drain_events()?;
                // A collected cancellation may already be settling an output-free prompt,
                // which waits for this positive collection before deleting its exchange.
                if stream.failure.is_some() {
                    return self.finish_failed_call(active, input_request);
                }
                // Keep the stop label until the command resumes or closes this exchange.
                if !active.record().is_finished() {
                    active.record_mut().collection = Some(crate::session::ExchangeCollection::Settling);
                }
                Ok(ExchangeAction::Wait)
            }
            ExchangeEvent::CollectionFailed => {
                start.fail_stop();
                // A failed stop cannot prove the provider left the prompt unused.
                // Settle without restoring it before the session restarts the provider.
                if stream.failure.is_some() {
                    return self.finish_failed_call(active, input_request);
                }
                if failure_waiting || already_finalizing {
                    return Ok(ExchangeAction::Wait);
                }
                // A prompt cancelled before it was sent has no provider result to wait for.
                // End the turn now so the session can restart the provider.
                self.fail_request(
                    stream,
                    crate::session::command::CommandError::StopFailed.into(),
                )
            }
            ExchangeEvent::EventsReady
                if stream.sending_events =>
            {
                stream.drain_events()?;
                Ok(ExchangeAction::Wait)
            }
            ExchangeEvent::EventsReady => {
                self.apply_events(active, stream)
            }
            ExchangeEvent::UpdateFailed(error) => {
                self.fail_request(stream, error.into())
            }
            ExchangeEvent::JobFailed(error)
                if stream.collection.is_some()
                    && (matches!(error.kind(), crate::error::HarnessError::TurnCancelledError(_))
                        || matches!(
                            error.kind(),
                            crate::error::HarnessError::ProviderError(provider_error)
                                if provider_error.is_clean_cancellation()
                        )) =>
            {
                if already_finalizing {
                    return self.fail_request(stream, error);
                }
                stream.state.cancel_unsent();
                Ok(ExchangeAction::Wait)
            }
            ExchangeEvent::JobFailed(error) => self.fail_request(stream, error),
            ExchangeEvent::EventsSent(result) => {
                stream.sending_events = false;
                result?;
                if !stream.pending_events.is_empty() {
                    self.apply_events(active, stream)
                } else {
                    Ok(ExchangeAction::Wait)
                }
            }
            ExchangeEvent::Streamed(events) => {
                start.events.extend(events);
                if !stream.sending_events
                    && !stream.pending_events.is_empty()
                {
                    self.apply_events(active, stream)
                } else {
                    Ok(ExchangeAction::Wait)
                }
            }
            event if already_finalizing => {
                return self.finish_exchange(active, stream, start, event);
            }
            _ => crate::error::bail!("unexpected provider event before finalization"),
        }?;
        let failure_drained = stream.failure.is_some()
            && stream.pending_events.is_empty()
            && matches!(&action, ExchangeAction::Wait);
        if failure_drained {
            self.finish_failed_call(active, input_request)
        } else {
            Ok(action)
        }
    }

    /// Pause the exchange clock while the user owes an answer, and stop native work for a newly
    /// required question without holding session state.
    ///
    /// A question whose answer resumes a waiting tool, or that the turn must stop for, leaves the
    /// model idle until the user answers, so it suspends the clock as an approval does.
    fn update_questions(
        &mut self,
        exchange: &mut ActiveExchange,
        stream: &mut ProviderStream,
    ) -> Result<ExchangeAction> {
        let questions = self.view.questions.exchange_questions(&exchange.record().id)?;
        let required_input_stop = questions.iter().any(|question| {
            question.requirement == crate::session::questions::QuestionRequirement::Required
                && question.answer_route == crate::session::questions::AnswerRoute::Message
        });
        let awaited = questions
            .iter()
            .filter(|question| {
                question.pending()
                    && (question.answer_route
                        == crate::session::questions::AnswerRoute::ToolResult
                        || question.requirement
                            == crate::session::questions::QuestionRequirement::Required)
            })
            .map(|question| question.id.as_str().to_owned())
            .collect::<std::collections::BTreeSet<_>>();
        let mut timeline = SessionTimeline::lock(&self.view.timeline)?;
        let rows_changed = exchange.update(&mut timeline, |record| {
            if !record.set_question_waits(&awaited, self.clock.now_ms()) {
                return Ok(None);
            }
            let rows_changed = !required_input_stop
                && crate::session::questions::QuestionRows::for_exchange(record, &questions)?
                    .is_some_and(|rows| rows.apply(record));
            Ok(Some(rows_changed))
        })?;
        if !required_input_stop {
            let Some(rows_changed) = rows_changed else {
                return Ok(ExchangeAction::Wait);
            };
            let status = self.exchange_status(Some(exchange.record()))?;
            let patch = timeline.update_question_wait(exchange.record(), rows_changed, &status)?;
            drop(timeline);
            let updates = self.content_updates(exchange, patch, None, None)?;
            let pending_updates = self.pending_updates(updates)?;
            stream.sending_events = true;
            return Ok(ExchangeAction::Run(
                ExchangeJob::SendEvents(pending_updates),
            ));
        }
        drop(timeline);
        stream.question_enabled = false;
        stream.question_stop_pending = true;
        Ok(ExchangeAction::Run(ExchangeJob::QuestionStop {
            provider: self.provider_runtime.provider.clone(),
            engine: stream.engine.clone(),
            scope: stream
                .engine
                .active_invocation_scope()?
                .unwrap_or_else(|| stream.scope.clone()),
            fallback: self
                .info
                .provider_session_id
                .clone()
                .map(TryInto::try_into)
                .transpose()?,
            checkpoint: self.info.provider_checkpoint_id.clone(),
            capability: self.capability.clone(),
        }))
    }

    /// Drain retained session events in one batch, stopping early only at interactive boundaries.
    pub(in crate::session) fn apply_events(
        &mut self,
        active: &mut ActiveExchange,
        stream: &mut ProviderStream,
    ) -> Result<ExchangeAction> {
        stream.drain_events()?;
        let mut combined: Option<PendingUpdates> = None;
        while let Some(queued) = stream.pending_events.pop_front() {
            if todos::apply_change(
                &self.provider_runtime.provider,
                &self.view.timeline,
                active.record(),
                stream,
                &queued,
            ) {
                continue;
            }
            let is_root_turn_completed = matches!(
                &queued,
                QueueItem::Event(HarnessEvent::Native { scope, event, .. })
                    if scope.thread_id() == stream.scope.thread_id()
                    && matches!(
                        event.as_ref(),
                        ProviderEvent::Turn {
                            event: forge_provider_api::TurnEvent::Completed(_),
                            ..
                        }
                    )
            );
            let pending_updates = self.route_turn_event(active, stream, queued)?;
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
                || (stream.question_enabled
                    && stream.question_changes.has_changed().unwrap_or(false));
            if interactive_boundary {
                break;
            }
        }
        let Some(pending_updates) = combined else {
            return Ok(ExchangeAction::Wait);
        };
        Ok(stream.send_events(pending_updates))
    }

    fn route_turn_event(
        &mut self,
        active: &mut ActiveExchange,
        stream: &mut ProviderStream,
        queued: QueueItem,
    ) -> Result<Option<PendingUpdates>> {
        let root = stream.scope.thread_id();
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
        if root_update || queued.invocation().is_some_and(|scope| {
            scope.exchange_id.as_str() == active.record().id
        }) {
            return self.apply_root_event(active, stream, queued).map(Some);
        }
        match &queued {
            QueueItem::HostFileChange { binding_id, scope, change } => {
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
                self.pending_updates_with_events(Vec::new(), events).map(Some)
            }
        }
    }

    /// Freeze elapsed time while the provider finishes stopping the turn.
    fn record_stop(
        &mut self,
        active: &mut ActiveExchange,
        stream: &mut ProviderStream,
        collection: crate::session::ExchangeCollection,
    ) -> Result<ExchangeAction> {
        if active.record().is_finished() {
            return Ok(ExchangeAction::Wait);
        }
        let cancel = matches!(stream.collection, Some(StopReason::Cancel(_)));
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

impl ProviderStream {
    /// Keep streaming updates in memory and wait for explicit events before reading more.
    fn send_events(&mut self, updates: PendingUpdates) -> ExchangeAction {
        if updates.events.is_empty() {
            return ExchangeAction::Run(ExchangeJob::Stream(updates));
        }
        self.sending_events = true;
        ExchangeAction::Run(ExchangeJob::SendEvents(updates))
    }
}
