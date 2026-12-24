//! Apply a foreground signal while holding the session lock.

use super::*;

impl Session {
    /// Apply one signal and keep the active turn's todos current.
    pub(crate) fn step_foreground(
        &mut self,
        foreground: &mut ForegroundTurn,
        signal: ForegroundSignal,
    ) -> Result<ForegroundAction> {
        let result = self.step_foreground_inner(foreground, signal);
        match foreground {
            ForegroundTurn::Active { phase: TurnPhase::Running, transaction, .. } if result.is_ok() => {
                todos::retain_current(self, transaction);
            }
            ForegroundTurn::Active { transaction, .. } => transaction.todos = None,
            ForegroundTurn::Starting(_)
            | ForegroundTurn::Done(_)
            | ForegroundTurn::Transitioning => {}
        }
        result
    }

    /// Apply one signal to the active transaction.
    fn step_foreground_inner(
        &mut self,
        foreground: &mut ForegroundTurn,
        signal: ForegroundSignal,
    ) -> Result<ForegroundAction> {
        let signal = match signal {
            ForegroundSignal::ToolCallback(request) => {
                return self.apply_callback(foreground, *request);
            }
            ForegroundSignal::PlanSubmissionCompleted(result) if matches!(foreground, ForegroundTurn::Active { transaction, .. } if transaction.callback.is_some()) =>
            {
                return self.complete_live_plan_submission(foreground, result);
            }
            ForegroundSignal::Published(TurnPublication::Mutation { .. }, result)
                if matches!(foreground, ForegroundTurn::Active { transaction, .. } if transaction.callback.is_some()) =>
            {
                return self.finish_callback(foreground, result);
            }
            ForegroundSignal::StartCleanupCompleted(result) => {
                return self.staged_turn_closed(foreground, result);
            }
            ForegroundSignal::StartFailureCheckpointCompleted(result) => {
                return self.finish_start_failure_checkpoint(foreground, result);
            }
            ForegroundSignal::Published(TurnPublication::StartFailure, result) => {
                return self.start_failure_events_sent(foreground, result);
            }
            ForegroundSignal::Published(TurnPublication::Failure, result) => {
                return self.foreground_failure_published(foreground, result);
            }
            ForegroundSignal::FailureCheckpointCompleted(result) => {
                return self.complete_foreground_failure_checkpoint(foreground, result);
            }
            ForegroundSignal::FailureBaselineCompleted(result) => {
                return self.complete_failure_baseline(foreground, result);
            }
            signal => signal,
        };
        let failure_waiting = match &*foreground {
            ForegroundTurn::Starting(start)
            | ForegroundTurn::Active { start, .. } => start.failure.is_some(),
            ForegroundTurn::Done(_) | ForegroundTurn::Transitioning => false,
        };
        if failure_waiting && matches!(&signal, ForegroundSignal::PublicationDrained) {
            return self.finish_foreground_failure(foreground);
        }
        let signal = match signal {
            ForegroundSignal::TurnAcknowledged(result) if failure_waiting => {
                return self.finish_failure_acknowledgment(foreground, result);
            }
            signal => signal,
        };
        let failure_cleanup = match &*foreground {
            ForegroundTurn::Active { transaction, .. } => transaction.failure_cleanup_active,
            _ => false,
        };
        let signal = match signal {
            ForegroundSignal::Checkpoint(result) if failure_cleanup => {
                let transaction = match foreground {
                    ForegroundTurn::Active { transaction, .. } => transaction,
                    _ => unreachable!(),
                };
                self.apply_foreground_failure_checkpoint(transaction, result)?;
                return self.advance_foreground_failure(foreground);
            }
            signal => signal,
        };
        if let ForegroundTurn::Starting(start) = foreground {
            match &signal {
                ForegroundSignal::CollectionStarted(disposition) => {
                    start.record_stop(*disposition, start::StopStatus::Pending)?;
                    return Ok(ForegroundAction::Wait);
                }
                ForegroundSignal::CollectionCompleted(disposition, _) => {
                    start.record_stop(*disposition, start::StopStatus::Confirmed)?;
                    self.fail_turn(foreground, TurnCancelledError.into())?;
                    return Ok(ForegroundAction::WaitForPublicationDrain);
                }
                // A failed stop leaves the provider's state unknown. Cleanup must still check
                // whether the provider consumed the input.
                ForegroundSignal::CollectionFailed if start.stop_requested() => {
                    start.fail_stop();
                    self.fail_turn(foreground, TurnCancelledError.into())?;
                    return Ok(ForegroundAction::WaitForPublicationDrain);
                }
                ForegroundSignal::CollectionFailed => return Ok(ForegroundAction::Wait),
                ForegroundSignal::CollectionTimedOut => return Ok(ForegroundAction::Wait),
                _ => {}
            }
        }
        let signal = match signal {
            ForegroundSignal::JobFailed(error)
                if matches!(foreground, ForegroundTurn::Starting(_)) =>
            {
                return self.fail_turn(foreground, error);
            }
            signal => signal,
        };
        if matches!(&signal, ForegroundSignal::InputStaged) {
            return self.start_staged_turn(foreground);
        }
        if matches!(&*foreground, ForegroundTurn::Starting(_)) {
            let ForegroundTurn::Starting(start) = foreground else {
                unreachable!()
            };
            return self.advance_turn_start(start, signal);
        }
        if matches!(&signal, ForegroundSignal::QuestionChanged)
            && self.stale_continuation_waits_for_question(foreground)
        {
            return self.resume_stale_after_question(foreground);
        }
        if matches!(&signal, ForegroundSignal::QuestionChanged)
            && matches!(&*foreground, ForegroundTurn::Active { phase: TurnPhase::Finalizing, transaction, .. }
                if transaction.finalization.as_ref().is_some_and(|finalization| finalization.goal_waiting_questions))
        {
            return self.resume_foreground_goal_after_question(foreground);
        }
        if matches!(&*foreground, ForegroundTurn::Active { phase: TurnPhase::Finalizing, .. })
            && matches!(
                &signal,
                ForegroundSignal::ApplyTurnReport
                    | ForegroundSignal::FinalizeResponseRequested
                    | ForegroundSignal::ResumeStaleRequested
                    | ForegroundSignal::PublicationDrained
                    | ForegroundSignal::Checkpoint(_)
                    | ForegroundSignal::FinalCheckpoint(_)
                    | ForegroundSignal::SettlementReady { .. }
                    | ForegroundSignal::TurnAcknowledged(_)
                    | ForegroundSignal::PlanSubmissionCompleted(_)
                    | ForegroundSignal::GoalProgressCompleted(_)
                    | ForegroundSignal::ExecutionProgressCompleted(_)
                    | ForegroundSignal::Published(
                        TurnPublication::Mutation { .. }
                            | TurnPublication::Clarification
                            | TurnPublication::FinalResponse(_),
                        _,
                    )
            )
        {
            return self.step_foreground_finalization(foreground, signal);
        }
        let signal = match signal {
            ForegroundSignal::ProviderReady => return self.apply_provider_reply(foreground),
            ForegroundSignal::QuestionStopped(result) => {
                let ForegroundTurn::Active { phase: TurnPhase::Running, transaction, .. } = foreground else {
                    crate::error::bail!("question cleanup requires a running turn");
                };
                transaction.question_stop_pending = false;
                let report = match *result {
                    Ok(report) => report,
                    Err(error) => return self.fail_foreground(transaction, error),
                };
                transaction.question_override = Some(report);
                return Ok(ForegroundAction::Wait);
            }
            ForegroundSignal::CleanupCompleted {
                original,
                recovery,
                cleanup,
            } => {
                return self.complete_foreground_cleanup(foreground, original, recovery, cleanup);
            }
            signal => signal,
        };
        let already_finalizing = matches!(foreground, ForegroundTurn::Active { phase: TurnPhase::Finalizing, .. });
        let (transaction, start) = match foreground {
            ForegroundTurn::Active { transaction, start, .. } => (transaction, start),
            _ => crate::error::bail!("foreground signal arrived without an active turn"),
        };
        let action = match signal {
            ForegroundSignal::TodosRead => {
                let Some(change) = todos::complete(self, transaction)? else {
                    return Ok(ForegroundAction::Wait);
                };
                let updates = self.pending_updates(vec![SessionUpdate::DocumentChanged(change)])?;
                Ok(transaction.publish_observations(updates))
            }
            ForegroundSignal::ProviderEvent(observation) => {
                // Apply through the merged queue so queued session events with earlier native
                // sequences are not overtaken by this sink event.
                transaction
                    .pending_session_observations
                    .push_back(observation);
                self.apply_foreground_session_observations(transaction)
            }
            ForegroundSignal::Cancelled if transaction.collection.is_some() => {
                // Stop already started cleanup. A second interrupt could drop unread events.
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::Cancelled => {
                self.fail_foreground(transaction, TurnCancelledError.into())
            }
            ForegroundSignal::QuestionChanged => {
                self.handle_foreground_question_change(transaction)
            }
            ForegroundSignal::Checkpoint(result) => {
                self.apply_foreground_checkpoint(transaction, result)
            }
            ForegroundSignal::UserInput(input) => {
                Ok(self.prepare_foreground_input(transaction, input))
            }
            ForegroundSignal::SteeringFinished(input, flight) => {
                if let Some(input) = input {
                    transaction.steering.deferred.push_back(input);
                } else {
                    // Only sent messages can extend the provider's accepted input range.
                    transaction.steering.refresh_readiness = true;
                }
                drop(flight);
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::ExecutionControl(control) => {
                Ok(self.prepare_foreground_control(transaction, control))
            }
            ForegroundSignal::ExecutionControlEvidence {
                response,
                result,
            } => self.apply_foreground_control_evidence(transaction, response, *result),
            // Stopping blocks new scans. Waiting for one here would also block finalization.
            ForegroundSignal::PlanScan if transaction.plan_scan_hold().is_some() => {
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::PlanScan => Ok(ForegroundAction::Run(
                self.prepare_foreground_scan(transaction)?,
            )),
            ForegroundSignal::PlanScanned(result) => {
                self.apply_foreground_scan(transaction, *result)
            }
            ForegroundSignal::CollectionStarted(disposition) => {
                start.record_stop(disposition, start::StopStatus::Pending)?;
                if matches!(disposition, ForegroundCollection::Cancel(_))
                    && !transaction.context.exchange.record().is_finished()
                {
                    let exchange = transaction.context.exchange.record();
                    self.store.save_stop_cause(
                        &exchange.session_id,
                        &exchange.id,
                        exchange.elapsed(self.clock.now_ms()),
                    )?;
                }
                transaction.collection = Some(disposition);
                if let Some(finalization) = transaction.finalization.as_mut() {
                    finalization.set_collection(disposition);
                }
                self.record_foreground_collection(
                    transaction,
                    crate::session::ExchangeCollection::Pending,
                )
            }
            ForegroundSignal::CollectionTimedOut => {
                if transaction.collection.is_none() {
                    return Ok(ForegroundAction::Wait);
                }
                self.record_foreground_collection(
                    transaction,
                    crate::session::ExchangeCollection::TimedOut,
                )
            }
            ForegroundSignal::CollectionCompleted(disposition, withdrawn) => {
                transaction.withdrawn_input = withdrawn;
                start.record_stop(disposition, start::StopStatus::Confirmed)?;
                transaction.collection = Some(disposition);
                if let Some(finalization) = transaction.finalization.as_mut() {
                    finalization.set_collection(disposition);
                }
                if !already_finalizing {
                    transaction.native.cancel_unsent();
                }
                self.collect_foreground_observations(transaction)?;
                // A collected cancellation may already be settling an output-free prompt,
                // which waits for this positive collection before deleting its exchange.
                if transaction.failure.is_some() {
                    return self.advance_foreground_failure(foreground);
                }
                // Keep the stop label until the command resumes or closes this exchange.
                let active = &mut transaction.context.exchange;
                if !active.record().is_finished() {
                    active.record_mut().collection = Some(crate::session::ExchangeCollection::Settling);
                }
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::CollectionFailed => {
                start.fail_stop();
                // A failed stop cannot prove the provider left the prompt unused.
                // Settle without restoring it before the session restarts the provider.
                if transaction.failure.is_some() {
                    return self.advance_foreground_failure(foreground);
                }
                // A cleanup already in flight records the turn's failure when it completes, and
                // a finalizing turn already holds its native result and settles on its own.
                if transaction.failure_cleanup_active || already_finalizing {
                    return Ok(ForegroundAction::Wait);
                }
                // A prompt cancelled before it was sent has no provider result to wait for.
                // End the turn now so the session can restart the provider.
                self.fail_foreground(
                    transaction,
                    crate::session::command::CommandError::StopFailed.into(),
                )
            }
            ForegroundSignal::SessionObservationsReady
                if transaction.observation_publication_in_flight =>
            {
                self.collect_foreground_observations(transaction)?;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::SessionObservationsReady => {
                self.apply_foreground_session_observations(transaction)
            }
            ForegroundSignal::PublicationFailed(error) => {
                self.fail_foreground(transaction, error.into())
            }
            ForegroundSignal::JobFailed(error)
                if transaction.collection.is_some()
                    && (matches!(error.kind(), crate::error::HarnessError::TurnCancelledError(_))
                        || matches!(
                            error.kind(),
                            crate::error::HarnessError::ProviderError(provider_error)
                                if provider_error.is_clean_cancellation()
                        )) =>
            {
                if already_finalizing {
                    return self.fail_foreground(transaction, error);
                }
                transaction.native.cancel_unsent();
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::JobFailed(error) => self.fail_foreground(transaction, error),
            ForegroundSignal::Published(TurnPublication::Observation, result) => {
                transaction.observation_publication_in_flight = false;
                result?;
                if !transaction.pending_session_observations.is_empty() {
                    self.apply_foreground_session_observations(transaction)
                } else {
                    Ok(ForegroundAction::Wait)
                }
            }
            ForegroundSignal::Streamed(events) => {
                start.events.extend(events);
                if !transaction.observation_publication_in_flight
                    && !transaction.pending_session_observations.is_empty()
                {
                    self.apply_foreground_session_observations(transaction)
                } else {
                    Ok(ForegroundAction::Wait)
                }
            }
            ForegroundSignal::Publish(..) => {
                crate::error::bail!("turn events must be published before resuming the turn")
            }
            ForegroundSignal::StartRequested
            | ForegroundSignal::InputStaged
            | ForegroundSignal::QuestionCatalog(_)
            | ForegroundSignal::Published(..)
            | ForegroundSignal::PreviousExchangeReady(_)
            | ForegroundSignal::PriorInitialCompleted(_)
            | ForegroundSignal::PriorFinalCompleted(_)
            | ForegroundSignal::OpeningCheckpoint(_)
            | ForegroundSignal::ThreadOpened(_)
            | ForegroundSignal::QuestionStopped(_)
            | ForegroundSignal::ProviderReady
            | ForegroundSignal::CleanupCompleted { .. }
            | ForegroundSignal::FailureCheckpointCompleted(_)
            | ForegroundSignal::FinalCheckpoint(_)
            | ForegroundSignal::FailureBaselineCompleted(_)
            | ForegroundSignal::StartCleanupCompleted(_)
            | ForegroundSignal::StartFailureCheckpointCompleted(_)
            | ForegroundSignal::ToolCallback(_)
            | ForegroundSignal::PlanSubmissionCompleted(_)
            | ForegroundSignal::GoalProgressCompleted(_)
            | ForegroundSignal::ExecutionProgressCompleted(_)
            | ForegroundSignal::FinalizeResponseRequested
            | ForegroundSignal::ResumeStaleRequested
            | ForegroundSignal::ApplyTurnReport
            | ForegroundSignal::PublicationDrained
            | ForegroundSignal::SettlementReady { .. }
            | ForegroundSignal::TurnAcknowledged(_) => {
                crate::error::bail!("foreground signal arrived in the wrong phase")
            }
        }?;
        let failure_drained = transaction.failure.is_some()
            && transaction.pending_session_observations.is_empty()
            && matches!(&action, ForegroundAction::Wait);
        if failure_drained {
            self.advance_foreground_failure(foreground)
        } else {
            Ok(action)
        }
    }

    /// Pause the exchange clock while the user owes an answer, and stop native work for a newly
    /// required question without holding session state.
    ///
    /// A question whose answer resumes a waiting tool, or that the turn must stop for, leaves the
    /// model idle until the user answers, so it suspends the clock as an approval does.
    fn handle_foreground_question_change(
        &mut self,
        transaction: &mut RunningTurn,
    ) -> Result<ForegroundAction> {
        let exchange = &mut transaction.context.exchange;
        let questions = self.observer.questions.exchange_questions(&exchange.record().id)?;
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
        let mut timeline = SessionTimeline::lock(&self.observer.timeline)?;
        let rows_changed = exchange.update(&mut timeline, |record| {
            if !record.observe_question_waits(&awaited, self.clock.now_ms()) {
                return Ok(None);
            }
            let rows_changed = !required_input_stop
                && crate::session::questions::QuestionRows::for_exchange(record, &questions)?
                    .is_some_and(|rows| rows.apply(record));
            Ok(Some(rows_changed))
        })?;
        if !required_input_stop {
            let Some(rows_changed) = rows_changed else {
                return Ok(ForegroundAction::Wait);
            };
            let status = self.exchange_status(Some(exchange.record()))?;
            let patch = timeline.publish_question_wait(exchange.record(), rows_changed, &status)?;
            drop(timeline);
            let updates = self.content_updates(exchange, patch, None, None)?;
            let pending_updates = self.pending_updates(updates)?;
            transaction.observation_publication_in_flight = true;
            return Ok(ForegroundAction::Run(
                ForegroundJob::Publish(TurnPublication::Observation, pending_updates),
            ));
        }
        drop(timeline);
        transaction.question_enabled = false;
        transaction.question_stop_pending = true;
        Ok(ForegroundAction::Run(ForegroundJob::QuestionStop {
            provider: self.provider_runtime.provider.clone(),
            engine: transaction.engine.clone(),
            scope: transaction
                .engine
                .active_invocation_scope()?
                .unwrap_or_else(|| transaction.context.scope.clone()),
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
    pub(in crate::session) fn apply_foreground_session_observations(
        &mut self,
        transaction: &mut RunningTurn,
    ) -> Result<ForegroundAction> {
        self.collect_foreground_observations(transaction)?;
        let mut combined: Option<PendingUpdates> = None;
        while let Some(observation) = transaction.pending_session_observations.pop_front() {
            if todos::observe(self, transaction, &observation) {
                continue;
            }
            let is_root_turn_completed = matches!(
                &observation,
                QueueItem::Event(HarnessEvent::Native { scope, event, .. })
                    if scope.thread_id() == transaction.context.scope.thread_id()
                    && matches!(
                        event.as_ref(),
                        ProviderEvent::Turn {
                            event: forge_provider_api::TurnEvent::Completed(_),
                            ..
                        }
                    )
            );
            let pending_updates = self.route_turn_event(transaction, observation)?;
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
                || transaction.context.exchange.record().is_finished()
                || (transaction.question_enabled
                    && transaction.question_changes.has_changed().unwrap_or(false));
            if interactive_boundary {
                break;
            }
        }
        let Some(pending_updates) = combined else {
            return Ok(ForegroundAction::Wait);
        };
        Ok(transaction.publish_observations(pending_updates))
    }

    fn route_turn_event(
        &mut self,
        transaction: &mut RunningTurn,
        observation: QueueItem,
    ) -> Result<Option<PendingUpdates>> {
        let root = transaction.context.scope.thread_id();
        if let QueueItem::Event(event) = &observation
            && (agent_events::is_lifecycle(event)
                || (event.scope().thread_id() != root && !event.scope().thread().is_root()))
        {
            let updates = self.apply_child_event(event)?;
            return self.pending_updates(updates).map(Some);
        }
        let root_update = matches!(&observation,
            QueueItem::Event(HarnessEvent::Native { event, scope, .. })
                if scope.thread_id() == root && matches!(event.as_ref(),
                    ProviderEvent::Thread {
                        event: forge_provider_api::ThreadEvent::ContextUsage(_)
                            | forge_provider_api::ThreadEvent::CompactionUpdated { turn_id: None, .. },
                        ..
                    }
                )
        );
        if root_update || observation.invocation().is_some_and(|scope| {
            scope.exchange_id.as_str() == transaction.context.exchange.record().id
        }) {
            return self.apply_foreground_observation(transaction, observation).map(Some);
        }
        match &observation {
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
                let events = self.observe_session_event(observation)?;
                if events.is_empty() {
                    return Ok(None);
                }
                self.pending_updates_with_events(Vec::new(), events).map(Some)
            }
        }
    }

    /// Keep invocation events even if the session event queue fails.
    pub(in crate::session) fn collect_foreground_observations(
        &self,
        transaction: &mut RunningTurn,
    ) -> Result<()> {
        let mut failure = None;
        while transaction.native.stream_open
            && transaction.pending_session_observations.len() < forge_protocol::MAX_PENDING_FRAMES
        {
            match transaction.native.events.try_next() {
                Ok(Some(event)) => {
                    crate::session::provider::events::QueueItem::retain_in(
                        &mut transaction.pending_session_observations,
                        event,
                    );
                }
                Ok(None) => break,
                Err(error) => {
                    transaction.native.stream_open = false;
                    failure = Some(crate::error::HarnessError::from(error));
                    break;
                }
            }
        }
        let remaining = forge_protocol::MAX_PENDING_FRAMES
            .saturating_sub(transaction.pending_session_observations.len());
        if remaining != 0 && (!transaction.failure_cleanup_active || transaction.draining_events)
        {
            match transaction.session_events.drain_up_to(remaining) {
                Ok(events) => {
                    if events.is_empty() && transaction.session_events.is_closed() {
                        transaction.draining_events = false;
                        transaction.event_claim = None;
                    }
                    for event in events {
                        crate::session::provider::events::QueueItem::retain_in(
                            &mut transaction.pending_session_observations,
                            event,
                        );
                    }
                }
                Err(error) => {
                    transaction.draining_events = false;
                    transaction.event_claim = None;
                    failure = Some(match failure {
                        Some(native) => native.with_secondary(
                            crate::HarnessError::from(error)
                                .context("session observation drain failed"),
                        ),
                        None => crate::error::HarnessError::from(error),
                    });
                }
            }
        }
        failure.map_or(Ok(()), Err)
    }

    /// Freeze elapsed time while the provider finishes stopping the turn.
    fn record_foreground_collection(
        &mut self,
        transaction: &mut RunningTurn,
        collection: crate::session::ExchangeCollection,
    ) -> Result<ForegroundAction> {
        let active = &mut transaction.context.exchange;
        if active.record().is_finished() {
            return Ok(ForegroundAction::Wait);
        }
        let cancel = matches!(transaction.collection, Some(ForegroundCollection::Cancel(_)));
        self.update_paused_exchange(active, |exchange, now_ms| {
            exchange.collection = Some(collection);
            exchange.cancellation_requested |= cancel;
            exchange.pause(now_ms);
        })?;
        Ok(ForegroundAction::Wait)
    }

    /// Show the timeout even when the turn has already left the foreground.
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
    fn publish_observations(&mut self, updates: PendingUpdates) -> ForegroundAction {
        if updates.events.is_empty() {
            return ForegroundAction::Run(ForegroundJob::Stream(updates));
        }
        self.observation_publication_in_flight = true;
        ForegroundAction::Run(ForegroundJob::Publish(TurnPublication::Observation, updates))
    }
}
