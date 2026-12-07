//! Apply one owned foreground signal under the broker's short state lock.

use super::*;

impl HarnessBroker {
    /// Route one admitted signal to its owner-checked state transition.
    pub(crate) fn step_foreground(
        &mut self,
        dispatch: &mut TurnTransaction,
        signal: ForegroundSignal,
    ) -> Result<ForegroundAction> {
        let receipt = match dispatch {
            TurnTransaction::Admitting(admission)
            | TurnTransaction::Running { admission, .. }
            | TurnTransaction::Finalizing { admission, .. } => admission.input_submission.take(),
            TurnTransaction::Done(_) | TurnTransaction::Transitioning => None,
        };
        let previous = std::mem::replace(&mut self.input_submission, receipt);
        let result = self.step_foreground_inner(dispatch, signal);
        let receipt = std::mem::replace(&mut self.input_submission, previous);
        match dispatch {
            TurnTransaction::Admitting(admission)
            | TurnTransaction::Running { admission, .. }
            | TurnTransaction::Finalizing { admission, .. } => admission.input_submission = receipt,
            TurnTransaction::Done(_) | TurnTransaction::Transitioning => {}
        }
        result
    }

    /// Apply one signal with the current admission's receipt installed for legacy reducers.
    fn step_foreground_inner(
        &mut self,
        dispatch: &mut TurnTransaction,
        signal: ForegroundSignal,
    ) -> Result<ForegroundAction> {
        let signal = match signal {
            ForegroundSignal::LiveHost(request) => {
                return self.begin_live_host_effect(dispatch, *request);
            }
            ForegroundSignal::PlanMutationCompleted(result) if matches!(dispatch, TurnTransaction::Running { transaction, .. } | TurnTransaction::Finalizing { transaction, .. } if transaction.live_host.is_some()) =>
            {
                return self.complete_live_plan_mutation(dispatch, result);
            }
            ForegroundSignal::PlanSubmissionCompleted(result) if matches!(dispatch, TurnTransaction::Running { transaction, .. } | TurnTransaction::Finalizing { transaction, .. } if transaction.live_host.is_some()) =>
            {
                return self.complete_live_plan_submission(dispatch, result);
            }
            ForegroundSignal::PlanTerminalPublished(result) if matches!(dispatch, TurnTransaction::Running { transaction, .. } | TurnTransaction::Finalizing { transaction, .. } if transaction.live_host.is_some()) =>
            {
                return self.complete_live_host_publication(dispatch, result);
            }
            ForegroundSignal::AdmissionCleanupCompleted(result) => {
                return self.complete_staged_admission_cleanup(dispatch, result);
            }
            ForegroundSignal::AdmissionFailureCheckpointCompleted(result) => {
                return self.complete_staged_admission_checkpoint(dispatch, result);
            }
            ForegroundSignal::FailureAdmissionEventsForwarded(result) => {
                return self.foreground_failure_admission_events_forwarded(dispatch, result);
            }
            ForegroundSignal::FailurePublicationCompleted(result) => {
                return self.foreground_failure_published(dispatch, result);
            }
            ForegroundSignal::FailureCheckpointCompleted(result) => {
                return self.complete_foreground_failure_checkpoint(dispatch, result);
            }
            ForegroundSignal::FailureBaselineCompleted(result) => {
                return self.complete_failure_baseline(dispatch, result);
            }
            signal => signal,
        };
        let failure_waiting = match &*dispatch {
            TurnTransaction::Admitting(admission)
            | TurnTransaction::Running { admission, .. }
            | TurnTransaction::Finalizing { admission, .. } => admission.failure.is_some(),
            TurnTransaction::Done(_) | TurnTransaction::Transitioning => false,
        };
        if failure_waiting && matches!(&signal, ForegroundSignal::PublicationDrained) {
            return self.finish_foreground_failure(dispatch);
        }
        let signal = match signal {
            ForegroundSignal::SettlementCommitted(result) if failure_waiting => {
                return self.complete_failure_settlement_commit(dispatch, result);
            }
            signal => signal,
        };
        let failure_cleanup = match &*dispatch {
            TurnTransaction::Running { transaction, .. }
            | TurnTransaction::Finalizing { transaction, .. } => transaction.failure_cleanup_active,
            _ => false,
        };
        let signal = match signal {
            ForegroundSignal::Checkpoint(result) if failure_cleanup => {
                let transaction = match dispatch {
                    TurnTransaction::Running { transaction, .. }
                    | TurnTransaction::Finalizing { transaction, .. } => transaction,
                    _ => unreachable!(),
                };
                self.apply_foreground_failure_checkpoint(transaction, result)?;
                return self.advance_foreground_failure(dispatch);
            }
            signal => signal,
        };
        if matches!(
            &signal,
            ForegroundSignal::Native(NativeForegroundSignal::NativeReady(_))
        ) && let TurnTransaction::Running { transaction, .. }
        | TurnTransaction::Finalizing { transaction, .. } = dispatch
        {
            transaction.acknowledge_native_result();
        }
        if let TurnTransaction::Admitting(admission) = dispatch {
            match &signal {
                ForegroundSignal::CollectionStarted(disposition) => {
                    admission.begin_owner_collection(*disposition)?;
                    return Ok(ForegroundAction::Wait);
                }
                ForegroundSignal::CollectionCompleted(disposition, _) => {
                    admission.complete_owner_collection(*disposition)?;
                    self.fail_foreground_dispatch(dispatch, TurnCancelled.into())?;
                    return Ok(ForegroundAction::WaitForPublicationDrain);
                }
                // The owner restarts the provider after a failed collection, so this admission
                // ends as the stop asked. Its cleanup collects the native owner itself, because
                // the owner's collection proved nothing.
                ForegroundSignal::CollectionFailed if admission.owner_collection_requested() => {
                    admission.fail_owner_collection();
                    self.fail_foreground_dispatch(dispatch, TurnCancelled.into())?;
                    return Ok(ForegroundAction::WaitForPublicationDrain);
                }
                ForegroundSignal::CollectionFailed => return Ok(ForegroundAction::Wait),
                ForegroundSignal::CollectionTimedOut => return Ok(ForegroundAction::Wait),
                _ => {}
            }
        }
        let signal = match signal {
            ForegroundSignal::EffectFailed(error)
                if matches!(dispatch, TurnTransaction::Admitting(_)) =>
            {
                return self.fail_foreground_dispatch(dispatch, error);
            }
            signal => signal,
        };
        if matches!(&signal, ForegroundSignal::AdmissionPrepared) {
            return self.admit_prepared_foreground(dispatch);
        }
        if matches!(&*dispatch, TurnTransaction::Admitting(_)) {
            let TurnTransaction::Admitting(admission) = dispatch else {
                unreachable!()
            };
            return self.step_foreground_admission(admission, signal);
        }
        if matches!(&signal, ForegroundSignal::QuestionChanged)
            && self.stale_continuation_waits_for_question(dispatch)
        {
            return self.resume_stale_after_question(dispatch);
        }
        if matches!(&signal, ForegroundSignal::QuestionChanged)
            && matches!(&*dispatch, TurnTransaction::Finalizing { transaction, .. }
                if transaction.finalization.as_ref().is_some_and(|finalization| finalization.goal_waiting_questions))
        {
            return self.resume_foreground_goal_after_question(dispatch);
        }
        if matches!(&*dispatch, TurnTransaction::Finalizing { .. })
            && matches!(
                &signal,
                ForegroundSignal::FinalizeEffectsRequested
                    | ForegroundSignal::FinalizeChecksRequested
                    | ForegroundSignal::FinalizeCheckContinuationRequested
                    | ForegroundSignal::PublicationDrained
                    | ForegroundSignal::Checkpoint(_)
                    | ForegroundSignal::FinalCheckpoint(_)
                    | ForegroundSignal::AutomaticCheckRefreshed(_)
                    | ForegroundSignal::AutomaticCheckCompleted(_)
                    | ForegroundSignal::SettlementReady { .. }
                    | ForegroundSignal::SettlementCommitted(_)
                    | ForegroundSignal::PlanMutationCompleted(_)
                    | ForegroundSignal::PlanSubmissionCompleted(_)
                    | ForegroundSignal::PlanQuestionCompleted(_)
                    | ForegroundSignal::GoalProgressCompleted(_)
                    | ForegroundSignal::ExecutionProgressCompleted(_)
                    | ForegroundSignal::TerminalWorkspaceCompleted(_)
                    | ForegroundSignal::PlanTerminalPublished(_)
                    | ForegroundSignal::ClarificationPublished(_)
                    | ForegroundSignal::CheckRepairPublished(_)
                    | ForegroundSignal::CompactionCompleted(_)
                    | ForegroundSignal::AutoCompactionPublished(_)
                    | ForegroundSignal::FinalResponsePublished(_)
            )
        {
            return self.step_foreground_finalization(dispatch, signal);
        }
        let signal = match signal {
            ForegroundSignal::Native(NativeForegroundSignal::NativeReady(
                ProviderAttempt::Stale {
                    request,
                    command,
                    retry,
                },
            )) => {
                return self.refresh_stale_continuation(
                    dispatch,
                    *request,
                    command.map(|command| *command),
                    retry,
                );
            }
            ForegroundSignal::Native(NativeForegroundSignal::NativeReady(
                ProviderAttempt::Ready(ready),
            )) => {
                let TurnTransaction::Running { transaction, .. } = dispatch else {
                    anyhow::bail!("native completion has no running foreground owner");
                };
                if let Err(error) = self.collect_foreground_observations(transaction) {
                    return self.fail_foreground(transaction, error);
                }
                if transaction.question_stop_pending
                    || !transaction.steering.pending_deliveries.is_empty()
                    || transaction.observation_publication_in_flight
                    || !transaction.pending_session_observations.is_empty()
                {
                    transaction.pending_native_ready = Some(*ready);
                    return Ok(ForegroundAction::Wait);
                }
                if transaction.steering.refresh_readiness {
                    // Delivery acceptance may precede a steering turn's start and terminal events.
                    // Refresh the covered-submission barrier before checkpointing the exchange.
                    let mut checkout = transaction.settlement.checkout()?;
                    drop(checkout.take());
                    let engine = transaction.engine.clone();
                    let scope = transaction.state.scope.clone();
                    let settlement = transaction.settlement.clone();
                    transaction.native.restart_observation(async move {
                        let refreshed = engine.wait_ready(scope).await?;
                        settlement.set_batches(refreshed.batches)?;
                        checkout.replace(refreshed.ticket);
                        Ok(ProviderAttempt::Ready(Box::new(refreshed.outcome)))
                    })?;
                    transaction.native_open = true;
                    transaction.steering.refresh_readiness = false;
                    return Ok(ForegroundAction::Wait);
                }
                let ready = *ready;
                let outcome = match transaction.question_override.take() {
                    Some(completion) => ForegroundOutcome::RequiredQuestion {
                        ready,
                        completion: Box::new(completion),
                    },
                    None => ForegroundOutcome::NativeReady(ready),
                };
                return self.complete_foreground_native(dispatch, outcome);
            }
            ForegroundSignal::QuestionStopped(result) => {
                let TurnTransaction::Running { transaction, .. } = dispatch else {
                    anyhow::bail!("question cleanup has no running foreground owner");
                };
                transaction.question_stop_pending = false;
                let completion = match *result {
                    Ok(completion) => completion,
                    Err(error) => return self.fail_foreground(transaction, error),
                };
                transaction.question_override = Some(completion);
                return Ok(ForegroundAction::Wait);
            }
            ForegroundSignal::CleanupCompleted { original, cleanup } => {
                return self.complete_foreground_cleanup(dispatch, original, cleanup);
            }
            signal => signal,
        };
        let already_finalizing = matches!(dispatch, TurnTransaction::Finalizing { .. });
        let (transaction, admission) = match dispatch {
            TurnTransaction::Running {
                transaction,
                admission,
            }
            | TurnTransaction::Finalizing {
                transaction,
                admission,
            } => (transaction, admission),
            _ => anyhow::bail!("foreground signal arrived without a running owner"),
        };
        let action = match signal {
            ForegroundSignal::Native(NativeForegroundSignal::ProviderEvent(observation)) => {
                // Apply through the merged queue so queued session events with earlier native
                // sequences are not overtaken by this sink event.
                transaction
                    .pending_session_observations
                    .push_back(observation);
                self.apply_foreground_session_observations(transaction)
            }
            ForegroundSignal::Native(NativeForegroundSignal::Cancelled)
                if transaction.collection.is_some() =>
            {
                // The owner already holds collection authority; a second cleanup would retire its reader early.
                transaction.native_open = transaction.native.has_dispatched_task();
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::Native(NativeForegroundSignal::Cancelled) => {
                self.fail_foreground(transaction, TurnCancelled.into())
            }
            ForegroundSignal::Native(NativeForegroundSignal::ToolExpired(expired)) => {
                self.handle_foreground_timeout(transaction, expired)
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
            ForegroundSignal::UserDeliverySettled(input, flight) => {
                if let Some(input) = input {
                    transaction.steering.deferred.push_back(input);
                } else {
                    // Refresh only after successful delivery can extend native coverage.
                    // A staged effect cancelled before delivery leaves no later readiness to collect.
                    transaction.steering.refresh_readiness = true;
                }
                drop(flight);
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::AgentChanged => self.poll_foreground_agents(transaction),
            ForegroundSignal::AgentDelivery(delivery) => {
                let (task, result) = *delivery;
                self.apply_foreground_agent_result(transaction, &task, result)
            }
            ForegroundSignal::AgentResultDelivered {
                flight,
                task,
                result,
            } => {
                // Release the deferred native result only after acknowledgement is recorded.
                let applied = self.apply_foreground_agent_result(transaction, &task, result);
                drop(flight);
                applied
            }
            ForegroundSignal::AgentApprovalsCancelled { completion, result } => {
                self.apply_foreground_agent_completion(transaction, *completion, result)
            }
            ForegroundSignal::AgentInterrupted(operation) => {
                self.apply_foreground_agent_interrupt(transaction, operation)
            }
            ForegroundSignal::AgentSpawnPrepared {
                request,
                prepared,
                builtin_assignment,
            } => self.apply_foreground_agent_preparation(
                transaction,
                request,
                *prepared,
                builtin_assignment,
            ),
            ForegroundSignal::AgentMessageSteered {
                request,
                registry,
                owner,
                result,
            } => self.commit_foreground_agent_message(
                transaction,
                request,
                Some((owner, registry)),
                result,
            ),
            ForegroundSignal::ExecutionControl(control) => {
                Ok(self.prepare_foreground_control(transaction, control))
            }
            ForegroundSignal::ExecutionControlEvidence {
                response,
                submission,
                result,
            } => self.apply_foreground_control_evidence(transaction, response, submission, *result),
            ForegroundSignal::ExecutionControlReport {
                response,
                submission,
                result,
            } => self.apply_foreground_control_report(transaction, response, submission, *result),
            // A scan is ordinary work that collection's closed effect gate keeps staged. Finalization
            // would then wait on a result that only arrives once the collecting command times out.
            ForegroundSignal::PlanScan if transaction.plan_scan_hold().is_some() => {
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::PlanScan => Ok(ForegroundAction::Effect(
                self.prepare_foreground_scan(transaction)?,
            )),
            ForegroundSignal::PlanScanned(result) => {
                self.apply_foreground_scan(transaction, *result)
            }
            ForegroundSignal::CollectionStarted(disposition) => {
                admission.begin_owner_collection(disposition)?;
                if matches!(disposition, ForegroundCollection::Cancel(_)) {
                    self.cancel_observed_children_of(&transaction.state.interaction.id);
                    // Saved with the pending collection below, so recovery after a host that ends
                    // mid-stop, as on an editor exit, settles the exchange cancelled.
                    transaction.state.interaction.cancellation_requested = true;
                }
                transaction.collection_met_parked_result |=
                    transaction.native_ready_parked && transaction.pending_native_ready.is_some();
                transaction.collection = Some(disposition);
                if let Some(finalization) = transaction.finalization.as_mut() {
                    finalization.set_collection(disposition);
                }
                self.record_foreground_collection(
                    transaction,
                    crate::exchange::ExchangeCollection::Pending,
                )
            }
            ForegroundSignal::CollectionTimedOut => {
                if transaction.collection.is_none() {
                    return Ok(ForegroundAction::Wait);
                }
                self.record_foreground_collection(
                    transaction,
                    crate::exchange::ExchangeCollection::TimedOut,
                )
            }
            ForegroundSignal::CollectionCompleted(disposition, withdrawn) => {
                transaction.withdrawn_input = withdrawn;
                admission.complete_owner_collection(disposition)?;
                transaction.collection = Some(disposition);
                if let Some(finalization) = transaction.finalization.as_mut() {
                    finalization.set_collection(disposition);
                }
                transaction.native_open = transaction.native.has_dispatched_task();
                if !already_finalizing
                    && !transaction.native_open
                    && transaction.pending_native_ready.is_none()
                {
                    transaction.pending_native_ready = Some(Err(ProviderError::Cancelled));
                }
                self.collect_foreground_observations(transaction)?;
                // A collected cancellation may already be settling an output-free prompt,
                // which waits for this positive collection before deleting its exchange.
                if transaction.failure.is_some() {
                    return self.advance_foreground_failure(dispatch);
                }
                // A restart collection keeps the stop's label too: the command that stopped the
                // turn has not committed yet, and an unlabelled exchange whose turn was
                // interrupted reads as paused until it does. Resuming or closing the exchange,
                // or the command's own release of a parked exchange, clears it.
                if !transaction.state.interaction.is_finished() {
                    transaction.state.interaction.collection =
                        Some(crate::exchange::ExchangeCollection::Settling);
                }
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::CollectionFailed => {
                admission.fail_owner_collection();
                // A failed turn that waited for this collection before restoring its prompt
                // settles now, without restoring: nothing proved the provider left the prompt
                // unconsumed. The owner's provider restart waits for that settlement.
                if transaction.failure.is_some() {
                    return self.advance_foreground_failure(dispatch);
                }
                // A cleanup already in flight records the turn's failure when it completes, and
                // a finalizing turn already holds its native result and settles on its own.
                if transaction.failure_cleanup_active || already_finalizing {
                    return Ok(ForegroundAction::Wait);
                }
                // The owner restarts the provider after a failed collection, and that restart
                // waits for this turn to settle. A running turn with no failure of its own may
                // never receive one: a prompt cancelled before dispatch has no native turn left
                // to report a terminal result. The failed collection therefore ends the turn.
                self.fail_foreground(
                    transaction,
                    crate::exchange::command::CommandFailure::StopFailed.into(),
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
            ForegroundSignal::EffectFailed(error)
                if transaction.collection.is_some()
                    && (error.is::<TurnCancelled>()
                        || error
                            .downcast_ref::<ProviderError>()
                            .is_some_and(ProviderError::is_clean_cancellation)) =>
            {
                if already_finalizing {
                    return self.fail_foreground(transaction, error);
                }
                transaction.native_open = transaction.native.has_dispatched_task();
                if !transaction.native_open && !already_finalizing {
                    transaction
                        .pending_native_ready
                        .get_or_insert(Err(ProviderError::Cancelled));
                }
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::EffectFailed(error) => self.fail_foreground(transaction, error),
            ForegroundSignal::ObservationPublicationDelivered(result) => {
                transaction.observation_publication_in_flight = false;
                admission.events.extend(result?);
                if !transaction.pending_session_observations.is_empty() {
                    self.apply_foreground_session_observations(transaction)
                } else {
                    Ok(ForegroundAction::Wait)
                }
            }
            ForegroundSignal::PublicationDelivered(events) => {
                admission.events.extend(events);
                if !transaction.observation_publication_in_flight
                    && !transaction.pending_session_observations.is_empty()
                {
                    self.apply_foreground_session_observations(transaction)
                } else if transaction.failure.is_some() {
                    Ok(ForegroundAction::Wait)
                } else {
                    self.prepare_foreground_agent_launch(transaction)
                }
            }
            ForegroundSignal::CommandEventsNeedForward { .. } => {
                anyhow::bail!("command events must be forwarded before acknowledgment")
            }
            ForegroundSignal::CommandNeedsForward { .. } => {
                anyhow::bail!("command events must be forwarded before acknowledgment")
            }
            ForegroundSignal::PermissionNeedsForward { .. } => {
                anyhow::bail!("permission events must be forwarded before acknowledgment")
            }
            ForegroundSignal::AdmissionEventsNeedForward { .. } => {
                anyhow::bail!("admission events must be forwarded before acknowledgment")
            }
            ForegroundSignal::FailureAdmissionEventsNeedForward { .. } => {
                anyhow::bail!("admission events must be forwarded before acknowledgment")
            }
            ForegroundSignal::AutoCompactionNeedsForward { .. } => {
                anyhow::bail!("compaction events must be forwarded before acknowledgment")
            }
            ForegroundSignal::CheckRepairNeedsForward { .. } => {
                anyhow::bail!("check repair events must be forwarded before acknowledgment")
            }
            ForegroundSignal::ClarificationNeedsForward { .. } => {
                anyhow::bail!("clarification events must be forwarded before acknowledgment")
            }
            ForegroundSignal::FailurePublicationNeedsForward { .. } => {
                anyhow::bail!("failure events must be forwarded before acknowledgment")
            }
            ForegroundSignal::PlanTerminalNeedsForward { .. } => {
                anyhow::bail!("plan submission events must be forwarded before acknowledgment")
            }
            ForegroundSignal::ObservationPublicationNeedsForward { .. } => {
                anyhow::bail!("observation events must be forwarded before acknowledgment")
            }
            ForegroundSignal::FinalResponseNeedsForward { .. } => {
                anyhow::bail!("final events must be forwarded before acknowledgment")
            }
            ForegroundSignal::AdmissionRequested
            | ForegroundSignal::AdmissionPrepared
            | ForegroundSignal::QuestionCatalog(_)
            | ForegroundSignal::CommandEventsForwarded(_)
            | ForegroundSignal::CommandPublished(_)
            | ForegroundSignal::PermissionPublished(_)
            | ForegroundSignal::AdmissionEventsForwarded(_)
            | ForegroundSignal::PriorObservationReady(_)
            | ForegroundSignal::PriorInitialCompleted(_)
            | ForegroundSignal::PriorFinalCompleted(_)
            | ForegroundSignal::AdmissionWorkspaceCompleted(_)
            | ForegroundSignal::TaskCompacted(_)
            | ForegroundSignal::ProviderPrepared(_)
            | ForegroundSignal::QuestionStopped(_)
            | ForegroundSignal::Native(NativeForegroundSignal::NativeReady(_))
            | ForegroundSignal::CleanupCompleted { .. }
            | ForegroundSignal::FailureAdmissionEventsForwarded(_)
            | ForegroundSignal::FailurePublicationCompleted(_)
            | ForegroundSignal::FailureCheckpointCompleted(_)
            | ForegroundSignal::FinalCheckpoint(_)
            | ForegroundSignal::FailureBaselineCompleted(_)
            | ForegroundSignal::AdmissionCleanupCompleted(_)
            | ForegroundSignal::AdmissionFailureCheckpointCompleted(_)
            | ForegroundSignal::PlanMutationCompleted(_)
            | ForegroundSignal::LiveHost(_)
            | ForegroundSignal::PlanSubmissionCompleted(_)
            | ForegroundSignal::PlanQuestionCompleted(_)
            | ForegroundSignal::GoalProgressCompleted(_)
            | ForegroundSignal::ExecutionProgressCompleted(_)
            | ForegroundSignal::PlanTerminalPublished(_)
            | ForegroundSignal::ClarificationPublished(_)
            | ForegroundSignal::CheckRepairPublished(_)
            | ForegroundSignal::CompactionCompleted(_)
            | ForegroundSignal::AutoCompactionPublished(_)
            | ForegroundSignal::FinalResponsePublished(_)
            | ForegroundSignal::FinalizeChecksRequested
            | ForegroundSignal::FinalizeCheckContinuationRequested
            | ForegroundSignal::TerminalWorkspaceCompleted(_)
            | ForegroundSignal::FinalizeEffectsRequested
            | ForegroundSignal::PublicationDrained
            | ForegroundSignal::AutomaticCheckRefreshed(_)
            | ForegroundSignal::AutomaticCheckCompleted(_)
            | ForegroundSignal::SettlementReady { .. }
            | ForegroundSignal::SettlementCommitted(_) => {
                anyhow::bail!("foreground signal arrived in the wrong phase")
            }
        }?;
        let failure_drained = transaction.failure.is_some()
            && transaction.pending_session_observations.is_empty()
            && matches!(&action, ForegroundAction::Wait);
        if failure_drained {
            self.advance_foreground_failure(dispatch)
        } else {
            Ok(action)
        }
    }

    /// Pause the exchange clock while the user owes an answer, and stop native work for a newly
    /// required question without holding broker state.
    ///
    /// A question whose answer resumes a waiting tool, or that the turn must stop for, leaves the
    /// model idle until the user answers, so it suspends the clock as an approval does.
    fn handle_foreground_question_change(
        &mut self,
        transaction: &mut ForegroundTransaction,
    ) -> Result<ForegroundAction> {
        let exchange = &mut transaction.state.interaction;
        let questions = self.questions.exchange_questions(&exchange.id)?;
        let required_input_stop = questions.iter().any(|question| {
            question.requirement == crate::question::QuestionRequirement::Required
                && question.delivery == crate::question::QuestionDelivery::Message
        });
        let awaited = questions
            .iter()
            .filter(|question| {
                question.pending()
                    && (question.delivery == crate::question::QuestionDelivery::ToolResult
                        || question.requirement == crate::question::QuestionRequirement::Required)
            })
            .map(|question| question.id.as_str().to_owned())
            .collect::<std::collections::BTreeSet<_>>();
        let waits_changed = exchange.commit_question_waits(
            &awaited,
            self.clock.now_ms(),
            |exchange, previous_clock, previous_questions, previous_blockers| {
                self.store.save_question_waits(
                    exchange,
                    previous_clock,
                    previous_questions,
                    previous_blockers,
                )
            },
        )?;
        if !required_input_stop {
            if !waits_changed {
                return Ok(ForegroundAction::Wait);
            }
            let exchange = &transaction.state.interaction;
            let questions = crate::question::QuestionRows::for_exchange(exchange, &questions)?;
            let applied = self.prepare_live_interaction(
                publication::LiveUpdate::QuestionWaitChanged(questions),
                exchange,
            )?;
            let delivery = self.prepare_provider_delivery(applied)?;
            transaction.observation_publication_in_flight = true;
            return Ok(ForegroundAction::Effect(
                ForegroundJob::ObservationPublication(delivery),
            ));
        }
        transaction.question_enabled = false;
        transaction.question_stop_pending = true;
        Ok(ForegroundAction::Effect(ForegroundJob::QuestionStop {
            provider: self.provider.clone(),
            engine: transaction.engine.clone(),
            scope: transaction
                .engine
                .active_invocation_scope()?
                .unwrap_or_else(|| transaction.state.scope.clone()),
            fallback: self
                .session
                .provider_session_id
                .clone()
                .map(TryInto::try_into)
                .transpose()?,
            checkpoint: self.session.provider_checkpoint_id.clone(),
            capability: self.capability.clone(),
        }))
    }

    /// Apply retained session events in order, publishing each before the next is applied.
    pub(super) fn apply_foreground_session_observations(
        &mut self,
        transaction: &mut ForegroundTransaction,
    ) -> Result<ForegroundAction> {
        self.collect_foreground_observations(transaction)?;
        while let Some(observation) = transaction.pending_session_observations.pop_front() {
            if observation.scope().invocation().is_some_and(|scope| {
                scope.exchange_id
                    == forge_provider_api::ExchangeId::from(
                        transaction.state.interaction.id.as_str(),
                    )
            }) {
                let delivery = self.apply_foreground_observation(transaction, observation)?;
                transaction.observation_publication_in_flight = true;
                return Ok(ForegroundAction::Effect(
                    ForegroundJob::ObservationPublication(delivery),
                ));
            }
            let mut events = Vec::new();
            let applied = match &observation {
                crate::provider::session_execution::OwnerObservation::HostFileChange {
                    binding_id,
                    scope,
                    change,
                } => Some(self.apply_observed_file_change(binding_id, scope, change)?),
                crate::provider::session_execution::OwnerObservation::Event(
                    event @ crate::provider::HarnessEvent::Native {
                        event: native_event,
                        ..
                    },
                ) if matches!(
                    native_event.as_ref(),
                    forge_provider_api::ProviderEvent::Item { .. }
                ) =>
                {
                    self.apply_settled_parent_event(&transaction.state.interaction, event)?
                }
                crate::provider::session_execution::OwnerObservation::Event(_)
                | crate::provider::session_execution::OwnerObservation::InputAcceptance {
                    ..
                } => {
                    events.extend(self.observe_session_event(observation)?);
                    None
                }
            };
            if applied.is_some() || !events.is_empty() {
                let mut delivery = self.prepare_provider_delivery(
                    applied.unwrap_or_else(|| AppliedProviderEvent::Effects(Vec::new())),
                )?;
                events.append(&mut delivery.events);
                delivery.events = events;
                transaction.observation_publication_in_flight = true;
                return Ok(ForegroundAction::Effect(
                    ForegroundJob::ObservationPublication(delivery),
                ));
            }
        }
        Ok(ForegroundAction::Wait)
    }

    /// Recover steers only after the stopped invocation's remaining observations arrive.
    pub(crate) fn return_stopped_steers(
        &mut self,
        dispatch: &mut TurnTransaction,
        drafts: &crate::input::StopDraftCollection,
        interrupted: bool,
    ) -> Result<(
        Vec<SessionEvent>,
        Option<super::foreground_undo::StoppedOpeningRewind>,
    )> {
        let (TurnTransaction::Running { transaction, .. }
        | TurnTransaction::Finalizing { transaction, .. }) = dispatch
        else {
            return Ok((Vec::new(), None));
        };
        let mut echoed = Vec::new();
        let mut events = Vec::new();
        let mut late_output = false;
        let mut prose = transaction
            .state
            .interaction
            .turn
            .iter()
            .filter(|turn| turn.provider().scope == transaction.state.scope)
            .flat_map(|turn| turn.messages())
            .filter(|message| {
                matches!(
                    message.kind(),
                    crate::turn::MessageKind::Assistant | crate::turn::MessageKind::Unknown
                )
            })
            .map(|message| message.id().to_owned())
            .collect::<std::collections::HashSet<_>>();
        loop {
            self.collect_foreground_observations(transaction)?;
            if transaction.pending_session_observations.is_empty() {
                break;
            }
            for observation in transaction.pending_session_observations.drain(..) {
                if let OwnerObservation::Event(native @ HarnessEvent::Native { scope, event, .. }) =
                    &observation
                    && scope.invocation() == Some(&transaction.state.scope)
                    && let ProviderEvent::Item { item_id, event, .. } = event.as_ref()
                {
                    use forge_provider_api::{
                        ItemCompletion, ItemEvent, ItemStart, MessageItemEvent,
                    };
                    match event {
                        ItemEvent::Started(ItemStart::UserMessage(message)) => {
                            if let Some(receipt) = &message.submission_id
                                && let Some(address) = native_turn_address(native)
                            {
                                echoed.push((receipt.clone(), address));
                            }
                        }
                        ItemEvent::Started(ItemStart::AgentMessage(message)) => {
                            prose.insert(item_id.as_str().to_owned());
                            late_output |= !message.text.is_empty();
                        }
                        ItemEvent::Message {
                            event: MessageItemEvent::Delta(text),
                        } => {
                            late_output |= prose.contains(item_id.as_str()) && !text.is_empty();
                        }
                        ItemEvent::Completed(ItemCompletion::AgentMessage(message)) => {
                            late_output |= !message.text.is_empty();
                        }
                        event => late_output |= crate::exchange::tool_event(event),
                    }
                }
                events.extend(self.observe_session_event(observation)?);
            }
        }
        let Some(mut exchange) = self
            .store
            .load_exchange(transaction.state.scope.exchange_id.as_str())?
        else {
            return Ok((events, None));
        };
        let mut confirmed = false;
        echoed.retain(|(_, address)| exchange.turn_by_address(address).is_some());
        for (receipt, address) in &echoed {
            if !exchange.input_nodes().any(|input| {
                input.submission_id.as_ref() == Some(receipt) && !input.consumption.is_consumed()
            }) {
                continue;
            }
            let record = self
                .submission_store
                .submission(receipt.as_str())?
                .record()?;
            if !record.is_user_input()
                || record.steering_target()
                    != Some((
                        &address.scope,
                        crate::provider::session_execution::AcceptedInputDelivery::Steering,
                    ))
            {
                continue;
            }
            let Some(id) = record.input_message_id.as_deref() else {
                continue;
            };
            if exchange.confirm_stopped_steering(id, receipt) {
                if self.store.uses_event_history() {
                    let prompt = exchange
                        .input_node(id)
                        .context("confirmed steer is missing")?;
                    self.store.save_indexed_input_acceptance(
                        &exchange,
                        &address.scope,
                        receipt,
                        prompt,
                        self.clock.now_ms(),
                    )?;
                }
                confirmed = true;
            }
        }
        // A replacement may own steers that had never reached the previous invocation.
        // Its opening input is the authority for their order, even without original receipts.
        let carried = transaction
            .request
            .input
            .turn()
            .restarted_steering_ids()
            .collect::<std::collections::HashSet<_>>();
        let mut unread = transaction
            .request
            .input
            .turn()
            .restarted_steering_ids()
            .filter(|id| {
                exchange
                    .input_node(id)
                    .is_some_and(|input| !input.consumption.is_consumed())
            })
            .collect::<Vec<_>>();
        unread.extend(
            exchange
                .input_nodes()
                .filter(|input| {
                    !input.consumption.is_consumed()
                        && matches!(
                            &input.intent,
                            crate::exchange::InputIntent::User {
                                content: crate::input::UserInputContent::UserText { .. },
                            }
                        )
                        && input.submission_id.is_some()
                        && !carried.contains(input.id.as_str())
                })
                .map(|input| input.id.as_str()),
        );
        for steer in drafts.steers() {
            let consumed = exchange
                .input_node(&steer.id)
                .is_some_and(|input| input.consumption.is_consumed());
            let echoed = echoed
                .iter()
                .any(|(receipt, _)| steer.submission_id() == Some(receipt.as_str()));
            if !consumed && !echoed && !unread.contains(&steer.id.as_str()) {
                unread.push(steer.id.as_str());
            }
        }
        if let Some(update) = self.observer.input.return_stopped_steers(
            drafts.operation(),
            &unread,
            drafts.steers(),
        )? {
            events.push(self.event("input_changed", serde_json::to_value(update)?)?);
        }
        if confirmed && !self.store.uses_event_history() {
            self.store.save_exchange(&exchange)?;
        }
        let rewind = if interrupted && !late_output {
            match self.prepare_stopped_opening_rewind(&exchange, &transaction.state.scope, &unread)
            {
                Ok(rewind) => rewind,
                Err(error) => {
                    tracing::debug!(%error, "early Stop could not prepare a conversation rewind");
                    None
                }
            }
        } else {
            None
        };
        if confirmed {
            let patch = self.present_owned_history(exchange, None)?;
            if !patch.is_empty() {
                events.push(self.event("document_changed", patch.notification())?);
            }
        }
        Ok((events, rewind))
    }

    /// Retain invocation events even if the subsequent session inbox reports failure.
    pub(super) fn collect_foreground_observations(
        &self,
        transaction: &mut ForegroundTransaction,
    ) -> Result<()> {
        let mut failure = None;
        while transaction.native.stream_open
            && transaction.pending_session_observations.len() < forge_protocol::MAX_PENDING_FRAMES
        {
            match transaction.native.events.try_next() {
                Ok(Some(event)) => {
                    crate::provider::session_execution::OwnerObservation::retain_in(
                        &mut transaction.pending_session_observations,
                        event,
                    );
                }
                Ok(None) => break,
                Err(error) => {
                    transaction.native.stream_open = false;
                    failure = Some(anyhow::Error::new(error));
                    break;
                }
            }
        }
        let remaining = forge_protocol::MAX_PENDING_FRAMES
            .saturating_sub(transaction.pending_session_observations.len());
        if remaining != 0 && (!transaction.failure_cleanup_active || transaction.failure_inbox_open)
        {
            match transaction.session_events.drain_up_to(remaining) {
                Ok(events) => {
                    if events.is_empty() && transaction.session_events.is_closed() {
                        transaction.failure_inbox_open = false;
                        transaction.inbox_claim = None;
                    }
                    for event in events {
                        crate::provider::session_execution::OwnerObservation::retain_in(
                            &mut transaction.pending_session_observations,
                            event,
                        );
                    }
                }
                Err(error) => {
                    transaction.failure_inbox_open = false;
                    transaction.inbox_claim = None;
                    failure = Some(match failure {
                        Some(native) => {
                            native.context(format!("session observation drain failed: {error}"))
                        }
                        None => anyhow::Error::new(error),
                    });
                }
            }
        }
        failure.map_or(Ok(()), Err)
    }

    /// Persist cleanup reporting and freeze execution time without releasing native ownership.
    fn record_foreground_collection(
        &mut self,
        transaction: &mut ForegroundTransaction,
        collection: crate::exchange::ExchangeCollection,
    ) -> Result<ForegroundAction> {
        let exchange = &mut transaction.state.interaction;
        // A cancel announces its collection only after interrupting the children, and their
        // completions can let finalization settle the exchange first. A label written then would
        // outlive the stop, because only settlement clears it.
        if exchange.is_finished() {
            return Ok(ForegroundAction::Wait);
        }
        exchange.collection = Some(collection);
        self.present_clock_stop(exchange)?;
        Ok(ForegroundAction::Wait)
    }

    /// Retain a stop deadline even after its foreground parked while native cleanup remains owned.
    pub(crate) fn record_collection_timeout(
        &mut self,
        exchange_id: &crate::provider::ExchangeId,
    ) -> Result<()> {
        let mut exchange = self
            .store
            .load_exchange(exchange_id.as_str())?
            .context("cleanup deadline lost its original exchange")?;
        if exchange.is_finished() {
            return Ok(());
        }
        exchange.collection = Some(crate::exchange::ExchangeCollection::TimedOut);
        self.present_clock_stop(&mut exchange)?;
        Ok(())
    }
}
