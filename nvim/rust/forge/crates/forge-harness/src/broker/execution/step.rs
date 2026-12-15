//! Apply one owned foreground signal under the broker's short state lock.

use crate::broker::*;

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
        match dispatch {
            TurnTransaction::Running { transaction, .. } if result.is_ok() => {
                todos::retain_current(self, transaction);
            }
            TurnTransaction::Running { transaction, .. }
            | TurnTransaction::Finalizing { transaction, .. } => transaction.todos = None,
            TurnTransaction::Admitting(_)
            | TurnTransaction::Done(_)
            | TurnTransaction::Transitioning => {}
        }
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
                    crate::error::bail!("native completion has no running foreground owner");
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
                    crate::error::bail!("question cleanup has no running foreground owner");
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
            _ => crate::error::bail!("foreground signal arrived without a running owner"),
        };
        let action = match signal {
            ForegroundSignal::TodosRead => {
                if !todos::complete(self, transaction)? {
                    return Ok(ForegroundAction::Wait);
                }
                // Status has its own document revision. Wake the editor without advancing
                // the transcript or manufacturing a timeline operation.
                let revision = self
                    .presentation
                    .lock()
                    .map_err(|_| {
                        crate::HarnessError::Poisoned("session presentation lock poisoned")
                    })?
                    .revision();
                let update = SessionUpdate::DocumentChanged {
                    patch: TimelinePatch {
                        session_id: self.session.id.clone(),
                        base_revision: revision,
                        revision,
                        operation: Vec::new(),
                    },
                };
                let delivery =
                    self.prepare_provider_delivery(AppliedProviderEvent::Update(update))?;
                transaction.observation_publication_in_flight = true;
                Ok(ForegroundAction::Effect(
                    ForegroundJob::ObservationPublication(delivery),
                ))
            }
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
                recipient,
                receipt,
                result,
            } => self.commit_foreground_agent_message(
                transaction,
                request,
                recipient,
                receipt,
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
                    if !transaction.state.interaction.record().is_finished() {
                        let exchange = transaction.state.interaction.record();
                        self.store.save_resident_stop_cause(
                            &exchange.session_id,
                            &exchange.id,
                            exchange.elapsed(self.clock.now_ms()),
                        )?;
                    }
                    transaction.state.interaction.request_cancellation();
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
                transaction
                    .state
                    .interaction
                    .collect(crate::exchange::ExchangeCollection::Settling);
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
                    && (matches!(error.kind(), crate::error::HarnessError::TurnCancelled(_))
                        || matches!(
                            error.kind(),
                            crate::error::HarnessError::ProviderError(provider_error)
                                if provider_error.is_clean_cancellation()
                        )) =>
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
                crate::error::bail!("command events must be forwarded before acknowledgment")
            }
            ForegroundSignal::CommandNeedsForward { .. } => {
                crate::error::bail!("command events must be forwarded before acknowledgment")
            }
            ForegroundSignal::PermissionNeedsForward { .. } => {
                crate::error::bail!("permission events must be forwarded before acknowledgment")
            }
            ForegroundSignal::AdmissionEventsNeedForward { .. } => {
                crate::error::bail!("admission events must be forwarded before acknowledgment")
            }
            ForegroundSignal::FailureAdmissionEventsNeedForward { .. } => {
                crate::error::bail!("admission events must be forwarded before acknowledgment")
            }
            ForegroundSignal::AutoCompactionNeedsForward { .. } => {
                crate::error::bail!("compaction events must be forwarded before acknowledgment")
            }
            ForegroundSignal::CheckRepairNeedsForward { .. } => {
                crate::error::bail!("check repair events must be forwarded before acknowledgment")
            }
            ForegroundSignal::ClarificationNeedsForward { .. } => {
                crate::error::bail!("clarification events must be forwarded before acknowledgment")
            }
            ForegroundSignal::FailurePublicationNeedsForward { .. } => {
                crate::error::bail!("failure events must be forwarded before acknowledgment")
            }
            ForegroundSignal::PlanTerminalNeedsForward { .. } => {
                crate::error::bail!(
                    "plan submission events must be forwarded before acknowledgment"
                )
            }
            ForegroundSignal::ObservationPublicationNeedsForward { .. } => {
                crate::error::bail!("observation events must be forwarded before acknowledgment")
            }
            ForegroundSignal::FinalResponseNeedsForward { .. } => {
                crate::error::bail!("final events must be forwarded before acknowledgment")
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
            | ForegroundSignal::FinalizeEffectsRequested
            | ForegroundSignal::PublicationDrained
            | ForegroundSignal::AutomaticCheckRefreshed(_)
            | ForegroundSignal::AutomaticCheckCompleted(_)
            | ForegroundSignal::SettlementReady { .. }
            | ForegroundSignal::SettlementCommitted(_) => {
                crate::error::bail!("foreground signal arrived in the wrong phase")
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
        let questions = self.questions.exchange_questions(&exchange.record().id)?;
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
        let waits_changed = exchange.update_question_waits(&awaited, self.clock.now_ms())?;
        if !required_input_stop {
            if !waits_changed {
                return Ok(ForegroundAction::Wait);
            }
            let exchange = transaction.state.interaction.record();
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
    pub(in crate::broker) fn apply_foreground_session_observations(
        &mut self,
        transaction: &mut ForegroundTransaction,
    ) -> Result<ForegroundAction> {
        self.collect_foreground_observations(transaction)?;
        while let Some(observation) = transaction.pending_session_observations.pop_front() {
            if todos::observe(self, transaction, &observation) {
                continue;
            }
            let root_thread_event = matches!(&observation,
            OwnerObservation::Event(HarnessEvent::Native { event, scope, .. })
                if scope.owner() == transaction.state.scope.owner()
                && matches!(event.as_ref(), ProviderEvent::Thread {
                    event: forge_provider_api::ThreadEvent::ContextUsage(_)
                        | forge_provider_api::ThreadEvent::CompactionUpdated { turn_id: None, .. },
                    ..
                }));
            if root_thread_event
                || observation.scope().invocation().is_some_and(|scope| {
                    scope.exchange_id
                        == forge_provider_api::ExchangeId::from(
                            transaction.state.interaction.record().id.as_str(),
                        )
                })
            {
                let delivery = self.apply_foreground_observation(transaction, observation)?;
                transaction.observation_publication_in_flight = true;
                return Ok(ForegroundAction::Effect(
                    ForegroundJob::ObservationPublication(delivery),
                ));
            }
            let mut events = Vec::new();
            let applied = match &observation {
                crate::provider::session_execution::OwnerObservation::HostFileChange { .. } => {
                    crate::error::bail!("native child file effect has no managed assignment");
                }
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
                    self.apply_settled_parent_event(transaction.state.interaction.record(), event)?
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

    /// Retain steering echoes from the stopped invocation's remaining observations.
    pub(crate) fn observe_stopped_steers(
        &mut self,
        dispatch: &mut TurnTransaction,
    ) -> Result<Vec<SessionEvent>> {
        let (TurnTransaction::Running { transaction, .. }
        | TurnTransaction::Finalizing { transaction, .. }) = dispatch
        else {
            return Ok(Vec::new());
        };
        let mut echoed = Vec::new();
        let mut events = Vec::new();
        loop {
            self.collect_foreground_observations(transaction)?;
            if transaction.pending_session_observations.is_empty() {
                break;
            }
            for observation in transaction.pending_session_observations.drain(..) {
                if let OwnerObservation::Event(native @ HarnessEvent::Native { scope, event, .. }) =
                    &observation
                    && scope.invocation() == Some(&transaction.state.scope)
                    && let ProviderEvent::Item {
                        item_id,
                        event:
                            forge_provider_api::ItemEvent::Started(
                                forge_provider_api::ItemStart::UserMessage(message),
                            ),
                        ..
                    } = event.as_ref()
                    && let Some(receipt) = &message.submission_id
                    && let Some(address) = native_turn_address(native)
                {
                    echoed.push((receipt.clone(), address, item_id.as_str().to_owned()));
                }
                events.extend(self.observe_session_event(observation)?);
            }
        }
        let original = transaction.state.interaction.record();
        let mut stopped = self
            .retained_settlement_exchange(&original.id)?
            .filter(Exchange::is_finished);
        let mut confirmed = false;
        echoed.retain(|(_, address, _)| original.turn_by_address(address).is_some());
        for (receipt, address, source_item) in &echoed {
            let record = self
                .submission_store
                .submission(receipt.as_str())?
                .record()?;
            if !record.belongs_to_queue()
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
            if stopped
                .as_ref()
                .unwrap_or(original)
                .input_node(id)
                .is_none_or(|input| !input.consumption.is_consumed())
            {
                self.store.retain_stopped_steer_echo(
                    &address.scope,
                    &record,
                    id,
                    source_item,
                    self.clock.now_ms(),
                )?;
                if let Some(exchange) = stopped.as_mut()
                    && exchange.input_node(id).is_some_and(|input| {
                        input.consumption == crate::exchange::InputConsumption::Unconfirmed
                            && input.restarted_submission.is_none()
                    })
                {
                    exchange.restore_restarted_steering_consumed(id)?;
                    confirmed = true;
                }
            }
        }
        if confirmed {
            let patch =
                self.present_admitted_interaction(stopped.expect("confirmed resident Stop"))?;
            if !patch.is_empty() {
                events.push(self.event(
                    forge_protocol::contract::SessionEventName::DocumentChanged,
                    patch.notification(),
                )?);
            }
        }
        Ok(events)
    }

    /// Retain invocation events even if the subsequent session inbox reports failure.
    pub(in crate::broker) fn collect_foreground_observations(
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
                    failure = Some(crate::error::HarnessError::from(error));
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
        if exchange.collect(collection) {
            exchange.present_clock_stop(self)?;
        }
        Ok(ForegroundAction::Wait)
    }

    /// Retain a stop deadline even after its foreground parked while native cleanup remains owned.
    pub(crate) fn record_collection_timeout(
        &mut self,
        exchange_id: &crate::provider::ExchangeId,
    ) -> Result<()> {
        let Some(mut exchange) = self.retained_settlement_exchange(exchange_id.as_str())? else {
            return Ok(());
        };
        if exchange.is_finished() {
            return Ok(());
        }
        exchange.collection = Some(crate::exchange::ExchangeCollection::TimedOut);
        self.present_clock_stop(&mut exchange)?;
        if let Some(parked) = self
            .exchange_runtime
            .as_mut()
            .and_then(|runtime| runtime.waiting.as_deref_mut())
            && parked.id == exchange.id
        {
            parked.collection = exchange.collection;
            parked.clock = exchange.clock;
        }
        Ok(())
    }
}
