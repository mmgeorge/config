//! Advance the session's exchange owner through update steps: intake, admission, effects, and wakes.

use crate::input::InputDeliveryPolicy;
use std::{
    collections::{HashMap, VecDeque},
    sync::Arc,
};

use crate::error::Result;
use forge_protocol::outbound::MessageSender;
use futures_util::{FutureExt, StreamExt};
use tokio::sync::{Mutex, mpsc, oneshot};
use tokio::task::JoinSet;

use super::active_command::{ActiveCommand, CommandEvent};
use super::command::InputControl;
use super::command::{
    Command, CommandFailure, CommandId, CommandOutcome, CommandRequest, ConfigurationRejection,
    ExecuteCommandError, InputRevision,
};
use super::failure::OperationFailure;
use super::foreground_publication::{forward_signal, run_foreground_job};
use super::input_command::{InputCommandFailure, InputCommandRun, PreparedInput, apply_input};
use super::input_delivery::{
    InputDeliveryEvent, InputDeliveryOffer, InputDeliveryProgress, InputDeliveryRun,
    InputForegroundSource, RetainedInput, SteeringDeliveryOffer, SteeringDispatchTarget,
};
#[cfg(test)]
use super::input_receipts::InputReceiptError;
use super::input_receipts::{InputReceiptFact, InputReceiptWake, InputReceipts};
use super::journal::CommandJournalError;
use super::native_command::NativeCommandProgress;
use super::queue::{CommandAdmission, CommandQueue};
use super::recovery::{Recovery, RestartCause};
use super::rollback_run::{RollbackProgress, RollbackRecovery};
use super::services::OwnerServices;
use super::task_command::TaskCommandProgress;
use super::transition::{RetainedTransition, TransitionFailure, TurnStatus};
use crate::provider::ScopeOwner;
use crate::broker::{
    ForegroundAction, ForegroundJob, ForegroundResult, ForegroundSignal, HarnessBroker,
    TurnTransaction,
};
use crate::input::{InputOfferError, InputReadiness};

mod admission;
mod check_admission;
mod execution_state;
mod handlers;
mod intake;
mod state;
mod step;
mod wake;
use super::owner::{OwnerEvent, QuestionUpdatePermit};
use execution_state::ExecutionState;
use state::{DriverEnv, DriverState, FailedWork, RunningTasks};
use step::StepGate;
use wake::{WakeEnd, WakeSelection};

const OWNER_INTAKE_BUDGET: usize = 32;
pub(super) const OWNER_QUEUE_CAPACITY: usize = forge_protocol::MAX_PENDING_FRAMES;

/// Carry the current command and steering gate for one owner intake decision.
struct OwnerIntake<'a> {
    checks_pending: bool,
    active: Option<&'a mut ActiveCommand>,
    foreground_target: Option<super::queue::StopTarget>,
    steering: SteeringAdmission,
}

/// Keep one owner update's services and diagnostic identity together across helpers.
#[derive(Clone, Copy)]
struct OwnerUpdateContext<'a> {
    services: &'a OwnerServices,
    session: &'a str,
    step: u64,
}

/// Hold the unique receiver and advance command and foreground state through update steps.
pub(crate) struct ExchangeDriver {
    receiver: mpsc::Receiver<OwnerEvent>,
    shutdown_retry: Arc<tokio::sync::Notify>,
    commands: CommandQueue,
    intake: Arc<super::owner::CommandIntake>,
    execution_state: ExecutionState,
    failure_reason: Option<String>,
    configuration_attempt: Option<ConfigurationAttempt>,
    deferred_configuration: Option<DeferredConfiguration>,
    /// A command that may have parked an exchange for its turn to run again failed; the owner
    /// settles that exchange once no work remains to own it.
    failed_parking_command: Option<CommandId>,
    /// Why the failed command's parked exchange did not run again, when the failure names it.
    failed_parking_reason: Option<String>,
    failed_steering_exchange: Option<crate::provider::ExchangeId>,
    input_receipts: InputReceipts,
    input_delivery: Option<InputDeliveryRun>,
    question_inputs: super::question_input::QuestionInputs,
    question_waits: super::question_wait::QuestionWaits,
    question_tools: VecDeque<super::question_tool::QuestionTool>,
    pending_approval_timeout: Option<u64>,
    observation_recovery: super::observation_recovery::ObservationRecovery,
    steering: HashMap<super::command::InputId, InputDeliveryRun>,
    steering_order: Arc<tokio::sync::Semaphore>,
    reconnect_requests: VecDeque<PendingReconnect>,
}

/// Preserve the actual source boundary captured before an immutable configuration attempt.
struct ConfigurationAttempt {
    command: CommandId,
    availability: Option<crate::provider::session_execution::NativeAvailabilityReceipt>,
}

/// Retain an unchanged configuration intent until later actual availability can be revalidated.
struct DeferredConfiguration {
    patch: Box<super::command::SessionConfigurationPatch>,
    after: Option<crate::provider::session_execution::NativeAvailabilityReceipt>,
}

struct PendingReconnect {
    reply: oneshot::Sender<Result<super::ReconnectSnapshot, super::ReconnectError>>,
}

impl ExchangeDriver {
    /// Create the driver for an owner whose intake channel and command journal are already open.
    pub(super) fn new(
        receiver: mpsc::Receiver<OwnerEvent>,
        shutdown_retry: Arc<tokio::sync::Notify>,
        commands: CommandQueue,
        intake: Arc<super::owner::CommandIntake>,
    ) -> Self {
        Self {
            receiver,
            shutdown_retry,
            commands,
            intake,
            execution_state: ExecutionState::Ready,
            failure_reason: None,
            configuration_attempt: None,
            deferred_configuration: None,
            failed_parking_command: None,
            failed_parking_reason: None,
            failed_steering_exchange: None,
            input_receipts: InputReceipts::default(),
            input_delivery: None,
            question_inputs: super::question_input::QuestionInputs::default(),
            question_waits: super::question_wait::QuestionWaits::default(),
            question_tools: VecDeque::new(),
            pending_approval_timeout: None,
            observation_recovery: Default::default(),
            steering: HashMap::new(),
            steering_order: Arc::new(tokio::sync::Semaphore::new(1)),
            reconnect_requests: VecDeque::new(),
        }
    }

    /// Commands that collect session work wait for check workers as well as foreground work.
    fn collection_status(&self, state: &DriverState) -> TurnStatus {
        self.work_status(state, !state.check_runs.is_empty())
    }

    /// Prompt delivery fences only the previous foreground invocation.
    fn turn_status(&self, state: &DriverState) -> TurnStatus {
        self.work_status(state, false)
    }

    fn work_status(&self, state: &DriverState, checks_active: bool) -> TurnStatus {
        let scope = match state
            .foreground
            .as_ref()
            .map_or(Ok(None), |runtime| runtime.transaction.invocation_scope())
        {
            Ok(scope) => scope,
            Err(_) => return TurnStatus::Blocked,
        };
        let has_work = state.foreground.is_some()
            || !state.pending.is_empty()
            || !self.steering.is_empty()
            || !state.tasks.input_stops.is_empty()
            || checks_active;
        match self.execution_state {
            ExecutionState::Ready if has_work => {
                scope.map_or(TurnStatus::Local, TurnStatus::Running)
            }
            // Explicit Stop moves the foreground into background collection while any stopped
            // input delivery finishes retiring in `input_stops`. Report local work rather than
            // `Blocked` so shutdown waits for that cleanup to drain instead of failing as uncertain.
            ExecutionState::Retiring if has_work && state.foreground.is_none() => TurnStatus::Local,
            // Delivery retirement and provider recovery both wait for the foreground to end.
            // Admission remains fenced independently; reporting Blocked here would make each
            // wait for the other after the last foreground has already settled.
            ExecutionState::Ready
            | ExecutionState::Stopping
            | ExecutionState::Retiring
            | ExecutionState::Restarting
            | ExecutionState::Failed
                if !has_work =>
            {
                TurnStatus::Idle
            }
            ExecutionState::Ready
            | ExecutionState::Stopping
            | ExecutionState::Retiring
            | ExecutionState::Restarting
            | ExecutionState::Failed => TurnStatus::Blocked,
        }
    }

    /// Serialize snapshot leases after earlier output offers settle, without blocking the owner.
    async fn advance_reconnect(
        &mut self,
        broker: &Arc<Mutex<HarnessBroker>>,
        context: OwnerUpdateContext<'_>,
    ) {
        let OwnerUpdateContext {
            services,
            session,
            step,
        } = context;
        while let Some(request) = self.reconnect_requests.pop_front() {
            if request.reply.is_closed() {
                continue;
            }
            if self.receiver.is_closed() {
                let _ = request.reply.send(Err(super::ReconnectError::OwnerClosed));
                continue;
            }
            // A running turn may hold the broker for its whole duration. Reconnect then reads the
            // committed state with the last published runtime metadata instead of waiting.
            // The capture may read saved history, so it runs on the blocking pool.
            let capture_broker = broker.clone();
            let capture_services = services.clone();
            let result = tokio::task::spawn_blocking(move || {
                super::reconnect::capture(
                    || match capture_broker.try_lock() {
                        Ok(broker) => capture_services.observer.publish_client_snapshot(&broker),
                        Err(_) => capture_services.observer.client_snapshot(),
                    },
                    &capture_services,
                )
            })
            .await
            .unwrap_or_else(|error| {
                Err(super::ReconnectError::Snapshot(
                    crate::error::HarnessError::Rejected(format!(
                        "reconnect capture worker failed: {error}"
                    )),
                ))
            });
            if matches!(
                &result,
                Err(super::ReconnectError::Publication(
                    super::publication::PublicationError::DeliveryInProgress
                ))
            ) {
                self.reconnect_requests.push_front(request);
                return;
            }
            let observed = request.reply.send(result).is_ok();
            tracing::debug!(session, step, observed, "reconnect request resolved");
            return;
        }
    }

    /// Drive command and foreground transitions for the complete session lifetime.
    pub(crate) async fn run(
        mut self,
        broker: Arc<Mutex<HarnessBroker>>,
        session_id: String,
        services: OwnerServices,
        check_runs: crate::checks::owner::CheckOwnerRuns,
    ) {
        let env = DriverEnv {
            broker,
            session_id,
            services,
        };
        let DriverEnv {
            session_id,
            services,
            ..
        } = &env;
        self.commands
            .bind_publications(services.publications.clone());
        let (check_sender, check_events) = crate::checks::owner::CheckOwnerSender::channel();
        let mut state = DriverState::new(services, check_events, check_runs);
        let mut closed = false;
        let mut step = 0_u64;
        let mut continuing_event_phase = false;
        let mut event_budget = OWNER_INTAKE_BUDGET;
        let mut command_at_step_entry = false;
        if let Err(error) = services
            .checks
            .install_owner(check_sender, services.publications.clone())
        {
            self.startup_fail(services, "Install check owner", &error);
        }
        match self.commands.restore_task_delivery(services) {
            Ok(Some(update)) => {
                publish_input_observation(update, None, services, session_id, step);
            }
            Ok(None) => {}
            Err(error) => {
                let error = crate::error::HarnessError::from(error);
                self.startup_fail(services, "Restore task input", &error);
            }
        }
        match super::task_input::retire_queue_copies(services) {
            Ok(Some(update)) => publish_input_observation(update, None, services, session_id, step),
            Ok(None) => {}
            Err(error) => {
                self.startup_fail(services, "Retire old task queue copies", &error.into())
            }
        }
        loop {
            if !continuing_event_phase {
                step = step.checked_add(1).expect("exchange update step exhausted");
                event_budget = OWNER_INTAKE_BUDGET;
                command_at_step_entry = state.command.is_some();
            }
            self.step_begin(&env, &mut state, step, closed);
            let foreground_at_entry = state.foreground.is_some();
            let received = self
                .events_receive(&env, &mut state, step, continuing_event_phase, &mut closed)
                .await;
            self.publications_flush(&env, &mut state, step).await;
            flush_visual_batch(services, session_id, step);
            self.history_failure_apply(&env, step);
            self.storage_failure_apply(&env, &mut state, step, closed)
                .await;
            self.deliveries_advance(&env, &mut state, step, closed)
                .await;
            // Intent received at this step's entry runs its effect phase before further ready
            // events, and a run of ready events ends as soon as the inbox holds more intent. A
            // request therefore waits only for the event being applied.
            let (ready_wake, _) = self.ready_wake_poll(
                &env,
                &mut state,
                closed,
                if received { 0 } else { event_budget },
            );
            let mut broker_deferred = false;
            continuing_event_phase = ready_wake.is_some() && self.receiver.is_empty();
            if continuing_event_phase {
                event_budget = event_budget.saturating_sub(1);
            }
            if ready_wake.is_none() && state.deferred_publications.updates.is_empty() {
                self.restart_advance(&env, &mut state, step, closed).await;
                self.command_start(&env, &mut state, step, closed, command_at_step_entry)
                    .await;
                // A compaction that has just become active is recorded before anything else
                // in this step can yield, so a status read after its start sees it waiting.
                self.compaction_wait_publish(&env, &mut state, step).await;
                self.question_tools_admit(&env, &mut state, step, closed)
                    .await;
                self.checks_admit(&env, &mut state, step, closed, &mut broker_deferred)
                    .await;
                self.automatic_checks_advance(&env, &mut state, step, closed, &mut broker_deferred)
                    .await;
                self.deferred_configuration_retry(
                    &env,
                    &mut state,
                    step,
                    closed,
                    &mut broker_deferred,
                )
                .await;
                self.turns_advance(&env, &mut state, step, closed, foreground_at_entry)
                    .await;
                self.failed_parking_release(&env, &mut state, step).await;
                self.deliverables_advance(&env, &mut state, step, closed)
                    .await;
            }
            match self.step_finish_check(&env, &mut state, step, closed, &ready_wake) {
                StepGate::Proceed => {}
                StepGate::Restart => continue,
                StepGate::Exit => return,
            }
            let (wake, foreground_status) = match self
                .wake_next(&env, &mut state, step, closed, broker_deferred, ready_wake)
                .await
            {
                WakeSelection::Apply {
                    wake,
                    foreground_status,
                } => (*wake, foreground_status),
                WakeSelection::Deferred => {
                    continuing_event_phase = false;
                    continue;
                }
            };
            let command_wake = matches!(&wake, DriverWake::Command(_));
            let wake_end = self
                .wake_apply(
                    &env,
                    &mut state,
                    step,
                    &foreground_status,
                    &mut closed,
                    wake,
                )
                .await;
            // Admission, an attempt's start, and a command's end all arrive as wakes.
            self.compaction_wait_publish(&env, &mut state, step).await;
            if matches!(wake_end, WakeEnd::RestartStep) {
                continue;
            }
            if command_wake {
                services.input.changed.notify_one();
            }
            tokio::task::yield_now().await;
        }
    }

    /// Bound tool callbacks independently of caller command admission and preserve every rejected response.
    fn stage_question_tool(&mut self, request: super::question_tool::QuestionTool) {
        if self.question_tools.len() >= OWNER_QUEUE_CAPACITY {
            request.reject();
        } else {
            self.question_tools.push_back(request);
        }
    }

    /// Restore a pending delivery to the same root or steering owner that produced its event.
    fn restore_delivery(&mut self, target: &InputDeliveryTarget, run: InputDeliveryRun) {
        match target {
            InputDeliveryTarget::Foreground => self.input_delivery = Some(run),
            InputDeliveryTarget::Steering(id) => {
                self.steering.insert(id.clone(), run);
            }
        }
    }

    /// Consume input evidence, commit domain state, then notify completion observers.
    async fn finish_input(
        &mut self,
        run: InputCommandRun,
        prepared: Result<PreparedInput, super::command::CommandFailure>,
        broker: &Mutex<crate::broker::HarnessBroker>,
        messages: Option<&MessageSender>,
        context: OwnerUpdateContext<'_>,
    ) {
        let OwnerUpdateContext {
            services,
            session,
            step,
        } = context;
        if self.commands.storage_unavailable() {
            let mut command = run.command;
            self.commands.lose_observation(&mut command, session, step);
            return;
        }
        if let Err(error) = self.input_receipts.observe_acceptance(services) {
            services.execution.close();
            self.commands.uncommitted(
                run.command,
                CommandJournalError::InputFailure(Box::new(error)),
                session,
                step,
            );
            return;
        }
        let update = match &prepared {
            Ok(prepared) => apply_input(&run, prepared, services),
            Err(error) => Err(InputCommandFailure::Rejected(error.clone())),
        };
        match update {
            Ok(update) => {
                if (update.error.is_none()
                    || update.error_code == Some(crate::input::InputRejection::MissingContent))
                    && let Ok(prepared) = prepared
                {
                    for warning in prepared.warnings {
                        let _ = retain_publication(
                            forge_protocol::message::SessionEvent::new(
                                session.into(),
                                forge_protocol::contract::SessionEventName::ProviderEvent,
                                crate::exchange::notification::ProviderDiagnostic {
                                    code: None,
                                    text: &warning,
                                    data: Some(crate::exchange::notification::Severity::Warning),
                                },
                            )
                            .expect("provider diagnostic is serializable"),
                            messages,
                            services,
                            session,
                            step,
                        );
                    }
                }
                if matches!(&run.command.record.request.command,
                    super::command::Command::Input(super::command::InputCommand::Submit(input))
                        if !matches!(input.target, super::command::InputSubmissionTarget::Conversation
                            | super::command::InputSubmissionTarget::StatusDiff { .. }))
                {
                    self.question_inputs.request();
                    let _ = super::question_input::present_question_change(services);
                }
                // Explain a submission that stays in a paused queue: `operation_id` is the
                // queue control the client says it follows, `route` whether the submission
                // resumed the queue, and `state` the queue's state after the commit.
                publish_input_observation(update.clone(), messages, services, session, step);
                // The change can withdraw or supply the message an idle status predicts, so the
                // status is re-projected before the command completes.
                refresh_idle_status(
                    &mut *broker.lock().await,
                    services,
                    session,
                    step,
                    run.command.record.request.id.as_str(),
                );
                services.input.changed.notify_one();
                match self.commands.committed(&run.command.record.request.id) {
                    Ok(Some(record)) if record.completion().is_some() => {
                        self.commands.complete(run.command, record, session, step)
                    }
                    Ok(Some(_)) | Ok(None) => {
                        let super::command::Command::Input(command) =
                            &run.command.record.request.command
                        else {
                            unreachable!("input preparation only owns input commands");
                        };
                        let outcome = super::journal::input_outcome(command, &update);
                        self.commands.finish(run.command, outcome, session, step);
                    }
                    Err(error) => self.commands.uncommitted(run.command, error, session, step),
                }
            }
            Err(InputCommandFailure::Rejected(error)) => {
                self.commands.finish(run.command, Err(error), session, step)
            }
            Err(error) => {
                self.commands.uncommitted(
                    run.command,
                    CommandJournalError::InputFailure(Box::new(error)),
                    session,
                    step,
                );
            }
        }
    }

    /// Select current input and acquire its capabilities only at the owner mutation boundary.
    async fn prepare_candidate_offer(
        &mut self,
        messages: &MessageSender,
        work_pending: bool,
        checks_pending: bool,
        steering_admission: SteeringAdmission,
        broker: &Mutex<HarnessBroker>,
        context: OwnerUpdateContext<'_>,
    ) -> Result<CandidateAdmission, InputOfferError> {
        let OwnerUpdateContext {
            services,
            session,
            step,
        } = context;
        use crate::input::{InputQueuePolicy, PendingInput, select_pending_input};
        // Preserve caller command ordering before acquiring an internal delivery lane.
        if work_pending
            || matches!(steering_admission, SteeringAdmission::Closed)
            || self.receiver.is_closed()
            || self.commands.has_pending()
            || services.tasks.configuration_is_uncertain()
            || self.commands.storage_unavailable()
            || self
                .input_delivery
                .as_ref()
                .is_some_and(InputDeliveryRun::blocks_input_admission)
            || !matches!(self.execution_state, ExecutionState::Ready)
        {
            return Ok(CandidateAdmission::Waiting);
        }
        let Ok(control) = services.control.clone().try_acquire_owned() else {
            return Ok(CandidateAdmission::Waiting);
        };

        // Consume normalized observations before selecting from the current queue.
        let mut broker = broker.lock().await;
        let view = broker
            .owner_control_view()
            .map_err(InputOfferError::Queue)?;
        for event in view.events {
            if let Err(error) = retain_publication(event, Some(messages), services, session, step) {
                tracing::warn!(session, step, %error, "owner control publication failed");
            }
        }
        let ready = services
            .observer
            .input_readiness()
            .map_err(InputOfferError::Queue)?;
        let steerable = broker
            .parent_input
            .capture()
            .is_some_and(|parent| parent.is_open());
        let checks_running =
            checks_pending || ready.checks_running || view.waiting_for_deliverables;
        let policy = if checks_running || services.execution.available_permits() == 0 && steerable {
            InputQueuePolicy::AllowSteering
        } else {
            InputQueuePolicy::Ordered
        };
        let at_task_boundary =
            matches!(policy, InputQueuePolicy::Ordered) && view.selection.is_none();
        let reply_scope = if steerable
            && services.execution.available_permits() == 0
            && matches!(steering_admission, SteeringAdmission::Open)
            && services
                .observer
                .native_steer_supported()
                .map_err(InputOfferError::Queue)?
        {
            view.steering_scope.as_ref()
        } else {
            None
        };
        let snapshot = services.input.snapshot().map_err(InputOfferError::Queue)?;
        let queued = match select_pending_input(snapshot.clone(), &services.questions, policy)? {
            PendingInput::Ready(message) => Some(*message),
            PendingInput::Empty | PendingInput::Waiting => None,
            PendingInput::WaitExecution if reply_scope.is_some() => None,
            PendingInput::WaitExecution
                if services.execution.available_permits() > 0 && view.selection.is_some() =>
            {
                None
            }
            PendingInput::WaitExecution if checks_running => {
                return Ok(CandidateAdmission::Waiting);
            }
            PendingInput::WaitExecution => return Ok(CandidateAdmission::WaitExecution),
        };
        let after_steers = queued.as_ref().is_none_or(|message| {
            message.purpose.is_composer_input() && !message.is_direct_prompt()
        });
        let reply_turn_available = !checks_running && services.execution.available_permits() > 0;
        let reply = if after_steers && (reply_scope.is_some() || reply_turn_available) {
            let reply = super::question_input::pending_reply(services, reply_scope, |id| {
                self.steering.keys().any(|input| input.as_str() == id)
            })
            .map_err(InputOfferError::Queue)?;
            if reply.is_none() && reply_turn_available {
                super::question_input::pending_clarification(services)
                    .map_err(InputOfferError::Queue)?
            } else {
                reply
            }
        } else {
            None
        };
        let direct = if reply.is_some() {
            reply
        } else if at_task_boundary && after_steers {
            let continuation = super::question_input::pending_continuation(services, &snapshot)
                .map_err(InputOfferError::Queue)?;
            if continuation.is_some() {
                continuation
            } else {
                let current = services.tasks.current().map_err(InputOfferError::Queue)?;
                super::task_input::pending(services, current.as_ref(), &snapshot)?
            }
        } else {
            None
        };
        let Some(message) = direct.as_ref().or(queued.as_ref()) else {
            return Ok(CandidateAdmission::Waiting);
        };
        if !super::question_input::delivery_is_current(services, message, direct.is_some())
            .map_err(InputOfferError::Queue)?
        {
            return Ok(CandidateAdmission::Waiting);
        }
        let input = super::command::InputRevision {
            id: super::command::InputId::new(message.id.clone())
                .map_err(|error| InputOfferError::Queue(error.into()))?,
            revision: message.revision,
        };

        // Install root or captured steering admission without lending permits to the readiness observer.
        match services.execution.clone().try_acquire_owned() {
            Ok(execution) => {
                let gates = crate::input::TurnOfferGates {
                    checks_running,
                    ..ready.turn_offer_gates()
                };
                if !gates.admit(message) {
                    return Ok(CandidateAdmission::Waiting);
                }
                if message.purpose.is_composer_input()
                    && !(view.waiting_for_deliverables
                        && message.steering_kind() == Some(crate::input::SteeringInputKind::User))
                    && broker
                        .exchange_waits_for_deliverables()
                        .map_err(InputOfferError::Queue)?
                {
                    return Ok(CandidateAdmission::Waiting);
                }
                return Ok(CandidateAdmission::Foreground(InputDeliveryOffer {
                    input,
                    direct: direct.map(Box::new),
                    execution,
                    control,
                }));
            }
            Err(tokio::sync::TryAcquireError::Closed) => return Ok(CandidateAdmission::Waiting),
            Err(tokio::sync::TryAcquireError::NoPermits) => {}
        }
        if !steerable
            || !steering_input_eligible(message, services, direct.is_some(), steering_admission)?
        {
            return Ok(CandidateAdmission::WaitExecution);
        }
        let Ok(order) = self.steering_order.clone().try_acquire_owned() else {
            return Ok(CandidateAdmission::Waiting);
        };
        Ok(CandidateAdmission::Steering(SteeringDeliveryOffer {
            input,
            direct: direct.map(Box::new),
            control,
            order,
        }))
    }
}

/// Hold owner-acquired capabilities until admission installs their retained delivery pipeline.
enum CandidateAdmission {
    Foreground(InputDeliveryOffer),
    Steering(SteeringDeliveryOffer),
    Waiting,
    WaitExecution,
}

/// Distinguish lost internal observation from a normalized provider fact's commit failure.
#[derive(Debug, thiserror::Error)]
pub(crate) enum ProviderObservationError {
    /// The owner closed before intake accepted this internal readiness notification.
    #[error("exchange owner closed before provider observation intake")]
    OwnerClosed,
    /// Work remains owned even though this forwarder lost its result notification.
    #[error("provider observation completion was not observed")]
    ObservationLost,
    /// An existing broker reducer could not commit the accepted observation prefix.
    #[error("provider observations could not be committed")]
    Commit(#[source] crate::error::HarnessError),
}

impl From<ProviderObservationError> for crate::error::HarnessError {
    fn from(error: ProviderObservationError) -> Self {
        Self::External(Box::new(error))
    }
}

impl ProviderObservationError {
    /// Get whether no owner remains to receive a final shutdown notification.
    pub(crate) fn owner_closed(&self) -> bool {
        matches!(self, Self::OwnerClosed)
    }
}

/// Retry only when native execution blocked configuration before any mutation.
fn configuration_waits_for_execution(error: &crate::provider::ProviderError) -> bool {
    match error.outcome() {
        crate::provider::ProviderError::Failure { failure, .. } => {
            failure.operation() == forge_provider_api::ProviderOperation::ThreadConfigure
                && failure.kind() == forge_provider_api::ProviderFailureKind::ExecutionActive
                && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged
        }
        crate::provider::ProviderError::PreparationFailed(source) => {
            configuration_waits_for_execution(source)
        }
        crate::provider::ProviderError::Combined { primary, secondary } => {
            configuration_waits_for_execution(primary)
                && secondary
                    .iter()
                    .all(crate::broker::ConfigurationReconcileJob::unchanged_failure)
        }
        _ => false,
    }
}

enum InputDeliveryTarget {
    Foreground,
    Steering(super::command::InputId),
}

/// Observe one steering stage without consuming any ready sibling's join handle.
async fn next_steering(
    runs: &mut HashMap<super::command::InputId, InputDeliveryRun>,
    foreground: TurnStatus,
) -> (super::command::InputId, InputDeliveryEvent) {
    let mut waiting = futures_util::stream::FuturesUnordered::new();
    for (id, run) in runs {
        let id = id.clone();
        let foreground = foreground.clone();
        waiting.push(async move { (id, run.next(foreground).await) });
    }
    match waiting.next().await {
        Some(observed) => observed,
        None => std::future::pending().await,
    }
}

type InternalCompletion = Option<
    Result<(uuid::Uuid, Result<(), super::publication::PublicationError>), tokio::task::JoinError>,
>;

#[allow(
    clippy::large_enum_variant,
    reason = "Each driver step consumes a single wake directly from the select loop without allocating another envelope."
)]
enum DriverWake {
    PublicationStoreRetry,
    /// A write-behind save failed in this state root; the next step checks this session.
    HistoryWriteFailed,
    QuestionTool,
    PublicationRetry,
    ObservationRecovery(super::observation_recovery::RecoveryEvent),
    ToolCheckUpdate(std::io::Result<Option<crate::broker::publication::SessionUpdate>>),
    ShutdownRetry,
    Shutdown(super::shutdown::ShutdownEvent),
    AutomaticCheck(Option<Result<crate::broker::OwnedCheckResult>>),
    AutomaticUpdate(std::io::Result<Option<crate::broker::publication::SessionUpdate>>),
    AutomaticRepair(Result<ForegroundResult>),
    CheckEvent(Option<crate::checks::owner::CheckOwnerEvent>),
    CheckCollected(Option<crate::checks::owner::CheckOwnerCompletion>),
    QuestionWait,
    BrokerAvailable,
    CheckGroupReady,
    QuestionInput,
    Publication,
    InputDelivery(InputDeliveryTarget, InputDeliveryEvent),
    InputCollected(Option<Result<CollectedInput, tokio::task::JoinError>>),
    InputReceipt(InputReceiptWake),
    Event(Box<Option<OwnerEvent>>),
    Foreground(ForegroundInput),
    InternalCompleted(InternalCompletion),
    Dispatched(
        (
            uuid::Uuid,
            Result<
                forge_provider_api::submission::DispatchConfirmation,
                forge_provider_api::submission::DispatchObservationLost,
            >,
        ),
    ),
    Command(CommandEvent),
    StopFinished(Option<Result<CollectedCancellation, tokio::task::JoinError>>),
    RollbackCollected(Option<Result<(CommandId, RollbackRecovery), tokio::task::JoinError>>),
    FailedForeground(Option<Result<FailedForeground, tokio::task::JoinError>>),
}

/// Own the automatic-check stream through producer completion and final draining.
enum AutomaticPublication {
    Open {
        sink: crate::broker::publication::SessionUpdateSink,
        stream: crate::broker::publication::SessionUpdateStream,
    },
    Draining(crate::broker::publication::SessionUpdateStream),
}

impl AutomaticPublication {
    /// Get the receiver retained until its producer has closed and all output is consumed.
    fn stream(&mut self) -> &mut crate::broker::publication::SessionUpdateStream {
        match self {
            Self::Open { stream, .. } | Self::Draining(stream) => stream,
        }
    }

    /// Get a sender only while the check lifecycle can still request repair work.
    fn sink(&self) -> Option<&crate::broker::publication::SessionUpdateSink> {
        match self {
            Self::Open { sink, .. } => Some(sink),
            Self::Draining(_) => None,
        }
    }

    /// Release the producer while retaining its pending output for collection.
    fn close(self) -> Self {
        match self {
            Self::Open { stream, .. } | Self::Draining(stream) => Self::Draining(stream),
        }
    }
}

/// Retain actual input cleanup work until its owner has applied collection evidence.
struct CollectedInput {
    work: RetainedInput,
    phase: InputCleanupPhase,
}
enum InputCleanupPhase {
    Native(Result<(), crate::provider::ProviderError>),
    HostDrained {
        collection: Result<(), TransitionFailure>,
        host: crate::error::Result<()>,
    },
}

/// Identify one internal readiness request independently of caller commands and selected input.
pub(super) struct InputReadinessId(pub(super) uuid::Uuid);

/// Keep fixture capability injection off the production readiness path.
pub(super) enum InputOfferReply {
    Ready {
        id: InputReadinessId,
        reply: oneshot::Sender<Result<InputReadiness, InputOfferError>>,
    },
    #[cfg(test)]
    Offered(oneshot::Sender<Result<bool, InputOfferError>>),
}

/// Validate steering without allowing task execution preparation to be skipped.
fn steering_input_eligible(
    message: &crate::input::InputMessage,
    services: &OwnerServices,
    outbox_reply: bool,
    admission: SteeringAdmission,
) -> Result<bool, InputOfferError> {
    use crate::input::{InputDelivery, InputPurpose};
    if matches!(admission, SteeringAdmission::Closed)
        || message.steering_kind().is_none()
        || message.delivery() != InputDelivery::Queued
        || message.reservation().is_some()
    {
        return Ok(false);
    }
    Ok(match &message.purpose {
        InputPurpose::User => true,
        InputPurpose::CheckResult { .. } => services
            .observer
            .native_steer_supported()
            .map_err(InputOfferError::Queue)?,
        InputPurpose::Question { task_id, .. } => {
            let task = services.tasks.current().map_err(InputOfferError::Queue)?;
            outbox_reply && task_id.is_none()
                || task.as_ref().map(|task| task.id.as_str()) == task_id.as_deref()
        }
        _ => false,
    })
}

/// Notify a readiness observer without transferring any admitted delivery ownership.
fn notify_input_readiness(
    id: InputReadinessId,
    reply: oneshot::Sender<Result<InputReadiness, InputOfferError>>,
    outcome: Result<InputReadiness, InputOfferError>,
    session: &str,
    input: Option<&super::command::InputRevision>,
    step: u64,
) {
    let disposition = outcome.as_ref().ok().map(|outcome| match outcome {
        InputReadiness::Started => "started",
        InputReadiness::WaitExecution => "wait_execution",
        InputReadiness::Waiting => "waiting",
    });
    let code = outcome.as_ref().err().map(InputOfferError::code);
    let observed = reply.send(outcome).is_ok();
    tracing::debug!(session, step, readiness_id = %id.0, revision = ?input.map(|input| input.revision), ?disposition, ?code, observed, "input readiness resolved");
}

/// Notify readiness completion independently of whether its retained delivery still has a waiter.
fn notify_input_offer(
    reply: InputOfferReply,
    outcome: Result<bool, InputOfferError>,
    session: &str,
    input: &super::command::InputRevision,
    step: u64,
) {
    match reply {
        InputOfferReply::Ready { id, reply } => {
            notify_input_readiness(
                id,
                reply,
                outcome.map(|started| {
                    if started {
                        InputReadiness::Started
                    } else {
                        InputReadiness::Waiting
                    }
                }),
                session,
                Some(input),
                step,
            );
        }
        #[cfg(test)]
        InputOfferReply::Offered(reply) => {
            let _ = reply.send(outcome);
        }
    }
}

/// Publish task state without turning a lost notification into a failed task mutation or native effect.
async fn publish_task_state(env: &DriverEnv, command: &CommandId, step: u64) {
    if let Err(error) = publish_session_snapshot(env).await {
        tracing::warn!(step, command = command.as_str(), %error, "task state publication failed");
    }
}

/// Publish task state that native input acceptance committed outside any caller command.
async fn publish_task_snapshot(env: &DriverEnv, step: u64) {
    if let Err(error) = publish_session_snapshot(env).await {
        tracing::warn!(step, %error, "task snapshot publication failed");
    }
}

/// Publish the committed session snapshot with any timeline presentation patch it implies.
async fn publish_session_snapshot(env: &DriverEnv) -> Result<()> {
    let services = &env.services;
    let session = &env.session_id;
    let (snapshot, patch) = {
        let broker = env.broker.lock().await;
        let snapshot = services.observer.publish_resident(&broker)?;
        let checks = services.checks.snapshot()?.status;
        let patch = services
            .presentation
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected(
                    "session presentation lock poisoned".to_owned(),
                )
            })?
            .publish_resident_tasks(
                &services.observer.admission,
                snapshot.status.clone(),
                checks,
                snapshot.status_thoughts,
            )?;
        (snapshot, patch)
    };
    let mut events = vec![
        forge_protocol::message::SessionEvent::new(
            session.clone(),
            forge_protocol::contract::SessionEventName::SessionChanged,
            crate::exchange::notification::Notification::Session {
                snapshot: &snapshot,
            },
        )
        .expect("session notification is serializable"),
    ];
    if !patch.is_empty() {
        events.push(forge_protocol::message::SessionEvent::new(
            session.clone(),
            forge_protocol::contract::SessionEventName::DocumentChanged,
            patch.notification(),
        )?);
    }
    services.publications.publish_batch(events)?;
    Ok(())
}

/// Publish committed internal input events without inventing a caller command identity.
fn publish_input_events(
    events: Vec<forge_protocol::message::SessionEvent>,
    _messages: Option<&MessageSender>,
    services: &OwnerServices,
    session: &str,
    input: &super::command::InputRevision,
    step: u64,
) {
    if let Err(error) = services.publications.publish_batch(events) {
        tracing::warn!(session, step, revision = input.revision, %error, "input publication failed");
    }
}

/// Publish owner-committed receipt progress independently of the producer's response waiter.
fn publish_input_observation(
    update: crate::input::InputUpdate,
    messages: Option<&MessageSender>,
    services: &OwnerServices,
    session: &str,
    step: u64,
) {
    let published = (|| -> Result<()> {
        retain_publication(
            forge_protocol::message::SessionEvent::new(
                session.into(),
                forge_protocol::contract::SessionEventName::InputChanged,
                update,
            )?,
            messages,
            services,
            session,
            step,
        )?;
        Ok(())
    })();
    if let Err(error) = published {
        tracing::warn!(session, step, %error, "input receipt publication failed");
    }
}

/// Re-project an idle status after a committed input change and publish what changed.
///
/// Between turns the status predicts the next queued turn as already `Working`. A change that
/// settles or withdraws that message without an exchange event, such as an input command or a
/// turn that failed before it started, leaves the prediction standing unless the status is
/// projected again.
pub(super) fn refresh_idle_status(
    broker: &mut HarnessBroker,
    services: &OwnerServices,
    session: &str,
    step: u64,
    source: &str,
) {
    let published = broker.owner_refresh_idle_status().and_then(|events| {
        if !events.is_empty() {
            services.publications.publish_batch(events)?;
        }
        Ok(())
    });
    if let Err(error) = published {
        tracing::warn!(session, step, source, %error, "idle status publication failed");
    }
}

/// Record owner activity for snapshots and notify the attached view.
fn publish_activity(
    phase: super::ActivityPhase,
    foreground_id: Option<uuid::Uuid>,
    reason: Option<String>,
    context: OwnerUpdateContext<'_>,
) {
    let OwnerUpdateContext {
        services,
        session,
        ..
    } = context;
    let previous = services
        .observer
        .activity
        .read()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .clone();
    let Some(activity) = previous.changed(phase, foreground_id, reason) else {
        return;
    };
    let event = forge_protocol::message::SessionEvent::new(
        session.into(),
        forge_protocol::contract::SessionEventName::ActivityChanged,
        crate::exchange::notification::Notification::Activity {
            runtime_epoch: services.observer.runtime_epoch(),
            activity: &activity,
        },
    )
    .expect("session notification is serializable");
    *services
        .observer
        .activity
        .write()
        .unwrap_or_else(std::sync::PoisonError::into_inner) = activity;
    services.publications.publish_observation(event);
}

/// Retain late cleanup facts and resources independently of the completed caller wait.
struct CollectedCancellation {
    command_id: CommandId,
    retained: RetainedTransition,
    phase: CancellationCleanupPhase,
}

/// Separate native collection from joining host work unblocked by the owner's cancellation signal.
enum CancellationCleanupPhase {
    Native(Result<(), crate::provider::ProviderError>),
    HostDrained {
        collection: Result<(), TransitionFailure>,
        host: crate::error::Result<()>,
    },
}

/// Materialize a due document batch before the next delivery opportunity.
fn flush_visual_batch(services: &OwnerServices, session: &str, step: u64) {
    if !services
        .publications
        .document_deadline()
        .is_some_and(|deadline| deadline <= tokio::time::Instant::now())
    {
        return;
    }
    let result = services
        .presentation
        .lock()
        .map_err(|_| {
            crate::error::HarnessError::Rejected("session presentation lock poisoned".to_owned())
        })
        .and_then(|mut presentation| {
            services
                .publications
                .flush_document(&mut presentation, false)
        });
    if let Err(error) = result {
        tracing::warn!(session, step, %error, "document flush failed");
    }
}

/// Publish committed control observations without retaining the mutable broker guard.
fn publish_control<'a>(
    mut events: Vec<forge_protocol::message::SessionEvent>,
    input: impl IntoIterator<Item = &'a crate::input::InputUpdate>,
    context: OwnerUpdateContext<'_>,
    command: &CommandId,
) {
    let OwnerUpdateContext {
        services,
        session,
        step,
    } = context;
    let published = (|| -> Result<()> {
        for input in input {
            events.push(forge_protocol::message::SessionEvent::new(
                session.into(),
                forge_protocol::contract::SessionEventName::InputChanged,
                input,
            )?);
        }
        services.publications.publish_batch(events)?;
        Ok(())
    })();
    if let Err(error) = published {
        tracing::warn!(session, step, command = command.as_str(), %error, "control publication failed");
    }
}

struct FailedForeground {
    recovery: Recovery,
    runtime: Option<ActiveTurn>,
    original: crate::error::HarnessError,
    cleanup: Result<(), crate::provider::ProviderError>,
    catalog: Option<Box<crate::provider::ProviderCatalogRequest>>,
    unpublished: Vec<crate::broker::publication::SessionUpdate>,
    stop: Option<StopCollection>,
    /// Why a Stop's native interrupt did not settle, worded for the user.
    stop_failure: Option<(RestartCause, String)>,
    stopped_settlement: Option<Arc<crate::provider::session_execution::SettlementCell>>,
}

/// Retain committed update payloads until publication storage accepts their ordered prefix.
#[derive(Default)]
struct DeferredPublications {
    updates: VecDeque<DeferredUpdate>,
    retry_at: Option<tokio::time::Instant>,
}

/// Preserve the original publication identity together with its deterministic encoded source.
struct DeferredUpdate {
    id: String,
    update: crate::broker::publication::SessionUpdate,
    metadata_applied: bool,
}

/// Apply committed metadata and retain failed publication work instead of discarding its payload.
async fn publish_updates(
    deferred: &mut DeferredPublications,
    commands: &mut CommandQueue,
    updates: Vec<crate::broker::publication::SessionUpdate>,
    messages: Option<&MessageSender>,
    context: OwnerUpdateContext<'_>,
) {
    let OwnerUpdateContext {
        services,
        session,
        step,
    } = context;
    deferred
        .updates
        .extend(updates.into_iter().map(|update| DeferredUpdate {
            id: uuid::Uuid::new_v4().to_string(),
            update,
            metadata_applied: false,
        }));
    if deferred
        .retry_at
        .is_some_and(|deadline| tokio::time::Instant::now() < deadline)
    {
        return;
    }
    deferred.retry_at = None;
    for _ in 0..OWNER_INTAKE_BUDGET {
        let Some(DeferredUpdate {
            id,
            update,
            metadata_applied,
        }) = deferred.updates.front_mut()
        else {
            break;
        };
        if !*metadata_applied {
            if update.wakes_input() {
                services.input.changed.notify_one();
            }
            if let crate::broker::publication::SessionUpdate::Configuration { catalog, .. } =
                &*update
            {
                services
                    .resource_revision
                    .fetch_add(1, std::sync::atomic::Ordering::AcqRel);
                *services.catalog.write().await = catalog.as_ref().clone();
            }
            *metadata_applied = true;
        }
        if update.is_observation() {
            match crate::broker::publication::encode_session_event(session, update) {
                Ok(event) => services.publications.publish_observation(event),
                Err(error) => {
                    tracing::warn!(session, step, %error, "session observation encoding failed");
                }
            }
            deferred.updates.pop_front();
            continue;
        }
        let publication = (|| {
            let event = crate::broker::publication::encode_session_event(session, update)?;
            services.publications.publish_once(
                super::publication::PublicationOrigin::OwnerUpdate(id.clone()),
                event,
                messages,
            )?;
            // A document wake has no sequence and no retained row to report.
            Ok::<(), crate::error::HarnessError>(())
        })();
        if publication.is_err() {
            commands.retention_failed(session, step);
            services.execution.close();
            deferred.retry_at =
                Some(tokio::time::Instant::now() + std::time::Duration::from_millis(250));
            return;
        }
        deferred.updates.pop_front();
    }
    if !deferred.updates.is_empty() {
        deferred.retry_at = Some(tokio::time::Instant::now());
    }
}

/// Retain committed notification content before observing transient outbound admission.
fn retain_publication(
    event: forge_protocol::message::SessionEvent,
    messages: Option<&MessageSender>,
    services: &OwnerServices,
    session: &str,
    step: u64,
) -> Result<(), super::publication::PublicationError> {
    let Some(publication) = services.publications.publish(event, messages)? else {
        return Ok(());
    };
    tracing::debug!(session, step, sequence = publication.sequence().get(), state = ?publication.state(), event = %publication.event().event, "retained publication");
    Ok(())
}

/// Bound how long an explicit Stop waits for the provider to answer its native interrupt.
///
/// The Stop is already committed and visible when the interrupt is sent, so this deadline only
/// bounds how long the next prompt can wait for a provider that ignores its interrupt. The
/// deadline begins when the adapter is called. An unanswered interrupt is reported as
/// `stop_interrupt_timeout` before the failed binding is retired.
const STOP_INTERRUPT_DEADLINE: std::time::Duration = std::time::Duration::from_secs(20);

/// Wait this long for the interrupt before warning the user that it is still outstanding.
const STOP_INTERRUPT_WARNING: std::time::Duration = std::time::Duration::from_secs(5);

/// Bound provider termination after an unsuccessful interrupt.
///
/// Termination ends processes through the operating system and normally finishes in well under
/// a second. A termination that outlives this deadline is reported as a failed stop cleanup, so
/// the restart behind it and every prompt behind that restart get an answer.
const STOP_TERMINATION_DEADLINE: std::time::Duration = std::time::Duration::from_secs(30);

/// Record how an explicit Stop ended the provider work it stopped.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum StopCollection {
    /// Collection completed without forcibly terminating the binding.
    Collected,
    /// The provider processes were terminated, so the provider restarts before the next turn.
    Terminated,
}

/// Select native work to perform while retiring a foreground runtime.
enum ForegroundRetirement {
    /// The broker already collected native work and settled the failed invocation.
    Settled(Recovery),
    Interrupt,
    /// Collect an explicit Stop that the owner already committed.
    Stop {
        background_interrupt: Option<Box<crate::provider::InvocationScope>>,
        engine: Result<Option<Arc<crate::provider::session_execution::SessionExecution>>, crate::provider::ProviderError>,
        provider: Arc<crate::provider::Provider>,
        settlement: Option<Arc<crate::provider::session_execution::SettlementCell>>,
        services: Box<OwnerServices>,
    },
}

type StopEngine = Arc<crate::provider::session_execution::SessionExecution>;
type StopInvocation = (
    StopEngine,
    Result<Option<crate::provider::InvocationScope>, crate::provider::ProviderError>,
);

/// Own the exchange to release and the invocation eligible for native interruption.
struct StopTarget {
    engine: StopEngine,
    scope: crate::provider::InvocationScope,
    background: Option<Box<crate::provider::InvocationScope>>,
}

impl StopTarget {
    fn resolve(
        engine: Result<Option<StopEngine>, crate::provider::ProviderError>,
        invocation: Option<StopInvocation>,
        background: Option<Box<crate::provider::InvocationScope>>,
    ) -> Result<Option<Self>, crate::provider::ProviderError> {
        let engine = engine?;
        let scope = if let Some((expected, scope)) = invocation {
            if !engine.as_ref().is_some_and(|engine| Arc::ptr_eq(engine, &expected)) {
                return Err(stop_scope_unavailable("Stop's foreground owner changed"));
            }
            scope?
        } else {
            None
        };
        let Some(scope) = scope.or_else(|| background.as_deref().cloned()) else {
            return Ok(None);
        };
        let engine = engine.ok_or_else(|| stop_scope_unavailable("Stop's binding is absent"))?;
        Ok(Some(Self { engine, scope, background }))
    }

    async fn collect(
        &self,
        provider: &crate::provider::Provider,
        progress: tokio::sync::watch::Sender<crate::provider::NativeInterrupt>,
    ) -> Result<(), crate::provider::ProviderError> {
        if let Some(scope) = &self.background {
            return provider.collect_invocation((**scope).clone(), progress).await.map(drop);
        }
        self.engine
            .collect_exchange(
                self.scope.clone(),
                forge_provider_api::operations::InterruptInput::Retain,
                Some(progress),
            )
            .await
            .map(drop)
    }

    fn can_terminate(
        &self,
        scope: &crate::provider::InvocationScope,
    ) -> Result<bool, crate::provider::ProviderError> {
        if let Some(expected) = &self.background {
            return Ok(expected.as_ref() == scope && scope.owner() == self.scope.owner());
        }
        Ok(scope.owner() == self.scope.owner()
            && scope.exchange_id == self.scope.exchange_id
            && self.engine.active_invocation_scope()?.is_none_or(|active| active == *scope))
    }
}

/// Retain the exact failed adapter call and its already published explanation.
struct StopInterruptFailure {
    scope: crate::provider::InvocationScope,
    cause: RestartCause,
    message: String,
}

/// Collect external work without mutating lifecycle state or notifying its waiter.
async fn collect_failed_foreground(
    mut runtime: Option<ActiveTurn>,
    original: crate::error::HarnessError,
    retirement: ForegroundRetirement,
    permissions: Arc<crate::provider::approval::PermissionCoordinator>,
    session: String,
) -> FailedForeground {
    if let Some(runtime) = runtime.as_mut() {
        runtime.transaction.fail_live_host_observer();
        runtime.release_steering();
        runtime.reject_pending_live_effects();
        runtime.staged_effects.retain(|job| {
            job.disposition() == crate::broker::ForegroundEffectDisposition::Settlement
        });
        runtime.run_effects(ForegroundEffectGate::CollectionOnly);
    }
    let owner = crate::provider::ThreadOwner::root(&session);
    let mut stop = None;
    let mut stop_failure = None;
    let (mut recovery, stopped_settlement) = match &retirement {
        ForegroundRetirement::Settled(recovery) => (*recovery, None),
        ForegroundRetirement::Interrupt => (Recovery::unsettled(&original), None),
        ForegroundRetirement::Stop { settlement, .. } => (Recovery::Interrupt, settlement.clone()),
    };
    let approvals = std::panic::AssertUnwindSafe(async {
        permissions
            .cancel_owner(&owner, None)
            .await
            .map_err(|error| {
                crate::provider::lifecycle_error::classify(
                    forge_provider_api::ProviderOperation::TurnStart,
                    error,
                )
            })
    })
    .catch_unwind();
    let invocation = runtime
        .as_ref()
        .and_then(|runtime| match &runtime.transaction {
            TurnTransaction::Running { transaction, .. }
            | TurnTransaction::Finalizing { transaction, .. } => Some((
                transaction.engine.clone(),
                runtime.transaction.invocation_scope(),
            )),
            _ => None,
        });
    let native = std::panic::AssertUnwindSafe(async {
        match retirement {
            ForegroundRetirement::Settled(_) => Ok(()),
            ForegroundRetirement::Stop {
                background_interrupt,
                engine,
                provider,
                services,
                ..
            } => {
                stop = Some(StopCollection::Collected);
                let target = match StopTarget::resolve(engine, invocation, background_interrupt) {
                    Ok(Some(target)) => target,
                    Ok(None) => return Ok(()),
                    Err(error) => {
                        recovery = Recovery::Replace(RestartCause::BindingInvalidated);
                        publish_stop_interrupt(&services, "stop_scope_unavailable", &format!(
                            "Forge could not establish which invocation to stop. {error:#}"
                        ), Some(crate::exchange::notification::Severity::Error));
                        return Err(error);
                    }
                };
                let release = match target.engine.abandon_exchange(target.scope.exchange_id.clone()).await {
                    Ok(release) => release,
                    Err(error) => {
                        recovery = Recovery::BlockHost;
                        return Err(error);
                    }
                };
                let (progress, observer) = tokio::sync::watch::channel(Default::default());
                let evidence = observer.clone();
                let collection = target.collect(&provider, progress);
                let observe = observe_stop_interrupt(&services, observer);
                tokio::pin!(collection, observe);
                let (failure, collected) = tokio::select! {
                    failure = &mut observe => (failure, None),
                    collected = &mut collection => (
                        answered_interrupt_failure(&services, evidence.borrow().clone()),
                        Some(collected),
                    ),
                };
                if let Some(failure) = failure {
                    recovery = Recovery::Replace(failure.cause);
                    stop_failure = Some((failure.cause, failure.message));
                    if failure.cause == RestartCause::BindingInvalidated
                        || !target.can_terminate(&failure.scope)?
                    {
                        return Ok(());
                    }
                    let Ok(_generation) = services.provider_lane.try_read() else {
                        return Ok(());
                    };
                    if !Arc::ptr_eq(&services.provider.read().unwrap_or_else(std::sync::PoisonError::into_inner), &provider) {
                        return Ok(());
                    }
                    stop = Some(StopCollection::Terminated);
                    return terminate_stopped_binding(&provider, &target).await;
                }
                let result = match collected {
                    Some(result) => result,
                    None => collection.await,
                };
                if let Err(error) = result {
                    let interrupt_answered = matches!(
                        &*evidence.borrow(),
                        crate::provider::NativeInterrupt::Answered { result: Ok(()), .. }
                    );
                    recovery = if interrupt_answered {
                        Recovery::BlockHost
                    } else {
                        Recovery::Replace(RestartCause::BindingInvalidated)
                    };
                    return Err(error);
                }
                if let Err(error) = release.released().await {
                    recovery = Recovery::Replace(RestartCause::ObservationLost);
                    return Err(error);
                }
                Ok(())
            }
            ForegroundRetirement::Interrupt => {
                if let Some((engine, scope)) = invocation
                    && let Some(scope) = scope?
                {
                    engine.cancel_exchange(scope).await?;
                }
                Ok(())
            }
        }
    })
    .catch_unwind();
    let (approvals, native) = tokio::join!(approvals, native);
    let approvals = approvals.unwrap_or(Err(crate::provider::ProviderError::MutationUnconfirmed));
    if approvals.is_err() && stop.is_some() && recovery != Recovery::Block {
        recovery = Recovery::BlockHost;
    }
    let native = native.unwrap_or(Err(crate::provider::ProviderError::MutationUnconfirmed));
    let mut errors = native.err().into_iter().chain(approvals.err()).collect::<Vec<_>>();
    let mut catalog = None;
    let mut unpublished = Vec::new();
    if let Some(runtime) = runtime.as_mut() {
        let mut host_errors = Vec::new();
        collect_failed_jobs(runtime, &mut catalog, &mut unpublished, &mut host_errors).await;
        while let Some(publication) = runtime.publications.pop_front() {
            runtime.launch_publication(publication);
            collect_failed_jobs(runtime, &mut catalog, &mut unpublished, &mut host_errors).await;
        }
        // A steering job that finished during collection can return its input to this turn.
        runtime.release_steering();
        if !host_errors.is_empty() && stop.is_some() && recovery != Recovery::Block {
            recovery = Recovery::BlockHost;
        }
        errors.extend(host_errors.into_iter().map(|error| {
            crate::provider::lifecycle_error::classify(
                forge_provider_api::ProviderOperation::TurnStart,
                error,
            )
        }));
    }
    FailedForeground {
        recovery,
        runtime,
        original,
        cleanup: combine_cleanup_errors(errors),
        catalog,
        unpublished,
        stop,
        stop_failure,
        stopped_settlement,
    }
}

fn combine_cleanup_errors(
    errors: Vec<crate::provider::ProviderError>,
) -> Result<(), crate::provider::ProviderError> {
    let mut errors = errors.into_iter();
    let Some(primary) = errors.next() else {
        return Ok(());
    };
    let secondary: Vec<_> = errors.collect();
    if secondary.is_empty() {
        return Err(primary);
    }
    Err(crate::provider::ProviderError::Combined { primary: Box::new(primary), secondary })
}

fn stop_scope_unavailable(reason: &'static str) -> crate::provider::ProviderError {
    crate::provider::ProviderError::Observation(
        forge_provider_api::ObservationFailure::ownership_conflict().with_cause(
            reason,
            std::io::Error::other(reason),
        ),
    )
}

/// Report only time spent awaiting the adapter. Keep watching host collection separately.
async fn observe_stop_interrupt(
    services: &OwnerServices,
    mut observer: tokio::sync::watch::Receiver<crate::provider::NativeInterrupt>,
) -> Option<StopInterruptFailure> {
    use crate::provider::NativeInterrupt;
    let mut warning_sent = false;
    loop {
        let interrupt = observer.borrow_and_update().clone();
        let (scope, started_at) = match interrupt {
            NativeInterrupt::NotStarted => {
                observer.changed().await.ok()?;
                continue;
            }
            answered @ NativeInterrupt::Answered { .. } => {
                return answered_interrupt_failure(services, answered);
            }
            NativeInterrupt::Pending { scope, started_at } => (scope, started_at),
        };
        let delay = if warning_sent { STOP_INTERRUPT_DEADLINE } else { STOP_INTERRUPT_WARNING };
        tokio::select! {
            biased;
            changed = observer.changed() => changed.ok()?,
            () = tokio::time::sleep_until(started_at + delay) => {
                if warning_sent {
                    let message = format!(
                        "Interrupt timeout: the provider did not answer Stop within {} seconds. Forge restarts the provider. A command the stopped turn started may still be running.",
                        STOP_INTERRUPT_DEADLINE.as_secs(),
                    );
                    return Some(report_interrupt_failure(services, scope, RestartCause::InterruptTimeout, message));
                }
                publish_stop_interrupt(services, "stop_interrupt_slow", &format!(
                    "The provider has not answered the interrupt after {} seconds. Forge keeps waiting for up to {} seconds.",
                    STOP_INTERRUPT_WARNING.as_secs(),
                    STOP_INTERRUPT_DEADLINE.as_secs(),
                ), None);
                warning_sent = true;
            }
        }
    }
}

fn answered_interrupt_failure(
    services: &OwnerServices,
    interrupt: crate::provider::NativeInterrupt,
) -> Option<StopInterruptFailure> {
    let crate::provider::NativeInterrupt::Answered { scope, result: Err(error) } = interrupt else {
        return None;
    };
    let cause = if crate::provider::interrupt_ownership_failure(&error) {
        RestartCause::BindingInvalidated
    } else {
        RestartCause::InterruptFailed
    };
    let message = format!(
        "The provider failed to interrupt the turn. {error:#}. Forge restarts the provider. A command the stopped turn started may still be running."
    );
    Some(report_interrupt_failure(services, scope, cause, message))
}

fn report_interrupt_failure(
    services: &OwnerServices,
    scope: crate::provider::InvocationScope,
    cause: RestartCause,
    message: String,
) -> StopInterruptFailure {
    let code = if cause == RestartCause::BindingInvalidated {
        "stop_scope_unavailable"
    } else {
        cause.code()
    };
    tracing::warn!(session_id = %scope.owner().session_id(), ?scope, cause = code, "native interruption unconfirmed");
    publish_stop_interrupt(services, code, &message, Some(crate::exchange::notification::Severity::Error));
    StopInterruptFailure { scope, cause, message }
}

async fn terminate_stopped_binding(
    provider: &crate::provider::Provider,
    target: &StopTarget,
) -> Result<(), crate::provider::ProviderError> {
    tokio::time::timeout(
        STOP_TERMINATION_DEADLINE,
        OwnerServices::terminate_binding(
            provider,
            &target.scope.owner(),
            Some(&target.engine),
            "stop_interrupt_unconfirmed",
        ),
    )
    .await
    .map_err(|_| crate::provider::ProviderError::failure(
        forge_provider_api::ProviderOperation::ThreadClose,
        forge_provider_api::ProviderFailureKind::Timeout,
    ))?
}

/// Retain an interrupt diagnostic before issuing any binding termination.
pub(super) fn publish_stop_interrupt(
    services: &OwnerServices,
    code: &'static str,
    message: &str,
    severity: Option<crate::exchange::notification::Severity>,
) {
    let session = services.observer.session_id();
    let event = forge_protocol::message::SessionEvent::new(
        session.to_owned(),
        forge_protocol::contract::SessionEventName::ProviderEvent,
        crate::exchange::notification::ProviderDiagnostic { code: Some(code), text: message, data: severity },
    )
    .expect("provider diagnostic is serializable");
    if let Err(error) = services.publications.publish(event, None) {
        tracing::warn!(session, code, %error, "could not publish Stop diagnostic");
    }
}

/// Drain committed output while joining failed jobs so publication flushes cannot deadlock collection.
async fn collect_failed_jobs(
    runtime: &mut ActiveTurn,
    catalog: &mut Option<Box<crate::provider::ProviderCatalogRequest>>,
    unpublished: &mut Vec<crate::broker::publication::SessionUpdate>,
    errors: &mut Vec<crate::error::HarnessError>,
) {
    while !runtime.jobs.is_empty() || !runtime.publication_job.is_empty() {
        tokio::select! {
            result = runtime.jobs.join_next(), if !runtime.jobs.is_empty() => {
                retain_failed_job(runtime, result, errors);
            }
            result = runtime.publication_job.join_next(), if !runtime.publication_job.is_empty() => {
                retain_failed_job(runtime, result, errors);
            }
            update = async {
                match runtime.updates.as_mut() {
                    Some(updates) => updates.recv().await,
                    None => std::future::pending().await,
                }
            } => match update {
                Ok(Some(update)) => forward_failed_update(update, catalog, unpublished),
                Ok(None) | Err(_) => runtime.updates = None,
            }
        }
    }
    while let Some(updates) = runtime.updates.as_mut() {
        let update = updates.try_recv();
        match update {
            Ok(update) => forward_failed_update(update, catalog, unpublished),
            Err(_) => break,
        }
    }
}

fn retain_failed_job(
    runtime: &mut ActiveTurn,
    result: Option<std::result::Result<Result<ForegroundSignal>, tokio::task::JoinError>>,
    errors: &mut Vec<crate::error::HarnessError>,
) {
    match result {
        Some(Ok(Ok(signal))) => runtime.uncommitted_signals.push(signal),
        Some(Ok(Err(error))) => errors.push(error),
        Some(Err(error)) => errors.push(crate::error::HarnessError::Rejected(format!(
            "Stopped foreground worker lost its completion result: {error}"
        ))),
        None => {}
    }
}

/// Forward only committed update facts; return changed catalog evidence for the mutation owner.
fn forward_failed_update(
    update: crate::broker::publication::SessionUpdate,
    catalog: &mut Option<Box<crate::provider::ProviderCatalogRequest>>,
    unpublished: &mut Vec<crate::broker::publication::SessionUpdate>,
) {
    if let crate::broker::publication::SessionUpdate::Configuration { catalog: next, .. } = &update
    {
        *catalog = Some(next.clone());
    }
    unpublished.push(update);
}

/// Keep terminal result observation independent of who owns native work and committed output.
enum ForegroundCompletion {
    /// Notify a compatibility caller; its result publications retain their existing transport path.
    Caller(oneshot::Sender<Result<ForegroundResult>>),
    /// Retain terminal events for owner-admitted work without requiring an external forwarder.
    Retained {
        publications: Arc<super::publication::SessionPublications>,
        messages: Option<MessageSender>,
    },
    /// Preserve collected runtime resources after their one terminal notification has completed.
    Notified,
}

struct QueuedTurn {
    id: uuid::Uuid,
    transaction: TurnTransaction,
    messages: Option<MessageSender>,
    initial: Option<ForegroundJob>,
    completion: ForegroundCompletion,
    updates: Option<crate::broker::publication::SessionUpdateStream>,
    /// Hold the root execution permit from admission through settlement, so queued input sees
    /// the turn as active work and steers into it or waits rather than starting beside it.
    execution: crate::command::ExecutionPermit,
}

enum ForegroundProgress {
    Waiting,
    Finished,
    Failed(crate::error::HarnessError, Recovery),
}

/// Snapshot foreground steering authority before owner intake awaits unrelated work.
#[derive(Clone, Copy)]
enum SteeringAdmission {
    Open,
    Closed,
}

impl From<Option<&ActiveTurn>> for SteeringAdmission {
    /// Capture the exact foreground state without retaining its non-Sync runtime across await.
    fn from(foreground: Option<&ActiveTurn>) -> Self {
        if foreground.is_some_and(|runtime| !runtime.transaction.accepts_steering()) {
            Self::Closed
        } else {
            Self::Open
        }
    }
}

/// Authorize reducer commits and new effects only while owner storage remains certified.
enum ForegroundCommit {
    Certified,
    Unavailable,
}

/// Separate new invocation work from cleanup that remains authorized while admission is closed.
#[derive(Clone, Copy)]
enum ForegroundEffectGate {
    Open,
    CollectionOnly,
}

#[allow(
    clippy::large_enum_variant,
    reason = "Both publication payloads are already owned by the driver. Queue them without allocating a second envelope."
)]
enum Publication {
    Effect(ForegroundJob),
    Forward(ForegroundSignal),
}

/// Keep handoff evidence separate from foreground lifecycle and native acceptance.
enum TurnDispatch {
    NotStarted,
    InFlight {
        scope: crate::provider::InvocationScope,
        observer: crate::provider::DispatchObserver,
    },
    Dispatched(Box<forge_provider_api::submission::DispatchConfirmation>),
    Lost,
}

/// Observe one live work item without retaining mutable foreground state across the wait.
struct PendingHandoff {
    work_id: uuid::Uuid,
    observer: crate::provider::DispatchObserver,
}

/// Distinguish lifecycle facts from committed output awaiting publication.
enum ForegroundInput {
    Signal(Box<ForegroundSignal>, bool),
    Update(Box<crate::broker::publication::SessionUpdate>),
    PublicationClosed,
}

struct ActiveTurn {
    id: uuid::Uuid,
    transaction: TurnTransaction,
    messages: Option<MessageSender>,
    publisher: Arc<super::publication::SessionPublications>,
    completion: ForegroundCompletion,
    jobs: JoinSet<Result<ForegroundSignal>>,
    publication_job: JoinSet<Result<ForegroundSignal>>,
    // Keep yielded mutation guards alive if storage fails before their owner commit.
    uncommitted_signals: Vec<ForegroundSignal>,
    pending_live_effects: super::live_effect_queue::LiveEffectQueue,
    publications: VecDeque<Publication>,
    collection_signals: VecDeque<ForegroundSignal>,
    staged_effects: VecDeque<ForegroundJob>,
    publication_drain_requested: bool,
    /// The reducer finished the turn while work it started earlier was still running.
    settled: bool,
    handoff: TurnDispatch,
    updates: Option<crate::broker::publication::SessionUpdateStream>,
    _execution: crate::command::ExecutionPermit,
}

impl ActiveTurn {
    /// Install all owned resources before polling another phase.
    fn new(prepared: QueuedTurn, publisher: Arc<super::publication::SessionPublications>) -> Self {
        let QueuedTurn {
            id,
            transaction,
            messages,
            initial,
            completion,
            updates,
            execution,
        } = prepared;
        let mut runtime = Self {
            publisher,
            id,
            transaction,
            messages,
            completion,
            jobs: JoinSet::new(),
            uncommitted_signals: Vec::new(),
            pending_live_effects: super::live_effect_queue::LiveEffectQueue::default(),
            publications: VecDeque::new(),
            collection_signals: VecDeque::new(),
            staged_effects: VecDeque::new(),
            publication_job: JoinSet::new(),
            publication_drain_requested: false,
            settled: false,
            handoff: TurnDispatch::NotStarted,
            updates,
            _execution: execution,
        };
        if let Some(job) = initial {
            runtime.effect(job);
        }
        runtime
    }

    /// Retire admitted but undispatched work without starting its native preparation effect.
    fn stopping(
        mut prepared: QueuedTurn,
        publisher: Arc<super::publication::SessionPublications>,
    ) -> Self {
        prepared.initial.take();
        let mut runtime = Self::new(prepared, publisher);
        runtime.jobs.spawn(async {
            Ok(ForegroundSignal::EffectFailed(
                CommandFailure::OwnerStopping.into(),
            ))
        });
        runtime
    }

    /// Attach a handoff observer once, then clone only its result observation for cancellation-safe waiting.
    fn pending_handoff(&mut self) -> Option<PendingHandoff> {
        if matches!(self.handoff, TurnDispatch::NotStarted)
            && let Some((scope, observer)) = self.transaction.dispatch_observer()
        {
            self.handoff = TurnDispatch::InFlight { scope, observer };
        }
        match &self.handoff {
            TurnDispatch::InFlight { observer, .. } => Some(PendingHandoff {
                work_id: self.id,
                observer: observer.clone(),
            }),
            TurnDispatch::NotStarted | TurnDispatch::Dispatched(_) | TurnDispatch::Lost => None,
        }
    }

    /// Consume evidence already available before the foreground can retire its native request.
    fn read_handoff(&mut self, session: &str, step: u64) {
        let observed = match &self.handoff {
            TurnDispatch::InFlight { observer, .. } => match observer.current() {
                Ok(Some(confirmation)) => Some(Ok(confirmation)),
                Ok(None) => None,
                Err(error) => Some(Err(error)),
            },
            TurnDispatch::NotStarted | TurnDispatch::Dispatched(_) | TurnDispatch::Lost => None,
        };
        if let Some(observed) = observed {
            self.observe_handoff(observed, session, step);
        }
    }

    /// Commit the scoped dispatch fact independently of native input acceptance or answer completion.
    fn observe_handoff(
        &mut self,
        observed: Result<
            forge_provider_api::submission::DispatchConfirmation,
            forge_provider_api::submission::DispatchObservationLost,
        >,
        session: &str,
        step: u64,
    ) {
        let TurnDispatch::InFlight { scope, .. } = &self.handoff else {
            return;
        };
        match observed {
            Ok(confirmation) if confirmation.scope() == scope => {
                let target = match confirmation.target() {
                    forge_provider_api::submission::DispatchTarget::Input(_) => "input",
                };
                tracing::debug!(session, step, target, "native dispatch confirmed");
                tracing::info!(event_name = "startup.input", session_id = session,
                    phase = "native_dispatch", exchange_id = %scope.exchange_id,
                    turn_id = %scope.turn_id);
                self.handoff = TurnDispatch::Dispatched(Box::new(confirmation));
            }
            Ok(_) => {
                self.handoff = TurnDispatch::Lost;
            }
            Err(_) => {
                self.handoff = TurnDispatch::Lost;
            }
        }
    }

    /// Read one observation or owned job result without retaining a broker lock.
    async fn next(&mut self) -> ForegroundInput {
        if let Some(signal) = self.collection_signals.pop_front() {
            return ForegroundInput::Signal(Box::new(signal), false);
        }
        if self.publication_drain_requested
            && self.jobs.is_empty()
            && self.publication_job.is_empty()
            && self.publications.is_empty()
            && self.staged_effects.is_empty()
        {
            self.publication_drain_requested = false;
            return ForegroundInput::Signal(Box::new(ForegroundSignal::PublicationDrained), false);
        }
        tokio::select! {
            update = async {
                match self.updates.as_mut() { Some(updates) => updates.recv().await, None => std::future::pending().await }
            } => match update {
                Ok(Some(update)) => ForegroundInput::Update(Box::new(update)),
                Ok(None) => { self.updates = None; ForegroundInput::PublicationClosed }
                Err(error) => ForegroundInput::Signal(Box::new(ForegroundSignal::EffectFailed(error.into())), false),
            },
            signal = self.transaction.next() => ForegroundInput::Signal(Box::new(signal.unwrap_or_else(ForegroundSignal::EffectFailed)), false),
            result = self.publication_job.join_next(), if !self.publication_job.is_empty() => {
                let signal = match result {
                    Some(Ok(result)) => result.unwrap_or_else(ForegroundSignal::EffectFailed),
                    Some(Err(error)) => ForegroundSignal::EffectFailed(crate::error::HarnessError::Rejected(format!("foreground publication task failed: {error}"))),
                    None => ForegroundSignal::EffectFailed(crate::error::HarnessError::Rejected("foreground publication task disappeared".to_owned())),
                };
                ForegroundInput::Signal(Box::new(signal), true)
            }
            result = self.jobs.join_next(), if !self.jobs.is_empty() => {
                match result {
                    Some(Ok(result)) => ForegroundInput::Signal(Box::new(result.unwrap_or_else(ForegroundSignal::EffectFailed)), false),
                    Some(Err(error)) => ForegroundInput::Signal(Box::new(ForegroundSignal::EffectFailed(crate::error::HarnessError::Rejected(format!("foreground effect task failed: {error}")))), false),
                    None => ForegroundInput::Signal(Box::new(ForegroundSignal::EffectFailed(crate::error::HarnessError::Rejected("foreground effect task disappeared".to_owned()))), false),
                }
            }
        }
    }

    /// Commit one reducer transition before launching its authorized effects.
    async fn update(
        &mut self,
        broker: &Arc<Mutex<HarnessBroker>>,
        signal: ForegroundSignal,
        completed_publication: bool,
        commit: ForegroundCommit,
    ) -> Result<ForegroundProgress> {
        if self.settled {
            return Ok(self.settled_update(signal, completed_publication));
        }
        if let ForegroundSignal::LiveHost(request) = signal {
            self.pending_live_effects.stage(request);
            return Ok(ForegroundProgress::Waiting);
        }
        self.apply_update(broker, signal, completed_publication, commit)
            .await
    }

    /// Join work that was running when the reducer settled, without stepping the reducer again.
    ///
    /// Output that still needs forwarding is published in order; any other result belongs to the
    /// settled transaction and is dropped. The turn finishes once nothing remains running.
    fn settled_update(
        &mut self,
        signal: ForegroundSignal,
        completed_publication: bool,
    ) -> ForegroundProgress {
        match signal {
            ForegroundSignal::LiveHost(request) => {
                request.reject(crate::provider::ProviderError::MutationUnconfirmed);
            }
            signal if needs_forward(&signal) => {
                if completed_publication {
                    self.launch_publication(Publication::Forward(signal));
                } else {
                    self.publication(Publication::Forward(signal));
                }
                return ForegroundProgress::Waiting;
            }
            _ => {}
        }
        if completed_publication && let Some(publication) = self.publications.pop_front() {
            self.launch_publication(publication);
        }
        if self.drained() {
            ForegroundProgress::Finished
        } else {
            ForegroundProgress::Waiting
        }
    }

    /// Report whether no job or publication of this turn is running or queued.
    fn drained(&self) -> bool {
        self.jobs.is_empty() && self.publication_job.is_empty() && self.publications.is_empty()
    }

    async fn apply_update(
        &mut self,
        broker: &Arc<Mutex<HarnessBroker>>,
        signal: ForegroundSignal,
        completed_publication: bool,
        commit: ForegroundCommit,
    ) -> Result<ForegroundProgress> {
        if matches!(commit, ForegroundCommit::Unavailable) {
            match signal {
                ForegroundSignal::LiveHost(request) => {
                    request.reject(crate::provider::ProviderError::failure(
                        forge_provider_api::ProviderOperation::TurnStart,
                        forge_provider_api::ProviderFailureKind::Runtime,
                    ));
                }
                signal => self.uncommitted_signals.push(signal),
            }
            crate::error::bail!("foreground effects are unavailable after owner storage failure");
        }
        if needs_forward(&signal) {
            if completed_publication {
                self.launch_publication(Publication::Forward(signal));
            } else {
                self.publication(Publication::Forward(signal));
            }
            return Ok(ForegroundProgress::Waiting);
        }
        // An empty streaming publication acknowledgement changes no broker state while running
        // with no queued observations, so advance queued publications directly on the driver task.
        if matches!(&signal, ForegroundSignal::PublicationDelivered(events) if events.is_empty())
            && matches!(
                &self.transaction,
                TurnTransaction::Running { transaction, .. }
                    if transaction.failure.is_none()
                        && transaction.pending_session_observations.is_empty()
            )
        {
            if completed_publication && let Some(publication) = self.publications.pop_front() {
                self.launch_publication(publication);
            }
            return Ok(ForegroundProgress::Waiting);
        }
        let collection_started = matches!(&signal, ForegroundSignal::CollectionStarted(_));
        if collection_started {
            self.reject_pending_live_effects();
        }
        let action = {
            let publication_sink = self.transaction.publication_sink()?;
            let mut broker = broker.clone().lock_owned().await;
            // The reducer step commits to SQLite and projects the timeline, so it runs on the
            // blocking pool. The transaction travels with it and returns with the outcome.
            let mut transaction =
                std::mem::replace(&mut self.transaction, TurnTransaction::Transitioning);
            let (transaction, action) = tokio::task::spawn_blocking(move || {
                let action = broker.with_publication_sink(&publication_sink, |broker| match broker
                    .step_foreground(&mut transaction, signal)
                {
                    Ok(action) => Ok(action),
                    Err(error) => broker.fail_foreground_dispatch(&mut transaction, error),
                });
                (transaction, action)
            })
            .await
            .map_err(|error| {
                crate::error::HarnessError::Rejected(format!(
                    "foreground step worker failed: {error}"
                ))
            })?;
            self.transaction = transaction;
            action?
        };
        if collection_started {
            let pending = std::mem::take(&mut self.staged_effects);
            for job in pending {
                if job.disposition() == crate::broker::ForegroundEffectDisposition::Settlement {
                    self.staged_effects.push_back(job);
                } else {
                    self.collection_signals.push_back(job.retire());
                }
            }
        }
        if completed_publication && let Some(publication) = self.publications.pop_front() {
            self.launch_publication(publication);
        }
        match action {
            ForegroundAction::Wait => {}
            ForegroundAction::WaitForPublicationDrain => self.publication_drain_requested = true,
            ForegroundAction::Effect(job) => self.effect(job),
            ForegroundAction::CancelJobsAndEffect(job) => {
                self.publication_drain_requested = false;
                self.effect(job);
            }
            ForegroundAction::Finish => {
                // An observation or scan tick read while the settlement commit ran can stage or
                // start work after the reducer's final drain. The transaction is settled, so
                // staged work never starts; work already running is joined before finishing.
                self.staged_effects.clear();
                if !self.drained() {
                    self.settled = true;
                    return Ok(ForegroundProgress::Waiting);
                }
                return Ok(ForegroundProgress::Finished);
            }
            ForegroundAction::FinishFailure(error, recovery) => {
                crate::error::ensure!(
                    self.jobs.is_empty()
                        && self.publication_job.is_empty()
                        && self.publications.is_empty()
                        && self.staged_effects.is_empty(),
                    "foreground failure still has pending effects"
                );
                return Ok(ForegroundProgress::Failed(error, recovery));
            }
        }
        Ok(ForegroundProgress::Waiting)
    }

    /// Retain ordinary work until the update's command transition has revalidated its admission.
    fn effect(&mut self, job: ForegroundJob) {
        if job.is_publication() {
            self.publication(Publication::Effect(job));
        } else {
            self.staged_effects.push_back(job);
        }
    }

    /// Dispatch retained effects only from the owner's post-command effect phase.
    async fn dispatch_live_effects(
        &mut self,
        broker: &Arc<Mutex<HarnessBroker>>,
        gate: ForegroundEffectGate,
    ) {
        if self.settled {
            self.reject_pending_live_effects();
            return;
        }
        if !matches!(gate, ForegroundEffectGate::Open) {
            let _ = self
                .pending_live_effects
                .take_authorized(super::live_effect_queue::LiveEffectAdmission::Closed);
            return;
        }
        if matches!(&self.transaction, TurnTransaction::Running { transaction, .. }
            | TurnTransaction::Finalizing { transaction, .. } if transaction.live_host.is_some())
        {
            return;
        }
        if let Some(request) = self
            .pending_live_effects
            .take_authorized(super::live_effect_queue::LiveEffectAdmission::Open)
            && let Err(error) = self
                .apply_update(
                    broker,
                    ForegroundSignal::LiveHost(request),
                    false,
                    ForegroundCommit::Certified,
                )
                .await
        {
            self.collection_signals
                .push_back(ForegroundSignal::EffectFailed(error));
        }
    }

    fn reject_pending_live_effects(&mut self) {
        self.pending_live_effects.reject_pending();
    }

    /// Answer every steering input this turn still holds once it can no longer deliver one.
    ///
    /// A collected turn stays owned until its provider restarts, and the restart waits for every
    /// steering delivery to settle. An input the turn kept would therefore hold the restart that
    /// alone releases it, so collection releases the lane, each input deferred to a continuation,
    /// and each input a finished job returned, before the turn is retained.
    fn release_steering(&mut self) {
        if let TurnTransaction::Running { transaction, .. }
        | TurnTransaction::Finalizing { transaction, .. } = &mut self.transaction
        {
            transaction.steering.release_undelivered();
        }
        self.uncommitted_signals.retain_mut(|signal| match signal {
            ForegroundSignal::UserInput(_) => false,
            ForegroundSignal::UserDeliverySettled(input, _) => {
                input.take();
                true
            }
            _ => true,
        });
    }

    /// Launch jobs already selected by the post-command admission decision.
    fn run_effects(&mut self, gate: ForegroundEffectGate) {
        if matches!(gate, ForegroundEffectGate::Open) {
            self.transaction.authorize_submission();
        }
        let pending = self.staged_effects.len();
        for _ in 0..pending {
            let job = self
                .staged_effects
                .pop_front()
                .expect("the captured staged prefix remains owned");
            if matches!(gate, ForegroundEffectGate::Open)
                || job.disposition() == crate::broker::ForegroundEffectDisposition::Settlement
            {
                self.jobs.spawn(run_foreground_job(job));
            } else if self.transaction.collection_requested() {
                self.collection_signals.push_back(job.retire());
            } else {
                self.staged_effects.push_back(job);
            }
        }
    }

    /// Preserve outbound order when multiple publication effects become ready.
    fn publication(&mut self, publication: Publication) {
        if !self.publication_job.is_empty() {
            self.publications.push_back(publication);
        } else {
            self.launch_publication(publication);
        }
    }

    /// Launch outbound work without blocking event intake on its waiter.
    fn launch_publication(&mut self, publication: Publication) {
        assert!(
            self.publication_job.is_empty(),
            "foreground retains one ordered publication worker"
        );
        match publication {
            Publication::Effect(job) => {
                self.publication_job.spawn(run_foreground_job(job));
            }
            Publication::Forward(signal) => {
                let sink = self.messages.clone();
                let publisher = self.publisher.clone();
                self.publication_job.spawn(async move {
                    Ok(forward_signal(signal, &publisher, sink.as_ref()).await)
                });
            }
        }
    }
}

/// Recognize outbound work that must run outside mutable transition ownership.
fn needs_forward(signal: &ForegroundSignal) -> bool {
    matches!(
        signal,
        ForegroundSignal::ObservationPublicationNeedsForward { .. }
            | ForegroundSignal::CommandEventsNeedForward { .. }
            | ForegroundSignal::CommandNeedsForward { .. }
            | ForegroundSignal::PermissionNeedsForward { .. }
            | ForegroundSignal::AdmissionEventsNeedForward { .. }
            | ForegroundSignal::FailureAdmissionEventsNeedForward { .. }
            | ForegroundSignal::FailurePublicationNeedsForward { .. }
            | ForegroundSignal::AutoCompactionNeedsForward { .. }
            | ForegroundSignal::CheckRepairNeedsForward { .. }
            | ForegroundSignal::ClarificationNeedsForward { .. }
            | ForegroundSignal::FinalResponseNeedsForward { .. }
            | ForegroundSignal::PlanTerminalNeedsForward { .. }
    )
}

/// Collect a stop's native work on a task, reporting a panic as unknown delivery.
///
/// A panic inside collection proves nothing about what the provider received, so it reports
/// `MutationUnconfirmed` and the stop's finish handler restarts the provider.
fn stop_collect_spawn(
    running_stops: &mut JoinSet<CollectedCancellation>,
    command_id: CommandId,
    mut retained: RetainedTransition,
    services: &OwnerServices,
) {
    let services = services.clone();
    running_stops.spawn(async move {
        let outcome = std::panic::AssertUnwindSafe(retained.collect(&services))
            .catch_unwind()
            .await
            .unwrap_or(Err(crate::provider::ProviderError::MutationUnconfirmed));
        CollectedCancellation {
            command_id,
            retained,
            phase: CancellationCleanupPhase::Native(outcome),
        }
    });
}

/// Fail every queued turn with one reason, because the owner can no longer start them.
fn queued_turns_reject(
    pending: &mut VecDeque<QueuedTurn>,
    reason: &'static str,
    context: OwnerUpdateContext<'_>,
) {
    for queued in pending.drain(..) {
        notify(
            queued.completion,
            queued.id,
            Err(crate::error::HarnessError::Rejected((reason).to_string())),
            context.session,
            context.step,
        );
    }
}

/// Move every stop decision a source yields into the active turn, before it reads native events.
///
/// Without an active turn the decisions have no reader, so the source is still drained and the
/// decisions are dropped.
fn collection_signals_move(
    mut active: Option<&mut ActiveTurn>,
    mut next: impl FnMut() -> Option<ForegroundSignal>,
) {
    while let Some(signal) = next() {
        if let Some(turn) = active.as_deref_mut() {
            turn.collection_signals.push_back(signal);
        }
    }
}

/// Resolve an observer without treating a dropped waiter as an execution failure.
fn notify(
    completion: ForegroundCompletion,
    id: uuid::Uuid,
    outcome: Result<ForegroundResult>,
    session_id: &str,
    step: u64,
) {
    let settled = outcome.is_ok();
    let response_succeeded = outcome
        .as_ref()
        .is_ok_and(|result| result.response.error().is_none());
    let observed = match completion {
        ForegroundCompletion::Caller(reply) => reply.send(outcome).is_ok(),
        ForegroundCompletion::Retained {
            publications,
            messages,
        } => {
            if let Ok(result) = outcome {
                for event in result.event {
                    if let Err(error) = publications.publish(event, messages.as_ref()) {
                        tracing::warn!(session_id, step, %id, %error, "foreground publication failed");
                    }
                }
            }
            true
        }
        ForegroundCompletion::Notified => false,
    };
    tracing::debug!(session_id, step, %id, settled, response_succeeded, observed, "foreground completion delivered");
}
