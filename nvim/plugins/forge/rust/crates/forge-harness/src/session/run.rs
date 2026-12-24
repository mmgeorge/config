//! Run a session's commands, turns, and retained work.

use std::{
    collections::{HashMap, VecDeque},
    ops::ControlFlow,
    sync::Arc,
};

use crate::error::Result;
use forge_protocol::outbound::MessageSender;
use futures_util::{FutureExt, StreamExt};
use tokio::sync::{Mutex, mpsc, oneshot, watch};
use tokio::task::JoinSet;

use super::active_command::{ActiveCommand, CommandEvent};
use super::command::{
    Command, CommandError, CommandId, CommandOutcome, CommandRequest, ConfigurationError,
    ExecuteCommandError, InputId, InputRevision,
};
use super::failure::OperationError;
use super::input_command::{
    AttachmentAvailability, InputCommandError, InputCommandRun, apply_input,
};
use super::input::send::{
    InputCleanup, InputSendEvent, InputSendProgress, InputSend, SteeringRoute,
};
use super::input::submissions::{InputOutcome, InputSubmissions, SubmissionUpdate};
use super::command_records::{CommandRecordError, CommandState};
use super::native_command::NativeCommandProgress;
use super::command_queue::{CommandAdmission, CommandQueue};
use super::recovery::{BlockReason, Recovery};
use super::rollback_run::{RollbackProgress, RollbackRecovery};
use super::services::SessionServices;
use super::task_command::TaskCommandProgress;
use super::exchange_stop::{StoppedWork, StopError, TurnStatus};
use crate::session::input::{ScheduleError, ScheduleResult};
use crate::session::provider::ThreadScope;
use crate::session::{
    ForegroundAction, ForegroundJob, ForegroundResult, ForegroundSignal, Session,
    ForegroundTurn, TurnPublication,
};

mod active_turn;
use active_turn::{
    ActiveTurn, ForegroundInput, ForegroundProgress,
    QueuedTurn, TurnSend, TurnReply,
};
mod stop_turn;
use stop_turn::{ForegroundRetirement, StopCollection, collect_failed_foreground};
mod scheduling;
mod approval_timeout;
mod events;
mod provider_state;
mod handlers;
mod messages;
mod jobs;
mod step;
mod stop;
mod storage_failure;
mod wake;
use super::session_queue::{
    SESSION_QUEUE_CAPACITY, SessionEvent, SessionQueue, ProviderObservationError, QuestionUpdatePermit,
};
use provider_state::ProviderState;
use jobs::{FailedWork, RunningTasks};
use super::publication::PublicationSender;
use super::shutdown::SessionShutdown;
use step::StepGate;
use wake::WakeEnd;

const EVENT_BUDGET: usize = 32;

/// Mutable work scheduled for one session, confined to its update loop.
struct SessionLoop {
    queue: SessionQueue,
    /// The next turn holds its provider permit while waiting to start.
    staged_turn: Option<QueuedTurn>,
    /// The active provider turn.
    foreground: Option<ActiveTurn>,
    /// The single caller command the session is executing.
    command: Option<ActiveCommand>,
    /// The transport that receives command and publication output.
    command_messages: Option<MessageSender>,
    /// Send session events to the attached editor in order.
    publication_sender: PublicationSender,
    /// When the session next retries opening publication storage.
    publication_recovery_at: Option<tokio::time::Instant>,
    /// Wakes the session when a write-behind save fails anywhere in the state root.
    history_failures: watch::Receiver<u64>,
    /// Publications the transport has not accepted yet.
    deferred_publications: DeferredPublications,
    /// Background jobs that must finish before a restart or shutdown.
    tasks: RunningTasks,
    /// Drained input work kept alive until the session exits.
    retained_inputs: Vec<InputCleanup>,
    /// The last drained or failed command stop.
    retained_cancellation: Option<StoppedWork>,
    /// Rollback recoveries that failed and keep their resources.
    retained_rollbacks: Vec<RollbackRecovery>,
    /// Failed work whose provider restart has not succeeded yet.
    failed_work: Option<FailedWork>,
    /// A steering event that became ready while the session polled ahead.
    steering_ready: Option<(InputId, InputSendEvent)>,
    /// Shutdown progress after the session queue closes.
    shutdown: Option<SessionShutdown>,
    /// A wake selected in one pass and applied on the next.
    pending_wake: Option<Wake>,
    /// Updates to the session's questions.
    question_changes: watch::Receiver<u64>,
    /// Requests from check tools.
    check_events:
        tokio::sync::mpsc::Receiver<crate::session::checks::tool_runs::CheckRequest>,
    /// Check runs that tools started.
    check_runs: crate::session::checks::tool_runs::ToolCheckRuns,
    /// The invocation whose tool checks the session currently admits.
    check_scope: Option<crate::session::provider::InvocationScope>,
    /// Check requests waiting for the provider turn to start.
    pending_checks: VecDeque<crate::session::checks::tool_runs::CheckRequest>,
    /// Checks and edits can finish after the turn that requested them.
    session_update_sink: crate::session::updates::SessionUpdateSink,
    /// Updates from work that outlives a single turn.
    session_updates: crate::session::updates::SessionUpdateStream,
    provider_state: ProviderState,
    failure_reason: Option<String>,
    configuration_attempt: Option<ConfigurationAttempt>,
    deferred_configuration: Option<DeferredConfiguration>,
    /// Exchange to close when a failed restart leaves no turn to resume it.
    failed_restart: Option<FailedRestart>,
    /// Input requests and the provider responses they are waiting for.
    inputs: Inputs,
    question_inputs: super::question_input::QuestionInputs,
    question_waits: super::question_wait::QuestionWaits,
    question_tools: VecDeque<super::question_tool::QuestionTool>,
    pending_approval_timeout: Option<u64>,
    /// Replacement work for the selected provider binding.
    restart: super::observation_recovery::Restart,
    reconnect_requests:
        VecDeque<oneshot::Sender<Result<super::ReconnectSnapshot, super::ReconnectError>>>,
}

/// Resources shared with operations that can outlive an individual turn.
struct SessionContext {
    live: Arc<Mutex<Session>>,
    session_id: String,
    services: Arc<SessionServices>,
}

struct FailedRestart {
    command: CommandId,
    reason: Option<String>,
    exchange: Option<crate::session::provider::ExchangeId>,
}

impl FailedRestart {
    fn new(command: CommandId) -> Self {
        Self {
            command,
            reason: None,
            exchange: None,
        }
    }
}

/// Independently schedule the opening prompt, steering sends and provider acceptance.
struct Inputs {
    /// Opening prompt being prepared or sent.
    prompt: Option<InputSend>,
    /// Steering sends indexed by the exact input identity.
    steering: HashMap<InputId, InputSend>,
    /// FIFO order for this session's steering sends.
    order: Arc<tokio::sync::Semaphore>,
    /// Provider acceptances waiting to be recorded.
    submissions: InputSubmissions,
}

impl Inputs {
    /// Take the send whose wake the loop is processing.
    fn take(&mut self, target: &InputSendTarget) -> InputSend {
        match target {
            InputSendTarget::Prompt => self.prompt.take(),
            InputSendTarget::Steering(id) => self.steering.remove(id),
        }
        .expect("input event belongs to its retained send")
    }

    /// Return a waiting send to its original slot.
    fn restore(&mut self, target: InputSendTarget, send: InputSend) {
        match target {
            InputSendTarget::Prompt => self.prompt = Some(send),
            InputSendTarget::Steering(id) => {
                self.steering.insert(id, send);
            }
        }
    }
}

/// Preserve the actual source boundary captured before an immutable configuration attempt.
struct ConfigurationAttempt {
    command: CommandId,
    availability: Option<crate::session::provider::threads::NativeAvailability>,
}

/// Retain an unchanged configuration intent until later actual availability can be revalidated.
struct DeferredConfiguration {
    patch: Box<super::command::SessionConfigurationPatch>,
    after: Option<crate::session::provider::threads::NativeAvailability>,
}

impl Session {
    /// Bind check requests before exposing the session and spawn the single update loop.
    pub(crate) fn run(
        live: Arc<Mutex<Self>>,
        queue: SessionQueue,
        services: Arc<SessionServices>,
    ) -> tokio::task::JoinHandle<()> {
        let (check_sender, check_events) =
            crate::session::checks::tool_runs::CheckRequests::channel();
        let (session_update_sink, session_updates) = crate::session::updates::channel();
        let mut session = SessionLoop {
            queue,
            staged_turn: None,
            foreground: None,
            command: None,
            command_messages: None,
            publication_sender: PublicationSender::default(),
            publication_recovery_at: None,
            history_failures: services.history.failed(),
            deferred_publications: DeferredPublications::default(),
            tasks: RunningTasks::default(),
            retained_inputs: Vec::new(),
            retained_cancellation: None,
            retained_rollbacks: Vec::new(),
            failed_work: None,
            steering_ready: None,
            shutdown: None,
            pending_wake: None,
            question_changes: services.observer.questions.changed.subscribe(),
            check_events,
            check_runs: crate::session::checks::tool_runs::ToolCheckRuns::new(
                services.observer.check_runner.clone(),
                session_update_sink.clone(),
            ),
            check_scope: None,
            session_update_sink,
            session_updates,
            pending_checks: VecDeque::new(),
            provider_state: ProviderState::Ready,
            failure_reason: None,
            configuration_attempt: None,
            deferred_configuration: None,
            failed_restart: None,
            inputs: Inputs {
                prompt: None,
                steering: HashMap::new(),
                order: Arc::new(tokio::sync::Semaphore::new(1)),
                submissions: InputSubmissions::default(),
            },
            question_inputs: super::question_input::QuestionInputs::default(),
            question_waits: super::question_wait::QuestionWaits::default(),
            question_tools: VecDeque::new(),
            pending_approval_timeout: None,
            restart: Default::default(),
            reconnect_requests: VecDeque::new(),
        };
        if let Err(error) = services
            .observer
            .check_runner
            .install_routes(check_sender, services.publications.clone())
        {
            session.fail_startup(&services, "Register check commands", &error);
        }
        let context = SessionContext {
            live,
            session_id: services.observer.session_id().to_owned(),
            services,
        };
        tokio::spawn(session.process(context))
    }
}

impl SessionLoop {
    /// Process commands and provider events until shutdown finishes.
    async fn process(mut self, env: SessionContext) {
        let SessionContext { session_id, services, .. } = &env;
        env.live.lock().await.session_updates = Some(self.session_update_sink.clone());
        let mut step = 0_u64;
        match super::task_input::restore_pending_entry(services) {
            Ok(Some(update)) => {
                publish_input_update(&update, services, session_id, step);
            }
            Ok(None) => {}
            Err(error) => {
                self.fail_startup(services, "Restore task input", &error);
            }
        }
        match super::task_input::retire_queue_copies(services) {
            Ok(Some(update)) => publish_input_update(&update, services, session_id, step),
            Ok(None) => {}
            Err(error) => {
                self.fail_startup(services, "Retire old task queue copies", &error.into())
            }
        }
        loop {
            step = step.checked_add(1).expect("session update step exhausted");
            if self.update(&env, step).await.is_break() {
                return;
            }
        }
    }

    /// Retain a late turn's native handles and report whether queued turns just lost admission.
    fn retain_failed_work(&mut self, failed: FailedWork) -> bool {
        let reject_waiters = !matches!(failed, FailedWork::StreamClosed)
            && matches!(self.failed_work, None | Some(FailedWork::StreamClosed));
        let adds_handles = matches!(self.failed_work, Some(FailedWork::Unknown))
            && matches!(failed, FailedWork::Turn(_));
        if self.failed_work.is_none() || reject_waiters || adds_handles {
            self.failed_work = Some(failed);
        }
        reject_waiters
    }

    /// Apply collection decisions before polling the foreground for native events.
    fn collect_signals(&mut self) {
        let Some(runtime) = self.foreground.as_mut() else {
            return;
        };
        if let Some(command) = self.command.as_mut() {
            collection_signals_move(Some(&mut *runtime), || {
                command.take_collection_signal()
            });
        }
        if let Some(shutdown) = self.shutdown.as_mut() {
            collection_signals_move(Some(runtime), || shutdown.take_collection_signal());
        }
    }

    /// Apply intake and ready wakes in order until the next numbered step can start.
    async fn update(
        &mut self,
        env: &SessionContext,
        step: u64,
    ) -> ControlFlow<()> {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        let command_at_step_entry = self.command.is_some();
        let mut event_budget = EVENT_BUDGET;
        let mut continuing_ready_events = false;
        loop {
            self.begin_step(env, step);
            let foreground_at_entry = self.foreground.is_some();
            let received = self
                .receive_events(env, step, continuing_ready_events)
                .await;
            self.flush_updates(env, step).await;
            flush_visual_batch(services, session_id, step);
            self.handle_history_error(env, step);
            self.handle_storage_error(env, step).await;
            self.deliver_updates(env, step).await;
            // Apply requests already in the queue before polling more ready events.
            // A new request waits only for the event currently being applied.
            let budget = if received { 0 } else { event_budget };
            let ready_wake = self.poll_ready_event(env, budget);
            let mut waiting_for_state = false;
            continuing_ready_events = ready_wake.is_some() && self.queue.receiver.is_empty();
            if continuing_ready_events {
                event_budget = event_budget.saturating_sub(1);
            }
            if ready_wake.is_none() && self.deferred_publications.updates.is_empty() {
                self.restart_provider(env, step).await;
                self.start_command(env, step, command_at_step_entry)
                    .await;
                // A compaction that has just become active is recorded before anything else
                // in this step can yield, so a status read after its start sees it waiting.
                self.show_pending_compaction(env, step).await;
                self.start_question_tools(env);
                self.start_checks(env, step, &mut waiting_for_state);
                if let Err(error) = self.start_approval_timeout(env, step, &mut waiting_for_state).await {
                    tracing::warn!(session = %env.session_id, step, %error, "could not start approval timeout turn");
                }
                self.retry_configuration(env, step, &mut waiting_for_state).await;
                self.advance_turn(env, step, foreground_at_entry)
                    .await;
                self.close_interrupted_turn(env, step).await;
                if let Err(error) = self.send_pending_check_result(env, step).await {
                    tracing::debug!(session = %env.session_id, step, %error, "could not send check result");
                }
            }
            match self.finish_step(env, step, &ready_wake) {
                StepGate::Proceed => {}
                StepGate::Restart => return ControlFlow::Continue(()),
                StepGate::Exit => return ControlFlow::Break(()),
            }
            self.collect_signals();
            let Some(wake) = ready_wake else {
                self.wait_for_wake(env, step, waiting_for_state)
                    .await;
                return ControlFlow::Continue(());
            };
            let command_wake = matches!(&wake, Wake::Command(_));
            let wake_end = self.handle_wake(env, step, wake).await;
            // Admission, an attempt's start, and a command's end all arrive as wakes.
            self.show_pending_compaction(env, step).await;
            if matches!(wake_end, WakeEnd::Finished) {
                if command_wake {
                    services.observer.input.changed.notify_one();
                }
                tokio::task::yield_now().await;
            }
            if !continuing_ready_events {
                return ControlFlow::Continue(());
            }
        }
    }

    /// Commands that collect session work wait for check workers as well as foreground work.
    fn collection_status(&self) -> TurnStatus {
        self.work_status(!self.check_runs.is_empty())
    }

    /// Allow prompts to proceed while unrelated checks are running.
    fn turn_status(&self) -> TurnStatus {
        self.work_status(false)
    }

    fn work_status(&self, checks_active: bool) -> TurnStatus {
        let scope = match self
            .foreground
            .as_ref()
            .map_or(Ok(None), |runtime| runtime.transaction.invocation_scope())
        {
            Ok(scope) => scope,
            Err(_) => return TurnStatus::Blocked,
        };
        let has_work = self.foreground.is_some()
            || self.staged_turn.is_some()
            || !self.inputs.steering.is_empty()
            || !self.tasks.input_stops.is_empty()
            || checks_active;
        match self.provider_state {
            ProviderState::Ready if has_work => {
                scope.map_or(TurnStatus::Local, TurnStatus::Running)
            }
            // Stop collects the foreground in the background. Wait for outstanding input
            // cleanup before shutdown, even if the provider is already retiring.
            ProviderState::Retiring if has_work && self.foreground.is_none() => TurnStatus::Local,
            // Input cleanup and provider recovery both wait for the turn to end.
            // Blocking them after it settles would leave each waiting for the other.
            ProviderState::Ready
            | ProviderState::Stopping
            | ProviderState::Retiring
            | ProviderState::Restarting
            | ProviderState::Failed
                if !has_work =>
            {
                TurnStatus::Idle
            }
            ProviderState::Ready
            | ProviderState::Stopping
            | ProviderState::Retiring
            | ProviderState::Restarting
            | ProviderState::Failed => TurnStatus::Blocked,
        }
    }

    /// Wait for earlier editor updates before serving a reconnect snapshot.
    async fn advance_reconnect(&mut self, env: &SessionContext, step: u64) {
        let SessionContext {
            live,
            services,
            session_id: session,
        } = env;
        while let Some(request) = self.reconnect_requests.pop_front() {
            if request.is_closed() {
                continue;
            }
            if self.queue.receiver.is_closed() {
                let _ = request.send(Err(super::ReconnectError::SessionClosed));
                continue;
            }
            // A running turn may hold the session state for its whole duration. Reconnect then reads the
            // committed state with the last published runtime metadata instead of waiting.
            // The capture may read saved history, so it runs on the blocking pool.
            let capture_state = live.clone();
            let capture_services = services.clone();
            let result = tokio::task::spawn_blocking(move || {
                super::reconnect::capture(
                    || match capture_state.try_lock() {
                        Ok(live) => capture_services
                            .observer
                            .publish_client_snapshot(&live),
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
                    super::publication::PublicationError::OutputBusy
                ))
            ) {
                self.reconnect_requests.push_front(request);
                return;
            }
            let answered = request.send(result).is_ok();
            tracing::debug!(session, step, answered, "reconnect request resolved");
            return;
        }
    }

    /// Bound tool callbacks independently of caller command admission and preserve every rejected response.
    fn stage_question_tool(&mut self, request: super::question_tool::QuestionTool) {
        if self.question_tools.len() >= SESSION_QUEUE_CAPACITY {
            request.reject();
        } else {
            self.question_tools.push_back(request);
        }
    }

    /// Apply the input change and publish its result.
    async fn finish_input(
        &mut self,
        run: InputCommandRun,
        prepared: AttachmentAvailability,
        env: &SessionContext,
        step: u64,
    ) {
        let SessionContext {
            live,
            services,
            session_id: session,
        } = env;
        if self.queue.commands.storage_unavailable() {
            let mut command = run.command;
            self.queue
                .commands
                .lose_observation(&mut command, session, step);
            return;
        }
        if let Err(error) = self.inputs.submissions.record_acceptance(services) {
            services.provider_slot.close();
            self.queue.commands.fail_unrecorded(
                run.command,
                CommandRecordError::InputFailure(Box::new(error)),
                session,
                step,
            );
            return;
        }
        match apply_input(&run, &prepared, &services.observer) {
            Ok(update) => {
                if update.error.is_none()
                    || update.error_code
                        == Some(crate::session::input::InputRejectedError::MissingContent)
                {
                    for warning in prepared.warnings {
                        let _ = retain_publication(
                            forge_protocol::message::SessionEvent::new(
                                session.into(),
                                forge_protocol::contract::SessionEventName::ProviderEvent,
                                crate::session::notification::ProviderDiagnostic {
                                    code: None,
                                    text: &warning,
                                    data: Some(crate::session::notification::Severity::Warning),
                                },
                            )
                            .expect("provider diagnostic is serializable"),
                            services,
                            session,
                            step,
                        );
                    }
                }
                if run.command.request.command.submission().is_some_and(|message| {
                    matches!(message.kind, super::input::InputKind::Clarification { .. })
                }) {
                    self.question_inputs.request();
                    let _ = super::question_input::refresh_question_rows(&services.observer);
                }
                publish_input_update(&update, services, session, step);
                // Changing the queue can also change which prompt the idle status shows next.
                refresh_idle_status(
                    &mut *live.lock().await,
                    services,
                    session,
                    step,
                    run.command.request.id.as_str(),
                );
                services.observer.input.changed.notify_one();
                match self
                    .queue
                    .commands
                    .record(&run.command.request.id)
                {
                    Some(record) if matches!(record.state, CommandState::Finished { .. }) => {
                        self.queue.commands.complete(run.command, record, session, step);
                    }
                    _ => {
                        let Command::Input { action, .. } =
                            &run.command.request.command
                        else {
                            unreachable!("input changes require an input command");
                        };
                        let outcome = super::command_records::input_outcome(action, &update);
                        self.queue
                            .commands
                            .finish(run.command, outcome, session, step);
                    }
                }
            }
            Err(InputCommandError::Rejected(error)) => {
                self.queue
                    .commands
                    .finish(run.command, Err(error), session, step)
            }
            Err(error) => {
                self.queue.commands.fail_unrecorded(
                    run.command,
                    CommandRecordError::InputFailure(Box::new(error)),
                    session,
                    step,
                );
            }
        }
    }
}

/// Retry only if the provider left settings unchanged because a turn was active.
fn configuration_waits_for_turn(error: &crate::session::provider::ProviderError) -> bool {
    match error.outcome() {
        crate::session::provider::ProviderError::Failure { failure, .. } => {
            failure.operation() == forge_provider_api::ProviderOperation::ThreadConfigure
                && failure.kind() == forge_provider_api::ProviderErrorKind::ExecutionActive
                && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged
        }
        crate::session::provider::ProviderError::InputNotConsumed(Some(source)) => {
            configuration_waits_for_turn(source)
        }
        crate::session::provider::ProviderError::Combined { primary, secondary } => {
            configuration_waits_for_turn(primary)
                && secondary
                    .iter()
                    .all(crate::session::ProviderSettingsUpdate::unchanged_failure)
        }
        _ => false,
    }
}

enum InputSendTarget {
    Prompt,
    Steering(InputId),
}

/// Observe one steering stage without consuming any ready sibling's join handle.
async fn next_steering(
    runs: &mut HashMap<InputId, InputSend>,
    foreground: TurnStatus,
) -> (InputId, InputSendEvent) {
    let mut waiting = futures_util::stream::FuturesUnordered::new();
    for (id, run) in runs {
        let foreground = foreground.clone();
        waiting.push(async move { (id, run.next(foreground).await) });
    }
    match waiting.next().await {
        Some((id, event)) => (id.clone(), event),
        None => std::future::pending().await,
    }
}

type PublicationJobResult = Option<
    Result<(uuid::Uuid, Result<(), super::publication::PublicationError>), tokio::task::JoinError>,
>;

#[allow(
    clippy::large_enum_variant,
    reason = "Each driver step consumes a single wake directly from the select loop without allocating another envelope."
)]
enum Wake {
    Recheck,
    Restart(super::observation_recovery::RecoveryEvent),
    SessionUpdate(std::io::Result<Option<crate::session::updates::SessionUpdate>>),
    ShutdownRetry,
    Shutdown(super::shutdown::ShutdownEvent),
    CheckEvent(Option<crate::session::checks::tool_runs::CheckRequest>),
    CheckCollected(Option<crate::session::checks::tool_runs::CheckRunResult>),
    InputSend(InputSendTarget, InputSendEvent),
    InputCollected(Option<Result<CollectedInput, tokio::task::JoinError>>),
    Submission(SubmissionUpdate),
    Event(Box<Option<SessionEvent>>),
    Foreground(ForegroundInput),
    PublicationResult(PublicationJobResult),
    TurnSendResult(
        (
            uuid::Uuid,
            Result<
                Arc<forge_provider_api::submission::SendConfirmation>,
                forge_provider_api::submission::SendUnconfirmedError,
            >,
        ),
    ),
    Command(CommandEvent),
    StopFinished(Option<Result<CollectedCancellation, tokio::task::JoinError>>),
    RollbackCollected(Option<Result<(CommandId, RollbackRecovery), tokio::task::JoinError>>),
    FailedForeground(Option<Result<FailedForeground, tokio::task::JoinError>>),
}

/// Keep input resources alive until the session applies the stop result.
struct CollectedInput {
    work: InputCleanup,
    update: StopUpdate,
}
/// Keep provider and host cleanup results separate so the session applies them in order.
enum StopUpdate {
    Native(Result<(), crate::session::provider::ProviderError>),
    HostDrained {
        collection: Result<(), StopError>,
        host: crate::error::Result<()>,
    },
}

/// Publish task state even if its command's caller disconnected.
async fn publish_task_state(env: &SessionContext, command: &CommandId, step: u64) {
    if let Err(error) = publish_session_snapshot(env).await {
        tracing::warn!(step, command = command.as_str(), %error, "task state publication failed");
    }
}

/// Publish task state that native input acceptance committed outside any caller command.
async fn publish_task_snapshot(env: &SessionContext, step: u64) {
    if let Err(error) = publish_session_snapshot(env).await {
        tracing::warn!(step, %error, "task snapshot publication failed");
    }
}

/// Publish the committed session snapshot with any timeline patch it implies.
async fn publish_session_snapshot(env: &SessionContext) -> Result<()> {
    let services = &env.services;
    let observer = &services.observer;
    let session = &env.session_id;
    let (snapshot, patch) = {
        let live = env.live.lock().await;
        let mut snapshot = observer.publish_live(&live)?;
        let patch = observer
            .timeline
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected(
                    "session timeline lock poisoned".to_owned(),
                )
            })?
            .publish_task_notices(
                &observer.session_cache,
                snapshot.status.clone(),
                snapshot.check_status.take(),
                snapshot.status_thoughts,
            )?;
        (snapshot, patch)
    };
    let mut events = vec![
        forge_protocol::message::SessionEvent::new(
            session.clone(),
            forge_protocol::contract::SessionEventName::SessionChanged,
            crate::session::notification::Notification::Session {
                snapshot: &snapshot,
            },
        )
        .expect("session notification is serializable"),
    ];
    events.extend(patch.document_event()?);
    services.publications.publish_batch(events)?;
    Ok(())
}

/// Publish committed internal input events without inventing a caller command identity.
fn publish_input_events(
    events: Vec<forge_protocol::message::SessionEvent>,
    services: &SessionServices,
    session: &str,
    input: &InputRevision,
    step: u64,
) {
    if let Err(error) = services.publications.publish_batch(events) {
        tracing::warn!(session, step, revision = input.revision, %error, "input publication failed");
    }
}

/// Publish an input queue change even when the request's caller disconnected.
fn publish_input_update(
    update: &crate::session::input::InputUpdate,
    services: &SessionServices,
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
/// rendered again.
pub(super) fn refresh_idle_status(
    live: &mut Session,
    services: &SessionServices,
    session: &str,
    step: u64,
    source: &str,
) {
    let published = live
        .refresh_idle_status()
        .and_then(|events| {
            if !events.is_empty() {
                services.publications.publish_batch(events)?;
            }
            Ok(())
        });
    if let Err(error) = published {
        tracing::warn!(session, step, source, %error, "idle status publication failed");
    }
}

/// Record session activity for snapshots and notify the attached view.
fn publish_activity(
    phase: super::ActivityPhase,
    foreground_id: Option<uuid::Uuid>,
    reason: Option<String>,
    services: &SessionServices,
) {
    let observer = &services.observer;
    let session = observer.session_id();
    let previous = observer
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
        crate::session::notification::Notification::Activity {
            runtime_epoch: observer.runtime_epoch(),
            activity: &activity,
        },
    )
    .expect("session notification is serializable");
    *observer
        .activity
        .write()
        .unwrap_or_else(std::sync::PoisonError::into_inner) = activity;
    services.publications.publish_refreshable(event);
}

/// Retain late cleanup facts and resources independently of the completed caller wait.
struct CollectedCancellation {
    command_id: CommandId,
    retained: StoppedWork,
    update: StopUpdate,
}

/// Flush transcript edits whose batching deadline has passed.
fn flush_visual_batch(services: &SessionServices, session: &str, step: u64) {
    if !services
        .publications
        .document_deadline()
        .is_some_and(|deadline| deadline <= tokio::time::Instant::now())
    {
        return;
    }
    let result = services
        .observer
        .timeline
        .lock()
        .map_err(|_| {
            crate::error::HarnessError::Rejected("session timeline lock poisoned".to_owned())
        })
        .and_then(|mut timeline| {
            services
                .publications
                .flush_document(&mut timeline, false)
        });
    if let Err(error) = result {
        tracing::warn!(session, step, %error, "document flush failed");
    }
}

/// Publish committed control observations without retaining the mutable session state guard.
fn publish_control<'a>(
    mut events: Vec<forge_protocol::message::SessionEvent>,
    input: impl IntoIterator<Item = &'a crate::session::input::InputUpdate>,
    services: &SessionServices,
    step: u64,
    command: &CommandId,
) {
    let session = services.observer.session_id();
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
    cleanup: Result<(), crate::session::provider::ProviderError>,
    catalog: Option<Box<crate::session::provider::ProviderSessionSettings>>,
    unpublished: Vec<crate::session::updates::SessionUpdate>,
    stop: Option<StopCollection>,
    /// Why a Stop's native interrupt did not settle, worded for the user.
    stop_failure: Option<(&'static str, String)>,
    stopped_settlement: Option<Arc<crate::session::provider::threads::SettlementCell>>,
}

/// Retain committed update payloads until publication storage accepts their ordered prefix.
#[derive(Default)]
struct DeferredPublications {
    updates: VecDeque<DeferredUpdate>,
    retry_at: Option<tokio::time::Instant>,
}

/// Preserve the original publication identity together with its deterministic encoded source.
struct DeferredUpdate {
    id: Option<String>,
    update: crate::session::updates::SessionUpdate,
    metadata_applied: bool,
}

/// Apply committed metadata and retain failed publication work instead of discarding its payload.
async fn publish_updates(
    deferred: &mut DeferredPublications,
    commands: &mut CommandQueue,
    updates: Vec<crate::session::updates::SessionUpdate>,
    services: &SessionServices,
    step: u64,
) {
    let session = services.observer.session_id();
    deferred
        .updates
        .extend(updates.into_iter().map(|update| DeferredUpdate {
            id: None,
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
    for _ in 0..EVENT_BUDGET {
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
                services.observer.input.changed.notify_one();
            }
            if let crate::session::updates::SessionUpdate::Configuration {
                catalog,
                ..
            } = &*update
            {
                services.provider.publish(catalog.as_ref().clone()).await;
            }
            *metadata_applied = true;
        }
        if update.is_observation() {
            match crate::session::updates::encode_session_event(session, update) {
                Ok(event) => services.publications.publish_refreshable(event),
                Err(error) => {
                    tracing::warn!(session, step, %error, "session observation encoding failed");
                }
            }
            deferred.updates.pop_front();
            continue;
        }
        let publication = (|| {
            let event = crate::session::updates::encode_session_event(session, update)?;
            services.publications.publish_once(
                super::publication::PublicationOrigin::DeferredUpdate(
                    id.get_or_insert_with(|| uuid::Uuid::new_v4().to_string()).clone(),
                ),
                event,
            )?;
            // A document wake has no sequence and no retained row to report.
            Ok::<(), crate::error::HarnessError>(())
        })();
        if publication.is_err() {
            commands.retention_failed(session, step);
            services.provider_slot.close();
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

/// Retain the session event even when the editor cannot receive it immediately.
fn retain_publication(
    event: forge_protocol::message::SessionEvent,
    services: &SessionServices,
    session: &str,
    step: u64,
) -> Result<(), super::publication::PublicationError> {
    let Some(publication) = services.publications.publish(event)? else {
        return Ok(());
    };
    tracing::debug!(session, step, sequence = publication.sequence().get(), state = ?publication.state(), event = %publication.event().event, "retained publication");
    Ok(())
}


/// Collect a stopped turn in a task. A panic leaves the provider result unknown,
/// so the session must restart the provider.
fn stop_collect_spawn(
    running_stops: &mut JoinSet<CollectedCancellation>,
    command_id: CommandId,
    mut retained: StoppedWork,
    services: &SessionServices,
) {
    let resources = services.stop_resources();
    running_stops.spawn(async move {
        let outcome = std::panic::AssertUnwindSafe(retained.collect(&resources))
            .catch_unwind()
            .await
            .unwrap_or(Err(
                crate::session::provider::ProviderError::MutationUnconfirmed,
            ));
        CollectedCancellation {
            command_id,
            retained,
            update: StopUpdate::Native(outcome),
        }
    });
}

/// Reject a queued turn when the session can no longer start it.
fn staged_turn_reject(
    staged_turn: &mut Option<QueuedTurn>,
    reason: &'static str,
    session: &str,
    step: u64,
) {
    if let Some(queued) = staged_turn.take() {
        notify(
            queued.reply,
            queued.id,
            Err(crate::error::HarnessError::Rejected((reason).to_string())),
            session,
            step,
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
    reply: TurnReply,
    id: uuid::Uuid,
    outcome: Result<ForegroundResult>,
    session_id: &str,
    step: u64,
) {
    let settled = outcome.is_ok();
    let response_succeeded = outcome
        .as_ref()
        .is_ok_and(|result| result.response.is_ok());
    let answered = match reply {
        TurnReply::Caller(reply) => reply.send(outcome).is_ok(),
        TurnReply::Retained { publications } => {
            if let Ok(result) = outcome
                && let Err(error) = publications.publish_batch(result.event)
            {
                tracing::warn!(session_id, step, %id, %error, "failed to publish turn events");
            }
            true
        }
        TurnReply::Notified => false,
    };
    tracing::debug!(session_id, step, %id, settled, response_succeeded, answered, "turn finished");
}
