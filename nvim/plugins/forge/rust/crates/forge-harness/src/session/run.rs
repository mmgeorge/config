//! Run a session's commands, turns, and retained work.

use std::{
    collections::{HashMap, VecDeque},
    ops::ControlFlow,
    sync::Arc,
};

use crate::error::Result;
use futures_util::FutureExt;
use tokio::sync::{Mutex, mpsc, oneshot, watch};
use tokio::task::JoinSet;

use super::active_command::{ActiveCommand, CommandEvent};
use super::command::{
    Command, CommandError, CommandId, CommandOutcome, CommandRequest, ConfigurationError,
    ExecuteCommandError, InputId, InputRevision,
};
use super::failure::{OperationError, StopError};
use super::input::send::{
    InputCleanup, InputSendEvent, InputSendProgress, InputSend, SteeringRoute,
};
use super::input::submissions::{InputOutcome, InputSubmissions, SubmissionUpdate};
use super::native_command::NativeCommandProgress;
use super::recovery::{BlockReason, Recovery};
use super::rollback_run::{RollbackProgress, RollbackRecovery};
use super::services::SessionServices;
use super::task_command::TaskCommandProgress;
use super::exchange_stop::{StoppedWork, TurnStatus};
use crate::session::input::{ScheduleError, ScheduleResult};
use crate::session::provider::ThreadScope;
use crate::session::{
    ExchangeAction, ExchangeResult, ExchangeEvent, Session,
    InputRequest,
};

mod scheduled_input;
use scheduled_input::{ScheduledInput, PromptSend, drain_stop_events};
use super::exchange::jobs::{ExchangeJobs, ExchangeProgress, ExchangeWake};
mod stop_provider;
use stop_provider::{StopCleanupMode, StopResult, stop_request};
mod scheduling;
mod approval_timeout;
mod editor_updates;
use editor_updates::flush_visual_batch;
mod events;
mod handlers;
mod messages;
mod step;
mod stop;
mod storage_failure;
mod wake;
use super::session_queue::{
    SESSION_QUEUE_CAPACITY, SessionEvent, SessionQueue, ProviderEventError,
};
use super::shutdown::SessionShutdown;
use step::StepGate;

const EVENT_BUDGET: usize = 32;
const SESSION_FAILED: &str =
    "Session execution failed. Select the session in /sessions and press Enter to reopen it.";

#[derive(Debug, PartialEq, Eq)]
enum ProviderState {
    /// Execution may start.
    Ready,
    /// A stop is collecting native and host work; execution reopens when it proves the provider
    /// idle, or the provider restarts when it cannot.
    Stopping,
    /// Explicit Stop committed. The retired provider still owns cleanup and replacement.
    Retiring,
    /// The provider is restarting after a failure left its state unknown.
    Restarting,
    /// Storage or provider restart failed. The session must be reopened.
    Failed(String),
}

impl ProviderState {
    fn failure_reason(&self) -> Option<&str> {
        match self {
            Self::Failed(reason) => Some(reason),
            Self::Ready | Self::Stopping | Self::Retiring | Self::Restarting => None,
        }
    }
}

/// Mutable work scheduled for one session, confined to its update loop.
struct SessionLoop {
    queue: SessionQueue,
    /// The next turn holds its provider permit while waiting to start.
    queued_input: Option<ScheduledInput>,
    /// The active provider turn.
    scheduled_input: Option<ScheduledInput>,
    /// The single caller command the session is executing.
    command: Option<ActiveCommand>,
    /// Wakes the session when a write-behind save fails anywhere in the state root.
    history_failures: watch::Receiver<u64>,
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
    /// Check requests waiting for the provider turn to start.
    pending_checks: VecDeque<crate::session::checks::tool_runs::CheckRequest>,
    /// Checks and edits can finish after the turn that requested them.
    session_update_sink: crate::session::updates::SessionUpdateSink,
    /// Updates from work that outlives a single turn.
    session_updates: crate::session::updates::SessionUpdateStream,
    provider_state: ProviderState,
    configuration_attempt: Option<ConfigurationAttempt>,
    deferred_configuration: Option<DeferredConfiguration>,
    /// Exchange to close when a failed restart leaves no turn to resume it.
    failed_restart: Option<FailedRestart>,
    /// Input requests and the provider responses they are waiting for.
    inputs: Inputs,
    question_inputs: super::question_input::QuestionInputs,
    question_waits: super::questions::QuestionWaits,
    question_tools: VecDeque<super::question_event::QuestionTool>,
    pending_approval_timeout: Option<u64>,
    /// Replacement work for the selected provider binding.
    restart: super::provider::recovery::ProviderRecovery,
    reconnect_requests:
        VecDeque<oneshot::Sender<Result<super::ReconnectSnapshot, super::ReconnectError>>>,
}

/// Own the background jobs whose results the session must collect before it restarts the provider
/// or shuts down.
#[derive(Default)]
struct RunningTasks {
    /// Collection jobs for turns that failed.
    failed_turns: JoinSet<CleanupResult>,
    /// Native collection and host drain jobs for command stops.
    stops: JoinSet<CollectedCancellation>,
    /// Recovery jobs for rollback commands.
    rollbacks: JoinSet<(CommandId, RollbackRecovery)>,
    /// Native collection and host drain jobs for input stops.
    input_stops: JoinSet<CollectedInput>,
}

impl RunningTasks {
    /// Collect a stopped turn in a task. A panic leaves the provider result unknown,
    /// so the session must restart the provider.
    fn collect_stop(
        &mut self,
        command_id: CommandId,
        mut retained: StoppedWork,
        services: &SessionServices,
    ) {
        let resources = services.stop_resources();
        self.stops.spawn(async move {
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
}

/// Record work whose failure left provider state unknown, while the restart that replaces its
/// provider generation runs.
enum FailedWork {
    /// An idle stream closed without invalidating any queued prompt.
    StreamClosed,
    /// A failed turn's collected runtime, kept so its native handles outlive the old generation.
    Turn(Box<ScheduledInput>),
    /// A stop that could not prove the provider idle, or a collection task that ended without
    /// reporting its result.
    Unknown,
}

/// Resources shared with operations that can outlive an individual turn.
struct SessionContext {
    live: Arc<Mutex<Session>>,
    session_id: String,
    services: Arc<SessionServices>,
}

impl Drop for SessionContext {
    fn drop(&mut self) {
        // A registry handle can outlive the loop, including when its task is aborted.
        self.services.editor.close();
    }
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
            queued_input: None,
            scheduled_input: None,
            command: None,
            history_failures: services.history.failed(),
            tasks: RunningTasks::default(),
            retained_inputs: Vec::new(),
            retained_cancellation: None,
            retained_rollbacks: Vec::new(),
            failed_work: None,
            steering_ready: None,
            shutdown: None,
            pending_wake: None,
            question_changes: services.view.questions.changed.subscribe(),
            check_events,
            check_runs: crate::session::checks::tool_runs::ToolCheckRuns::new(
                services.view.check_runner.clone(),
                session_update_sink.clone(),
            ),
            session_update_sink,
            session_updates,
            pending_checks: VecDeque::new(),
            provider_state: ProviderState::Ready,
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
            question_waits: super::questions::QuestionWaits::default(),
            question_tools: VecDeque::new(),
            pending_approval_timeout: None,
            restart: Default::default(),
            reconnect_requests: VecDeque::new(),
        };
        if let Err(error) = services
            .view
            .check_runner
            .install_routes(check_sender, services.editor.clone())
        {
            session.fail_startup(&services, "Register check commands", &error);
        }
        let context = SessionContext {
            live,
            session_id: services.view.session_id().to_owned(),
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
                if let Err(error) = services.editor.send_input_update(&update) {
                    tracing::warn!(session_id, step, %error, "could not send input queue change");
                }
            }
            Ok(None) => {}
            Err(error) => {
                self.fail_startup(services, "Restore task input", &error);
            }
        }
        match super::task_input::retire_queue_copies(services) {
            Ok(Some(update)) => {
                if let Err(error) = services.editor.send_input_update(&update) {
                    tracing::warn!(session_id, step, %error, "could not send input queue change");
                }
            }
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
            let had_request = self.scheduled_input.is_some();
            let received = self
                .receive_events(env, step, continuing_ready_events)
                .await;
            flush_visual_batch(services, session_id, step);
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
            if ready_wake.is_none() {
                self.restart_provider(env, step).await;
                self.start_command(env, step, command_at_step_entry)
                    .await;
                // A compaction that has just become active is recorded before anything else
                // in this step can yield, so a status read after its start sees it waiting.
                self.show_pending_compaction(env, step).await;
                self.start_question_tools(env);
                self.start_checks(env, &mut waiting_for_state);
                if let Err(error) = self.start_approval_timeout(env, step, &mut waiting_for_state).await {
                    tracing::warn!(session = %env.session_id, step, %error, "could not start approval timeout turn");
                }
                self.retry_configuration(env, step, &mut waiting_for_state).await;
                self.advance_turn(env, step, had_request)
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
                    services.view.input.changed.notify_one();
                }
                tokio::task::yield_now().await;
            }
            if !continuing_ready_events {
                return ControlFlow::Continue(());
            }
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
                        Ok(live) => live.snapshot_and_cache_metadata(super::view::SnapshotSource::ClientState),
                        Err(_) => capture_services.view.client_snapshot(),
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
                Err(super::ReconnectError::Editor(
                    super::editor::EditorError::OutputBusy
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
    fn stage_question_tool(&mut self, request: super::question_event::QuestionTool) {
        if self.question_tools.len() >= SESSION_QUEUE_CAPACITY {
            request.reject();
        } else {
            self.question_tools.push_back(request);
        }
    }

    /// Pause execution admission while a stop collects its work.
    ///
    /// A restart already holds admission, and a failed session stays closed.
    fn begin_stop(&mut self, services: &SessionServices) {
        services.provider_slot.pause();
        if self.provider_state == ProviderState::Ready {
            self.provider_state = ProviderState::Stopping;
        }
    }

    /// Fence execution after Stop without keeping the retired work visible as busy.
    fn retire_provider(&mut self, services: &SessionServices) {
        services.provider_slot.pause();
        self.provider_state = ProviderState::Retiring;
    }

    /// Pause execution admission while the provider restarts.
    fn begin_restart(&mut self, services: &SessionServices) {
        services.provider_slot.pause();
        if !matches!(
            self.provider_state,
            ProviderState::Failed(_) | ProviderState::Retiring
        ) {
            self.provider_state = ProviderState::Restarting;
        }
    }

    /// Resume execution after a stop proved the provider idle or a restart succeeded.
    fn resume_provider(&mut self, services: &SessionServices) {
        if matches!(self.provider_state, ProviderState::Failed(_)) {
            return;
        }
        self.provider_state = ProviderState::Ready;
        services.provider_slot.resume();
        services.view.input.changed.notify_one();
    }

    /// Close execution for the session's lifetime.
    fn fail_session(&mut self, services: &SessionServices, reason: impl Into<String>) {
        services.provider_slot.close();
        if !matches!(self.provider_state, ProviderState::Failed(_)) {
            self.provider_state = ProviderState::Failed(reason.into());
        }
    }

    /// Preserve the first startup failure for UI status and rejected commands.
    fn fail_startup(
        &mut self,
        services: &SessionServices,
        stage: &str,
        error: &crate::error::HarnessError,
    ) {
        self.fail_session(services, format!("{stage}: {}", error.display_message()));
    }
}

enum InputSendTarget {
    Prompt,
    Steering(InputId),
}

#[allow(
    clippy::large_enum_variant,
    reason = "Each driver step consumes a single wake directly from the select loop without allocating another envelope."
)]
enum Wake {
    Recheck,
    Restart(super::provider::recovery::RecoveryEvent),
    SessionUpdate(Box<crate::session::updates::SessionUpdate>),
    ShutdownRetry,
    Shutdown(super::shutdown::ShutdownEvent),
    CheckEvent(Option<crate::session::checks::tool_runs::CheckRequest>),
    CheckCollected(Option<crate::session::checks::tool_runs::CheckRunResult>),
    InputSend(InputSendTarget, InputSendEvent),
    InputCollected(Option<Result<CollectedInput, tokio::task::JoinError>>),
    Submission(SubmissionUpdate),
    Event(Box<Option<SessionEvent>>),
    Exchange(ExchangeWake),
    PromptSendResult(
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
    CleanupResult(Option<Result<CleanupResult, tokio::task::JoinError>>),
}

/// Report whether the session finishes this step or restarts it without the step tail.
enum WakeEnd {
    /// Run the step tail: notify input admission and yield.
    Finished,
    /// Start the next step immediately.
    RestartStep,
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

/// Retain late cleanup facts and resources independently of the completed caller wait.
struct CollectedCancellation {
    command_id: CommandId,
    retained: StoppedWork,
    update: StopUpdate,
}

struct CleanupResult {
    recovery: Recovery,
    runtime: Option<ScheduledInput>,
    original: crate::error::HarnessError,
    cleanup: Result<(), crate::session::provider::ProviderError>,
    catalog: Option<Box<crate::session::provider::ProviderSessionSettings>>,
    updates: Vec<crate::session::updates::SessionUpdate>,
    stop: Option<StopResult>,
    /// Why a Stop's native interrupt did not settle, worded for the user.
    stop_failure: Option<(&'static str, String)>,
}
