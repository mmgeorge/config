//! Run a session's commands, turns, and retained work.

use std::{
    collections::{HashMap, VecDeque},
    ops::ControlFlow,
    sync::Arc,
};

use crate::error::Result;
use futures_util::FutureExt;
use tokio::sync::{Mutex, mpsc, oneshot, watch};

use super::active_command::{ActiveCommand, CommandEvent};
use super::command::{
    Command, CommandError, CommandId, CommandOutcome, CommandRequest, ConfigurationError,
    ExecuteCommandError, InputId, InputRevision,
};
use super::error::{OperationError, StopError};
use super::recovery::{BlockReason, RecoveryAction};
use super::input::send::{
    InputCleanup, InputSend, InputSendEvent, InputSendProgress, SteeringRoute,
};
use super::input::submissions::{InputOutcome, InputSubmissions, SubmissionUpdate};
use super::services::SessionServices;
use super::task_command::TaskCommandProgress;
use super::turn_stop::{StoppedWork, TurnStatus};
use crate::session::input::ScheduleError;
use crate::session::{ExchangeAction, ExchangeEvent, ExchangeResult, InputRequest, Session};

mod running_input;
use super::exchange::jobs::{ExchangeJobs, ExchangeProgress, ExchangeWake};
use super::exchange::QueuedTurn;
use running_input::{RunningInput, queue_stop_events};
mod approval_timeout;
mod checks;
mod cleanup;
mod editor_updates;
mod ended_input;
mod provider;
mod questions;
mod scheduling;
use editor_updates::flush_visual_batch;
mod events;
mod handlers;
mod input_delivery;
mod messages;
mod step;
mod stop;
mod storage_failure;
mod wake;
use super::session_queue::{SESSION_QUEUE_CAPACITY, SessionEvent, SessionQueue};
use super::shutdown::SessionShutdown;
use checks::CheckWork;
use cleanup::{
    CleanupJobs, EndedInput, FailedRestart, FinishedCleanup, StoppedCommand, StoppedInput,
};
use ended_input::{InputEnd, finish_ended_input};
use provider::{FailedWork, ProviderConnection, ProviderState};
use questions::QuestionWork;

const EVENT_BUDGET: usize = 32;
const SESSION_FAILED: &str =
    "Session execution failed. Select the session in /sessions and press Enter to reopen it.";

/// Mutable work scheduled for one session, confined to its update loop.
struct SessionLoop {
    queue: SessionQueue,
    /// The next turn holds its provider permit while waiting to start.
    queued_turn: Option<QueuedTurn>,
    /// The active provider turn.
    running_input: Option<RunningInput>,
    /// The single caller command the session is executing.
    command: Option<ActiveCommand>,
    /// Wakes the session when a write-behind save fails anywhere in the state root.
    history_failures: watch::Receiver<u64>,
    /// Background jobs that must finish before a restart or shutdown.
    cleanup: CleanupJobs,
    provider: ProviderConnection,
    questions: QuestionWork,
    checks: CheckWork,
    settings_retry: SettingsRetry,
    /// Input requests and the provider responses they are waiting for.
    inputs: Inputs,
    /// Shutdown progress after the session queue closes.
    shutdown: Option<SessionShutdown>,
    /// A wake selected in one pass and applied on the next.
    pending_wake: Option<Wake>,
    /// Checks and edits can finish after the turn that requested them.
    session_update_sink: crate::session::updates::SessionUpdateSink,
    /// Updates from work that outlives a single turn.
    session_updates: crate::session::updates::SessionUpdateStream,
    reconnect_requests:
        VecDeque<oneshot::Sender<Result<super::ReconnectSnapshot, super::ReconnectError>>>,
}

impl SessionLoop {
    /// Process commands and provider events until shutdown finishes.
    async fn process(mut self, env: SessionContext) {
        let SessionContext {
            session_id,
            services,
            ..
        } = &env;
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
        loop {
            step = step.checked_add(1).expect("session update step exhausted");
            if self.update(&env, step).await.is_break() {
                return;
            }
        }
    }

    /// Apply intake and ready wakes in order until the next numbered step can start.
    async fn update(&mut self, env: &SessionContext, step: u64) -> ControlFlow<()> {
        let SessionContext {
            session_id,
            services,
            ..
        } = env;
        let command_at_step_entry = self.command.is_some();
        let mut event_budget = EVENT_BUDGET;
        loop {
            step::begin(self, env, step);
            let had_request = self.running_input.is_some();
            let received = step::receive_events(self, env, step, event_budget < EVENT_BUDGET)
                .await;
            flush_visual_batch(services, session_id, step);
            storage_failure::handle(self, env, step).await;
            step::deliver_updates(self, env, step).await;
            // Apply requests already in the queue before polling more ready events.
            // A new request waits only for the event currently being applied.
            let budget = if received { 0 } else { event_budget };
            let ready = wake::take_ready(self, env, budget).await;
            let waiting_for_state = if ready.is_none() {
                self.advance(env, step, command_at_step_entry, had_request).await
            } else {
                false
            };
            // A stopped turn must still drain its running jobs.
            if let Some(turn) = self.running_input.as_mut() {
                turn.start_cleanup_jobs();
            }
            let Some(wake) = ready else {
                return step::finish(self, env, step, waiting_for_state).await;
            };
            let continue_batch = self.queue.receiver.is_empty();
            let command_wake = matches!(&wake, Wake::Command(_));
            let wake_end = wake::handle(self, env, step, wake).await;
            // Admission, an attempt's start, and a command's end all arrive as wakes.
            step::show_pending_compaction(self, env, step).await;
            if matches!(wake_end, WakeEnd::Finished) {
                if command_wake {
                    services.view.input.changed.notify_one();
                }
                tokio::task::yield_now().await;
            }
            if !continue_batch {
                return ControlFlow::Continue(());
            }
            event_budget = event_budget.saturating_sub(1);
        }
    }

    /// Start work in admission order once earlier requests and completions have been applied.
    async fn advance(&mut self, env: &SessionContext, step: u64, command_at_step_entry: bool, had_request: bool) -> bool {
        let mut waiting_for_state = false;
        step::restart_provider(self, env, step).await;
        step::start_command(self, env, step, command_at_step_entry).await;
        // A compaction that has just become active is recorded before anything else
        // in this step can yield, so a status read after its start sees it waiting.
        step::show_pending_compaction(self, env, step).await;
        step::start_question_tools(self, env);
        handlers::checks::start_checks(self, env, &mut waiting_for_state);
        if let Err(error) = approval_timeout::start(self, env, step, &mut waiting_for_state)
            .await
        {
            tracing::warn!(session = %env.session_id, step, %error, "could not start approval timeout turn");
        }
        step::retry_configuration(self, env, step, &mut waiting_for_state)
            .await;
        input_delivery::deliver(self, env, step).await;
        step::advance_turn(self, env, step, had_request).await;
        step::close_interrupted_turn(self, env, step).await;
        if let Err(error) = handlers::checks::send_pending_check_result(self, env, step).await {
            tracing::debug!(session = %env.session_id, step, %error, "could not send check result");
        }
        waiting_for_state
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
                        Ok(live) => live.snapshot(),
                        Err(_) => capture_services.view.snapshot(),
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

    /// Preserve the first startup failure for UI status and rejected commands.
    fn fail_startup(
        &mut self,
        services: &SessionServices,
        stage: &str,
        error: &crate::error::HarnessError,
    ) {
        self.provider
            .fail(services, format!("{stage}: {}", error.display_message()));
    }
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

/// Identify what can unblock the next input selection.
#[derive(Clone, Copy, PartialEq, Eq)]
enum InputDelivery {
    Ready,
    /// A fork can release the provider without publishing a session event.
    WaitForTurn,
    WaitForChange,
}

/// Independently schedule the opening prompt, steering sends and provider acceptance.
struct Inputs {
    /// Opening prompt being prepared or sent.
    prompt: Option<InputSend>,
    /// Steering sends indexed by the exact input identity.
    steering: HashMap<InputId, InputSend>,
    /// A steering event that became ready while the session polled ahead.
    steering_ready: Option<(InputId, InputSendEvent)>,
    /// FIFO order for this session's steering sends.
    order: Arc<tokio::sync::Semaphore>,
    /// Provider acceptances waiting to be recorded.
    submissions: InputSubmissions,
    delivery: InputDelivery,
    /// Finished plan approval that the editor has already been told about.
    reported_acceptance: Option<CommandId>,
}

impl Inputs {
    /// Check whether a change has arrived that delivery has not looked at yet.
    fn ready(&self, services: &SessionServices) -> bool {
        self.delivery == InputDelivery::Ready
            && services.view.input.can_deliver()
            && !services.provider_slot.is_closed()
    }

    fn steering_permit(&self, input: &InputId) -> Option<tokio::sync::OwnedSemaphorePermit> {
        if self.steering.len() >= crate::session::provider::SteeringLane::CAPACITY
            || self.steering.contains_key(input)
        {
            return None;
        }
        self.order.clone().try_acquire_owned().ok()
    }

    fn active(&self) -> bool {
        self.prompt.is_some() || !self.steering.is_empty()
    }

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

/// Settings the provider refused during a turn, sent again once it can take them.
#[derive(Default)]
struct SettingsRetry {
    /// What the provider could change when the latest settings command started.
    attempted: Option<crate::session::provider::threads::NativeAvailability>,
    refused: Option<RefusedSettings>,
}

struct RefusedSettings {
    patch: Box<super::command::SessionConfigurationPatch>,
    /// Retry only after the provider reports a different availability.
    after: Option<crate::session::provider::threads::NativeAvailability>,
}

/// Bind check requests before exposing the session and spawn the single update loop.
pub(crate) fn start(
    live: Arc<Mutex<Session>>,
    queue: SessionQueue,
    services: Arc<SessionServices>,
) -> tokio::task::JoinHandle<()> {
    let (check_sender, check_events) =
        crate::session::checks::tool_runs::CheckRequests::channel();
    let (session_update_sink, session_updates) = crate::session::updates::channel();
    let mut session = SessionLoop {
        queue,
        queued_turn: None,
        running_input: None,
        command: None,
        history_failures: services.history.failed(),
        cleanup: CleanupJobs::default(),
        provider: ProviderConnection::default(),
        questions: QuestionWork::new(&services),
        checks: CheckWork::new(check_events, &services),
        settings_retry: SettingsRetry::default(),
        shutdown: None,
        pending_wake: None,
        session_update_sink,
        session_updates,
        inputs: Inputs {
            prompt: None,
            steering: HashMap::new(),
            steering_ready: None,
            order: Arc::new(tokio::sync::Semaphore::new(1)),
            submissions: InputSubmissions::default(),
            delivery: InputDelivery::Ready,
            reported_acceptance: None,
        },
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
    Submission(SubmissionUpdate),
    /// Queued input may have become deliverable.
    InputChanged,
    /// Provider events arrived outside a turn, or their queue closed.
    ProviderEvents(Result<()>),
    Event(Box<Option<SessionEvent>>),
    Exchange(ExchangeWake),
    /// The provider confirmed the prompt's send, or lost it.
    PromptSendResult(uuid::Uuid),
    Command(CommandEvent),
    Cleanup(FinishedCleanup),
}

/// Report whether the session finishes this step or restarts it without the step tail.
enum WakeEnd {
    /// Run the step tail: notify input admission and yield.
    Finished,
    /// Start the next step immediately.
    RestartStep,
}
