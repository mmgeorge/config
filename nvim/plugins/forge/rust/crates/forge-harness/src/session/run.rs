//! Run a session's commands, turns, and retained work.

use {
  super::{
    active_command::{ActiveCommand, CommandEvent},
    command::{
      Command, CommandError, CommandId, CommandOutcome, CommandRequest, ConfigurationError,
      ExecuteCommandError, InputId, InputRevision,
    },
    error::{OperationError, StopError},
    input::{
      send::{InputCleanup, InputSend, InputSendEvent, InputSendProgress, SteeringRoute},
      submissions::{InputOutcome, InputSubmissions, SubmissionUpdate},
    },
    recovery::{BlockReason, RecoveryAction},
    task_command::TaskCommandProgress,
    turn_stop::{StoppedWork, TurnStatus},
    SessionState,
  },
  crate::{
    error::Result,
    session::{
      ExchangeAction, ExchangeEvent, ExchangeResult, InputRequest, Execution,
      input::ScheduleError,
    },
  },
  futures_util::FutureExt,
  std::{
    collections::{HashMap, VecDeque},
    ops::ControlFlow,
    sync::Arc,
  },
  tokio::sync::{mpsc, oneshot, watch},
};

mod running_input;
use {
  super::exchange::{
    QueuedTurn,
    jobs::{ExchangeJobs, ExchangeProgress, ExchangeWake},
  },
  running_input::{RunningInput, queue_stop_events},
};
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
use {
  super::{
    command_queue::CommandQueue,
    session_queue::{SESSION_QUEUE_CAPACITY, SessionEvent},
    shutdown::SessionShutdown,
  },
  checks::CheckWork,
  cleanup::{
    CleanupJobs, EndedInput, FailedRestart, FinishedCleanup, StoppedCommand, StoppedInput,
  },
  ended_input::{InputEnd, finish_ended_input},
  provider::{FailedWork, ProviderConnection, ProviderState},
  questions::QuestionWork,
};

const EVENT_BUDGET: usize = 32;
const SESSION_FAILED: &str =
  "Session execution failed. Select the session in /sessions and press Enter to reopen it.";

/// Mutable work scheduled for one session, confined to its update loop.
struct SessionLoop {
  live: Execution,
  receiver: mpsc::Receiver<SessionEvent>,
  /// Buffered events and outstanding permits have drained after closure.
  drained: bool,
  shutdown_retry: Arc<tokio::sync::Notify>,
  commands: CommandQueue,
  /// Submit internal commands without extending the sender lifetime.
  inbox: mpsc::WeakSender<SessionEvent>,
  /// The next turn holds its provider permit while waiting to start.
  queued_turn: Option<QueuedTurn>,
  /// The active provider turn.
  running_input: Option<RunningInput>,
  /// The single caller command the session is executing.
  command: Option<ActiveCommand>,
  /// Wakes the session when a write-behind save fails anywhere in the state
  /// root.
  history_failures: watch::Receiver<u64>,
  /// Background jobs that must finish before a restart or shutdown.
  cleanup: CleanupJobs,
  provider: ProviderConnection,
  reopen_thread: super::provider_lifecycle::OpenProviderThread,
  questions: QuestionWork,
  checks: CheckWork,
  settings_retry: SettingsRetry,
  /// Input requests and the provider responses they are waiting for.
  inputs: Inputs,
  /// Shutdown progress after the session queue closes.
  shutdown: Option<SessionShutdown>,
  /// A wake selected in one pass and applied on the next.
  pending_wake: Option<Wake>,
  /// Updates from work that outlives a single turn.
  session_updates: crate::session::updates::SessionUpdateStream,
  reconnect_requests: VecDeque<super::ReconnectRequest>,
}

impl SessionLoop {
  /// Process commands and provider events until shutdown finishes.
  async fn process(mut self) {
    let env = self.live.state.clone();
    let mut step = 0_u64;
    loop {
      step = step.checked_add(1).expect("session update step exhausted");
      if self.update(&env, step).await.is_break() {
        return;
      }
    }
  }

  /// Apply intake and ready wakes in order until the next numbered step can
  /// start.
  async fn update(&mut self, env: &SessionState, step: u64) -> ControlFlow<()> {
    let session_id = env.session_id();
    let command_at_step_entry = self.command.is_some();
    let mut event_budget = EVENT_BUDGET;
    loop {
      step::begin(self, env, step);
      let had_request = self.running_input.is_some();
      let received = step::receive_events(self, env, step, event_budget < EVENT_BUDGET).await;
      flush_visual_batch(env, session_id, step);
      storage_failure::handle(self, env, step).await;
      step::deliver_updates(self, env, step);
      // Apply requests already in the queue before polling more ready events.
      // A new request waits only for the event currently being applied.
      let budget = if received { 0 } else { event_budget };
      let ready = wake::take_ready(self, env, budget).await;
      if ready.is_none() {
        self.advance(env, step, command_at_step_entry, had_request).await;
      }
      // A stopped turn must still drain its running jobs.
      if let Some(turn) = self.running_input.as_mut() {
        turn.start_cleanup_jobs();
      }
      let Some(wake) = ready
      else {
        return step::finish(self, env, step).await;
      };
      let continue_batch = self.receiver.is_empty();
      let command_wake = matches!(&wake, Wake::Command(_));
      let wake_end = wake::handle(self, env, step, wake).await;
      // Admission, an attempt's start, and a command's end all arrive as wakes.
      step::show_pending_compaction(self, env, step);
      if matches!(wake_end, WakeEnd::Finished) {
        if command_wake {
          env.inputs.changed.notify_one();
        }
        tokio::task::yield_now().await;
      }
      if !continue_batch {
        return ControlFlow::Continue(());
      }
      event_budget = event_budget.saturating_sub(1);
    }
  }

  /// Start work in admission order once earlier requests and completions have
  /// been applied.
  async fn advance(
    &mut self,
    env: &SessionState,
    step: u64,
    command_at_step_entry: bool,
    had_request: bool,
  ) {
    step::restart_provider(self, env, step);
    step::start_command(self, env, step, command_at_step_entry).await;
    // A compaction that has just become active is recorded before anything else
    // in this step can yield, so a status read after its start sees it waiting.
    step::show_pending_compaction(self, env, step);
    step::start_question_tools(self, env);
    handlers::checks::start_checks(self, env);
    if let Err(error) = approval_timeout::start(self, env, step).await {
      tracing::warn!(session = %env.session_id(), step, %error, "could not start approval timeout turn");
    }
    step::retry_configuration(self, env, step);
    input_delivery::deliver(self, env, step);
    step::advance_turn(self, env, step, had_request);
    step::close_interrupted_turn(self, env, step);
    if let Err(error) = handlers::checks::send_pending_check_result(self, env, step) {
      tracing::debug!(session = %env.session_id(), step, %error, "could not send check result");
    }
  }

  /// Wait for earlier editor updates before serving a reconnect snapshot.
  fn advance_reconnect(&mut self, env: &SessionState) {
    while let Some(request) = self.reconnect_requests.pop_front() {
      if request.completion.is_closed() {
        continue;
      }
      if self.receiver.is_closed() {
        let _ = request.completion.send(Err(super::ReconnectError::SessionClosed));
        continue;
      }
      // Capture the current execution metadata before later events can run.
      let waiting = env.output.reconnect(request, |cursor| {
        crate::history::writer::off_worker(|| {
          super::reconnect::capture(self.live.snapshot(), &env.inputs, cursor)
        })
      });
      if let Some(request) = waiting {
        self.reconnect_requests.push_front(request);
      }
      return;
    }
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

/// Independently schedule the opening prompt, steering sends and provider
/// acceptance.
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
  fn ready(&self, env: &SessionState) -> bool {
    self.delivery == InputDelivery::Ready
      && env.inputs.can_deliver()
      && !env.provider_slot.is_closed()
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
      },
    }
  }
}

/// Settings the provider refused during a turn, sent again once it can take
/// them.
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

/// Bind check requests before exposing the session and spawn the single update
/// loop.
pub(crate) fn start(
  receiver: mpsc::Receiver<SessionEvent>,
  inbox: mpsc::WeakSender<SessionEvent>,
  shutdown_retry: Arc<tokio::sync::Notify>,
  live: Execution,
  session_updates: super::updates::SessionUpdateStream,
  reopen_thread: super::provider_lifecycle::OpenProviderThread,
) -> Result<tokio::task::JoinHandle<()>> {
  let env = live.state.clone();
  let checks = &env.checks;
  let (check_sender, check_events) = crate::session::checks::tool_runs::CheckRequests::channel();
  let session = SessionLoop {
    live,
    receiver,
    drained: false,
    shutdown_retry,
    commands: CommandQueue::new(env.commands.clone(), env.output.clone()),
    inbox,
    queued_turn: None,
    running_input: None,
    command: None,
    history_failures: env.history.failed(),
    cleanup: CleanupJobs::default(),
    provider: ProviderConnection::default(),
    reopen_thread,
    questions: QuestionWork::new(&env.questions),
    checks: CheckWork::new(check_events, checks.clone()),
    settings_retry: SettingsRetry::default(),
    shutdown: None,
    pending_wake: None,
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
  checks.install_routes(check_sender)?;
  Ok(tokio::spawn(session.process()))
}

impl Drop for SessionLoop {
  fn drop(&mut self) {
    self.live.state.lsp.revoke();
    self.live.state.output.close();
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

/// Report whether the session finishes this step or restarts it without the
/// step tail.
enum WakeEnd {
  /// Run the step tail: notify input admission and yield.
  Finished,
  /// Start the next step immediately.
  RestartStep,
}
