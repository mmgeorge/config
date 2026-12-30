//! Retain and send ordered session events through the attached connection.

mod document;
mod questions;

use {
  self::{
    document::{DOCUMENT_WAKE, DocumentChange, DocumentUpdates},
    questions::QuestionEvents,
  },
  super::{
    checks::CheckEvent,
    event::ProviderDiagnostic,
    input::InputUpdate,
    questions::QuestionEvent,
    reconnect::{ReconnectError, ReconnectRequest},
    timeline::{SessionTimeline, TimelineChange},
    updates::{OutputUpdate, RefreshKey, SessionUpdate},
  },
  crate::protocol::input::EventCursor,
  forge_protocol::{CommandOutput, contract::SessionEventName, message::SessionEvent, outbound},
  futures_util::future::BoxFuture,
  std::{
    collections::{BTreeMap, VecDeque},
    future::poll_fn,
    sync::{
      Mutex, MutexGuard,
      atomic::{AtomicBool, AtomicU64, Ordering},
    },
    task::Poll,
    time::Duration,
  },
  tokio::{
    sync::{Notify, mpsc::error::TrySendError},
    time::Instant,
  },
  tracing::Instrument,
  uuid::Uuid,
};

const RECONNECT_TIMEOUT: Duration = Duration::from_secs(30);

/// Identify a question update that can be retried by its producer.
pub(super) enum QuestionEventKey {
  Questions(u64),
  PlanQuestionAnswer(String),
}

/// Report why an editor event or reconnect response could not be accepted.
#[derive(Debug, thiserror::Error)]
pub(crate) enum OutputError {
  #[error("reconnect response lease expired before confirmation")]
  ReconnectExpired,
  #[error("editor event identity refers to different content")]
  IdentityConflict,
  #[error("editor event belongs to another session")]
  SessionMismatch,
  #[error("editor event sequence is exhausted")]
  SequenceExhausted,
  #[error("session editor output is unavailable")]
  Unavailable,
  #[error("editor event payload could not be encoded or breaks the event contract")]
  Codec(#[from] serde_json::Error),
}

/// Use the connection writer when attached. Keep required events only until a
/// send can start.
pub(crate) struct SessionOutput {
  session: String,
  epoch: Uuid,
  sequence: AtomicU64,
  output: Mutex<Output>,
  document: DocumentUpdates,
  changed: Notify,
  retention_failed: AtomicBool,
}

impl SessionOutput {
  /// Create detached editor output for one session.
  pub(crate) fn new(session: &str) -> Result<Self, OutputError> {
    if session.trim().is_empty() {
      return Err(OutputError::SessionMismatch);
    }
    Ok(Self {
      session: session.into(),
      epoch: Uuid::new_v4(),
      sequence: AtomicU64::new(0),
      output: Mutex::default(),
      document: DocumentUpdates::default(),
      changed: Notify::new(),
      retention_failed: AtomicBool::new(false),
    })
  }

  /// Admit a check change as one ordered group.
  pub(in crate::session) fn checks_changed(&self, change: CheckEvent) -> crate::error::Result<()> {
    let events = change
      .into_updates()
      .map(|update| update.output_update(&self.session))
      .collect::<std::result::Result<Vec<_>, _>>()?;
    self.send_batch(events)?;
    Ok(())
  }

  /// Admit an input queue change for delivery.
  pub(crate) fn input_changed(&self, update: &InputUpdate) -> crate::error::Result<()> {
    self.send(update.event(&self.session)?)?;
    Ok(())
  }

  /// Admit a question change with its revision or operation identity.
  pub(in crate::session) fn questions_changed(
    &self,
    change: QuestionEvent<'_>,
  ) -> crate::error::Result<()> {
    let (key, event) = match change {
      QuestionEvent::Changed(snapshot) => (
        QuestionEventKey::Questions(snapshot.revision),
        SessionEvent::new(self.session.clone(), SessionEventName::QuestionsChanged, snapshot)?,
      ),
      QuestionEvent::Answered { operation_id, receipt } => (
        QuestionEventKey::PlanQuestionAnswer(operation_id.to_owned()),
        receipt.notification(&self.session)?,
      ),
    };
    self.send_question(key, event)?;
    Ok(())
  }

  /// Admit a provider diagnostic for delivery.
  pub(in crate::session) fn provider_diagnostic(
    &self,
    diagnostic: &ProviderDiagnostic<'_>,
  ) -> crate::error::Result<()> {
    self.send(SessionEvent::new(
      self.session.clone(),
      SessionEventName::ProviderEvent,
      diagnostic,
    )?)?;
    Ok(())
  }

  /// Attach the connection's event writer independently of an RPC request.
  pub(crate) fn attach(&self, transport: outbound::Sender) -> Result<(), OutputError> {
    let mut output = self.output()?;
    if output
      .transport
      .as_ref()
      .is_none_or(outbound::Sender::is_closed)
      && !transport.is_closed()
    {
      output.transport = Some(transport);
      self.changed.notify_one();
    }
    Ok(())
  }

  /// Drop the connection and any blocked send when the session loop exits.
  pub(super) fn close(&self) {
    let mut output = self
      .output
      .lock()
      .unwrap_or_else(std::sync::PoisonError::into_inner);
    *output = Output {
      closed: true,
      ..Output::default()
    };
  }

  /// Check whether the session can send events to a connected editor.
  pub(super) fn is_attached(&self) -> bool {
    self.output().is_ok_and(|output| {
      output
        .transport
        .as_ref()
        .is_some_and(|transport| !transport.is_closed())
    })
  }

  /// Batch transcript edits in memory. Keep handoffs ordered with commands and
  /// session changes.
  pub(super) fn send_update(&self, update: SessionUpdate) -> Result<(), OutputError> {
    let required = match &update {
      SessionUpdate::DocumentChanged(change) => change.is_handoff(),
      SessionUpdate::Agent { .. }
      | SessionUpdate::Terminals { .. }
      | SessionUpdate::ContextUsage { .. }
      | SessionUpdate::TurnStatus { .. }
      | SessionUpdate::CleanupProgress { .. }
      | SessionUpdate::Diagnostic { .. } => false,
      SessionUpdate::ChecksChanged
      | SessionUpdate::SessionChanged { .. }
      | SessionUpdate::Approval { .. }
      | SessionUpdate::InteractionRolledBack { .. }
      | SessionUpdate::Runtime { .. }
      | SessionUpdate::ContextCompacted { .. }
      | SessionUpdate::TurnStarted { .. }
      | SessionUpdate::Configuration { .. }
      | SessionUpdate::CheckFailure { .. } => true,
    };
    let result = update
      .output_update(&self.session)
      .map_err(OutputError::from)
      .and_then(|update| self.send(update));
    if required {
      return result;
    }
    if let Err(error) = result {
      tracing::warn!(session_id = %self.session, %error, "could not send editor update");
    }
    Ok(())
  }

  /// Send an update, merging document changes and complete snapshots that are
  /// still unsent.
  pub(crate) fn send(&self, update: impl Into<OutputUpdate>) -> Result<(), OutputError> {
    let update = update.into();
    self.check_session(&update)?;
    self.accept(&mut *self.output()?, update)
  }

  /// Accept a group in order after checking that every update belongs to this
  /// session.
  pub(crate) fn send_batch(
    &self,
    updates: Vec<impl Into<OutputUpdate>>,
  ) -> Result<(), OutputError> {
    let updates: Vec<OutputUpdate> = updates.into_iter().map(Into::into).collect();
    for update in &updates {
      self.check_session(update)?;
    }
    let mut output = self.output()?;
    for update in updates {
      self.accept(&mut output, update)?;
    }
    Ok(())
  }

  /// Suppress replays of a question revision or a recorded answer.
  pub(super) fn send_question(
    &self,
    key: QuestionEventKey,
    event: SessionEvent,
  ) -> Result<(), OutputError> {
    if event.session_id != self.session {
      return Err(OutputError::SessionMismatch);
    }
    let digest = forge_plan::digest_serialized(&event)?;
    let mut output = self.output()?;
    if output.questions.already_sent(&key, &digest)? {
      return Ok(());
    }
    match &key {
      QuestionEventKey::Questions(revision) => {
        self.send_refresh(&mut output, RefreshKey::Questions, *revision, event)?;
      },
      QuestionEventKey::PlanQuestionAnswer(_) => self.send_required(&mut output, event)?,
    }
    output.questions.record(key, digest);
    Ok(())
  }

  /// Send an editor refresh and log failures for callers without a reply.
  pub(crate) fn refresh(&self, event: impl Into<OutputUpdate>) {
    if let Err(error) = self.send(event) {
      tracing::warn!(session_id = %self.session, %error, "could not accept editor update");
    }
  }

  /// Get the next transcript flush deadline.
  pub(super) fn document_deadline(&self) -> Option<Instant> {
    self.document.deadline()
  }

  /// Bring the pending transcript flush forward.
  pub(crate) fn expedite_document(&self) {
    self.document.expedite(&self.changed);
  }

  /// Make transcript changes available before sending their revision.
  pub(crate) fn flush_document(
    &self,
    timeline: &mut SessionTimeline,
    force: bool,
  ) -> crate::error::Result<()> {
    self.document.flush(timeline, force, &self.changed)
  }

  /// Get whether required output became unavailable.
  pub(super) fn retention_failed(&self) -> bool {
    self.retention_failed.load(Ordering::Acquire) || self.output.is_poisoned()
  }

  /// Keep the output admission check serialized with a mutation that requires
  /// its result.
  pub(super) fn ordered_mutation<T, E>(
    &self,
    unavailable: E,
    mutation: impl FnOnce() -> Result<T, E>,
  ) -> Result<T, E> {
    let Ok(_output) = self.output()
    else {
      return Err(unavailable);
    };
    if self.retention_failed() {
      return Err(unavailable);
    }
    mutation()
  }

  /// Get the last ordered event offered to transport in this session.
  pub(crate) fn event_cursor(&self) -> EventCursor<Uuid> {
    EventCursor {
      epoch: self.epoch,
      sequence: self.sequence.load(Ordering::Acquire),
    }
  }

  /// Capture and queue a reconnect response. Give the request back if another
  /// send must finish first.
  pub(super) fn reconnect(
    &self,
    request: ReconnectRequest,
    capture: impl FnOnce(EventCursor<Uuid>) -> Result<CommandOutput, ReconnectError>,
  ) -> Option<ReconnectRequest> {
    if request.completion.is_closed() {
      return None;
    }
    {
      let Ok(mut output) = self.output()
      else {
        let _ = request.completion.send(Err(OutputError::Unavailable.into()));
        return None;
      };
      if !matches!(output.sending, Sending::Idle) {
        return Some(request);
      }
      output.sending = Sending::Capturing;
    }
    let _capture = ReconnectCapture(self);
    let deadline = Instant::now() + RECONNECT_TIMEOUT;
    let response = match capture(self.event_cursor()) {
      Ok(response) => response,
      Err(error) => {
        let _ = request.completion.send(Err(error));
        return None;
      },
    };
    let Ok(mut output) = self.output()
    else {
      let _ = request.completion.send(Err(OutputError::Unavailable.into()));
      return None;
    };
    output.sending = Sending::Running(Box::pin(send_reconnect(request, response, deadline)));
    self.changed.notify_one();
    None
  }

  /// Wait for a producer, attachment or reconnect to make output available.
  pub(super) async fn changed(&self) {
    self.changed.notified().await;
  }

  /// Offer one pending event without waiting for connection capacity.
  pub(super) fn drive(&self, allow_start: bool) -> Result<(), OutputError> {
    let mut output = self.output()?;
    if !allow_start || !output.can_send() {
      return Ok(());
    }
    let transport = output.transport.clone().expect("output can send");
    if let Some(event) = output.required.front_mut() {
      if event.event == DOCUMENT_WAKE && self.document.handoff_needs_flush()? {
        return Ok(());
      }
      let sequence = self.stamp_event(event)?;
      let event = output.required.pop_front().expect("required event was checked");
      if let Some(event) = self.send_pending(&mut output, transport, event, sequence) {
        output.required.push_front(event);
      }
      return Ok(());
    }
    if let Some(mut first) = output.refreshes.first_entry() {
      let sequence = self.stamp_event(&mut first.get_mut().event)?;
      let (key, Refresh { event, revision }) = first.remove_entry();
      if let Some(event) = self.send_pending(&mut output, transport, event, sequence) {
        output.refreshes.insert(key, Refresh { event, revision });
      }
      return Ok(());
    }
    if let Some(event) = self.document.take_ready(&self.session)? {
      let sequence = self.sequence.load(Ordering::Relaxed);
      let _ = self.send_pending(&mut output, transport, event, sequence);
    }
    Ok(())
  }

  /// Poll the same blocked send across cancelled session-loop waits.
  pub(super) async fn next_send(&self) {
    poll_fn(|context| {
      let Ok(mut output) = self.output()
      else {
        return Poll::Pending;
      };
      let Sending::Running(send) = &mut output.sending
      else {
        return Poll::Pending;
      };
      let Poll::Ready(result) = send.as_mut().poll(context)
      else {
        return Poll::Pending;
      };
      // The reconnect baseline covers events whose send has started.
      output.sending = Sending::Idle;
      match result {
        SendOutcome::Event(Err(error)) => {
          tracing::warn!(session_id = %self.session, %error, "editor event send failed");
        },
        SendOutcome::Reconnect { request, result: Some(result) } => {
          if result.is_ok() {
            output.transport = Some(request.transport);
          }
          let _ = request.completion.send(result);
        },
        SendOutcome::Event(Ok(())) | SendOutcome::Reconnect { result: None, .. } => {},
      }
      Poll::Ready(())
    })
    .await;
  }

  fn output(&self) -> Result<MutexGuard<'_, Output>, OutputError> {
    let output = self.output.lock().map_err(|_| OutputError::Unavailable)?;
    if output.closed {
      return Err(OutputError::Unavailable);
    }
    Ok(output)
  }

  fn accept(&self, output: &mut Output, update: OutputUpdate) -> Result<(), OutputError> {
    match update {
      OutputUpdate::Document(change) if change.is_handoff() => self.keep_handoff(output, change),
      OutputUpdate::Document(change) => {
        self.document.retain(change, self.epoch)?;
        self.changed.notify_one();
        Ok(())
      },
      OutputUpdate::Refresh {
        key,
        revision,
        event,
      } => self.send_refresh(output, key, revision, event),
      OutputUpdate::Event(event) => self.send_required(output, event),
    }
  }

  /// Queue a handoff in order. The transcript must be flushed before it is
  /// sent.
  fn keep_handoff(&self, output: &mut Output, change: TimelineChange) -> Result<(), OutputError> {
    let revision = change.revision;
    let event = DocumentChange::new(change, self.epoch).encode(&self.session)?;
    self.document.retain_handoff(revision)?;
    output.keep_status_before_event();
    output.required.push_back(event);
    self.changed.notify_one();
    Ok(())
  }

  fn send_required(&self, output: &mut Output, event: SessionEvent) -> Result<(), OutputError> {
    output.keep_status_before_event();
    if let Some(event) = self.try_send_now(output, event)? {
      output.required.push_back(event);
      self.changed.notify_one();
    }
    Ok(())
  }

  fn send_refresh(
    &self,
    output: &mut Output,
    key: RefreshKey,
    revision: u64,
    event: SessionEvent,
  ) -> Result<(), OutputError> {
    if output
      .refreshes
      .get(&key)
      .is_some_and(|previous| previous.revision > revision)
    {
      return Ok(());
    }
    match self.try_send_now(output, event)? {
      Some(event) => {
        output.refreshes.insert(key, Refresh { event, revision });
        self.changed.notify_one();
      },
      None => {
        output.refreshes.remove(&key);
      },
    }
    Ok(())
  }

  fn try_send_now(
    &self,
    output: &Output,
    mut event: SessionEvent,
  ) -> Result<Option<SessionEvent>, OutputError> {
    if !output.required.is_empty() || !output.can_send() {
      return Ok(Some(event));
    }
    let transport = output.transport.as_ref().expect("output can send");
    let sequence = self.stamp_event(&mut event)?;
    match self.offer(transport, event, sequence) {
      Ok(()) => Ok(None),
      Err(TrySendError::Full(event) | TrySendError::Closed(event)) => Ok(Some(event)),
    }
  }

  fn stamp_event(&self, event: &mut SessionEvent) -> Result<u64, OutputError> {
    let sequence = self.sequence
      .load(Ordering::Relaxed)
      .checked_add(1)
      .filter(|value| i64::try_from(*value).is_ok())
      .ok_or_else(|| {
        self.retention_failed.store(true, Ordering::Release);
        OutputError::SequenceExhausted
      })?;
    event.stamp_event_cursor(EventCursor { epoch: self.epoch, sequence })?;
    Ok(sequence)
  }

  fn send_pending(
    &self,
    output: &mut Output,
    transport: outbound::Sender,
    event: SessionEvent,
    sequence: u64,
  ) -> Option<SessionEvent> {
    match self.offer(&transport, event, sequence) {
      Ok(()) => self.changed.notify_one(),
      Err(TrySendError::Full(event)) => {
        output.sending = Sending::Running(Box::pin(async move {
          SendOutcome::Event(transport.send(event).await)
        }));
        self.sequence.store(sequence, Ordering::Release);
      },
      Err(TrySendError::Closed(event)) => return Some(event),
    }
    None
  }

  fn offer(
    &self,
    transport: &outbound::Sender,
    event: SessionEvent,
    sequence: u64,
  ) -> Result<(), TrySendError<SessionEvent>> {
    transport.try_send(event)?;
    self.sequence.store(sequence, Ordering::Release);
    Ok(())
  }

  fn check_session(&self, update: &OutputUpdate) -> Result<(), OutputError> {
    let session_id = match update {
      OutputUpdate::Document(change) => &change.session_id,
      OutputUpdate::Refresh { event, .. } | OutputUpdate::Event(event) => &event.session_id,
    };
    if *session_id != self.session {
      return Err(OutputError::SessionMismatch);
    }
    Ok(())
  }
}

/// Resume publication if snapshot capture fails before queuing the response.
struct ReconnectCapture<'a>(&'a SessionOutput);

impl Drop for ReconnectCapture<'_> {
  fn drop(&mut self) {
    if let Ok(mut output) = self.0.output()
      && matches!(output.sending, Sending::Capturing)
    {
      output.sending = Sending::Idle;
      self.0.changed.notify_one();
    }
  }
}

#[derive(Default)]
struct Output {
  closed: bool,
  transport: Option<outbound::Sender>,
  sending: Sending,
  /// Only required events rejected by immediate admission or produced while
  /// detached.
  required: VecDeque<SessionEvent>,
  refreshes: BTreeMap<RefreshKey, Refresh>,
  questions: QuestionEvents,
}

impl Output {
  fn keep_status_before_event(&mut self) {
    // Rollback and turn lifecycle events clear these fields in the editor.
    // Keep only the latest values before each boundary, then send them first.
    for key in [RefreshKey::ContextUsage, RefreshKey::TurnStatus] {
      if let Some(refresh) = self.refreshes.remove(&key) {
        self.required.push_back(refresh.event);
      }
    }
  }

  fn can_send(&self) -> bool {
    matches!(self.sending, Sending::Idle)
      && self
        .transport
        .as_ref()
        .is_some_and(|transport| !transport.is_closed())
  }
}

struct Refresh {
  revision: u64,
  event: SessionEvent,
}

#[derive(Default)]
enum Sending {
  #[default]
  Idle,
  Capturing,
  Running(BoxFuture<'static, SendOutcome>),
}

enum SendOutcome {
  Event(std::io::Result<()>),
  Reconnect {
    request: ReconnectRequest,
    result: Option<Result<(), ReconnectError>>,
  },
}

async fn send_reconnect(
  mut request: ReconnectRequest,
  response: CommandOutput,
  deadline: Instant,
) -> SendOutcome {
  let send = response.send(request.id, &request.transport).instrument(request.span.clone());
  let result = tokio::select! {
    biased;
    _ = request.completion.closed() => None,
    _ = tokio::time::sleep_until(deadline) => Some(Err(OutputError::ReconnectExpired.into())),
    result = send => Some(result.map_err(Into::into)),
  };
  SendOutcome::Reconnect { request, result }
}

#[cfg(test)]
mod tests;
