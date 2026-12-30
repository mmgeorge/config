//! Carry command admissions and control events into a session loop.

#[cfg(test)]
use super::{
  command::CommandId,
  command_records::CommandRecord,
};
use {
  super::{
    command::{CommandRequest, ExecuteCommandError},
    command_queue::CommandReply,
    command_records::{Admission, CommandRecordError},
    question_event::{QuestionEventError, QuestionEvents, QuestionRequest},
    SessionState,
  },
  crate::error::Result,
  std::sync::Arc,
  tokio::sync::{mpsc, oneshot},
};

/// Maximum number of events waiting for the session.
pub(crate) const SESSION_QUEUE_CAPACITY: usize = forge_protocol::MAX_PENDING_FRAMES;

impl SessionState {
  /// Reserve inbox space and assign the command sequence under the same lock.
  pub(crate) fn enqueue_command(
    &self,
    inbox: &mpsc::Sender<SessionEvent>,
    request: Arc<CommandRequest>,
    send_receipt: bool,
    reply: Option<CommandReply>,
  ) -> Result<Option<forge_protocol::message::SessionEvent>, ExecuteCommandError> {
    let mut records = self
      .commands
      .lock_admission()
      .map_err(|_| ExecuteCommandError::OutcomeUncommitted)?;
    match records.admission {
      Admission::Open => {},
      Admission::Closing => return Err(ExecuteCommandError::SessionClosed),
      Admission::StorageUnavailable => return Err(ExecuteCommandError::OutcomeUncommitted),
    }
    let permit = inbox.try_reserve().map_err(inbox_error)?;
    let admitted = match records.admit(&request) {
      Ok(admitted) => admitted,
      Err(CommandRecordError::IdentityConflict) => return Err(ExecuteCommandError::IdentityConflict),
      Err(error) => {
        records.admission = Admission::StorageUnavailable;
        permit.send(SessionEvent::CommandStorageFailed(error.to_string()));
        return Err(ExecuteCommandError::OutcomeUncommitted);
      },
    };
    let receipt = (send_receipt && !admitted.finished)
      .then(|| self.input_received(&request, admitted.sequence))
      .flatten();
    permit.send(SessionEvent::Command { request, reply });
    Ok(receipt)
  }

  fn input_received(
    &self,
    request: &CommandRequest,
    sequence: u64,
  ) -> Option<forge_protocol::message::SessionEvent> {
    let input = request.command.submission()?;
    Some(
      forge_protocol::message::SessionEvent::new(
        self.session_id().to_owned(),
        forge_protocol::contract::SessionEventName::InputReceived,
        super::event::EventDetails::Input {
          operation_id: request.id.as_str(),
          id: input.id.as_str(),
          sequence,
        },
      )
      .expect("session event is serializable"),
    )
  }
}

pub(crate) fn inbox_error<T>(error: mpsc::error::TrySendError<T>) -> ExecuteCommandError {
  match error {
    mpsc::error::TrySendError::Full(_) => ExecuteCommandError::QueueFull,
    mpsc::error::TrySendError::Closed(_) => ExecuteCommandError::SessionClosed,
  }
}

/// Keep question callbacks ordered with commands without keeping the inbox alive.
pub(crate) fn question_events(inbox: &mpsc::Sender<SessionEvent>) -> QuestionEvents {
  let inbox = inbox.downgrade();
  QuestionEvents::new(move |request| {
    let inbox = inbox.upgrade().ok_or(QuestionEventError::SessionClosed)?;
    inbox
      .try_send(SessionEvent::Question(request))
      .map_err(|error| match error {
        mpsc::error::TrySendError::Full(_) => QuestionEventError::QueueFull,
        mpsc::error::TrySendError::Closed(_) => QuestionEventError::SessionClosed,
      })
  })
}

/// Carry one request or internal event into the session loop.
pub(crate) enum SessionEvent {
  Control(super::Control),
  RecoverListener {
    queue: Arc<crate::session::provider::threads::EventQueue>,
    reply: oneshot::Sender<Result<(), super::provider_lifecycle::ProviderLifecycleError>>,
  },
  ProviderInitialized {
    initialized: Result<
      super::provider_lifecycle::ProviderInitialization,
      super::provider_lifecycle::ProviderLifecycleError,
    >,
    reply: oneshot::Sender<Result<(), super::provider_lifecycle::ProviderLifecycleError>>,
  },
  Reconnect(super::reconnect::ReconnectRequest),
  Question(QuestionRequest),
  CommandStorageFailed(String),
  Command {
    request: Arc<CommandRequest>,
    reply: Option<CommandReply>,
  },
  #[cfg(test)]
  Status {
    id: CommandId,
    reply: oneshot::Sender<Result<Option<CommandRecord>, ExecuteCommandError>>,
  },
  Close,
}
