//! Queue commands, provider events, and editor requests for one running session.

use std::sync::Arc;

use crate::error::Result;
use forge_protocol::outbound::MessageSender;
use tokio::sync::{mpsc, oneshot};

use super::command::{CommandId, CommandRequest, CommandResult, ExecuteCommandError};
use super::command_records::{CommandRecords, CommandRecordError, CommandRecord};
use super::command_queue::{CommandQueue, CommandReply, QueueAvailability};
use crate::session::input::{ScheduleError, ScheduleResult};

/// Maximum number of events waiting for the session.
pub(super) const SESSION_QUEUE_CAPACITY: usize = forge_protocol::MAX_PENDING_FRAMES;

/// Receive session commands, internal events, and shutdown retries.
pub(crate) struct SessionQueue {
    pub(super) receiver: mpsc::Receiver<SessionEvent>,
    /// True after the receiver confirms no buffered events or outstanding permits remain.
    pub(super) drained: bool,
    pub(super) shutdown_retry: Arc<tokio::sync::Notify>,
    pub(super) commands: CommandQueue,
    pub(super) intake: Arc<CommandIntake>,
}

/// Report where processing a provider event failed.
#[derive(Debug, thiserror::Error)]
pub(crate) enum ProviderObservationError {
    /// The session closed before accepting the event request.
    #[error("exchange owner closed before provider observation intake")]
    SessionClosed,
    /// Work remains owned even though this forwarder lost its result notification.
    #[error("exchange owner dropped the provider intake reply")]
    IntakeReplyDropped(#[source] tokio::sync::oneshot::error::RecvError),
    /// The session could not apply or publish the provider events.
    #[error("provider observations could not be committed")]
    Apply(#[source] crate::error::HarnessError),
}

impl From<ProviderObservationError> for crate::error::HarnessError {
    fn from(error: ProviderObservationError) -> Self {
        Self::External(Box::new(error))
    }
}

impl ProviderObservationError {
    /// Check whether the session closed before accepting the event request.
    pub(crate) fn session_closed(&self) -> bool {
        matches!(self, Self::SessionClosed)
    }
}

impl SessionQueue {
    /// Open a session queue and its sender using the session's command records.
    pub(crate) fn open(
        records: CommandRecords,
        publications: Arc<super::publication::SessionPublications>,
    ) -> (SessionSender, Self) {
        let session_id = publications.session_id().to_owned();
        let commands = CommandQueue::new(records.clone(), publications);
        let (sender, receiver) = mpsc::channel(SESSION_QUEUE_CAPACITY);
        let intake = Arc::new(CommandIntake {
            records: std::sync::Mutex::new(Some(records)),
            sender: sender.downgrade(),
            availability: commands.admission_state(),
            session_id,
        });
        let shutdown_retry = Arc::new(tokio::sync::Notify::new());
        (
            SessionSender {
                sender,
                intake: intake.clone(),
                shutdown_retry: shutdown_retry.clone(),
            },
            SessionQueue {
                receiver,
                drained: false,
                shutdown_retry,
                commands,
                intake,
            },
        )
    }
}

/// Submit commands and provider events to the session.
/// Admitted work continues if a caller stops waiting for its response.
pub(crate) struct SessionSender {
    sender: mpsc::Sender<SessionEvent>,
    intake: Arc<CommandIntake>,
    shutdown_retry: Arc<tokio::sync::Notify>,
}

/// Serialize command admission and queue insertion with the same lock.
pub(super) struct CommandIntake {
    records: std::sync::Mutex<Option<CommandRecords>>,
    sender: mpsc::WeakSender<SessionEvent>,
    availability: tokio::sync::watch::Receiver<QueueAvailability>,
    session_id: String,
}

impl CommandIntake {
    pub(super) fn submit(
        &self,
        request: Arc<CommandRequest>,
        messages: Option<MessageSender>,
        reply: CommandReply,
    ) -> Result<Option<forge_protocol::message::SessionEvent>, ExecuteCommandError> {
        let mut records = self
            .records
            .lock()
            .map_err(|_| ExecuteCommandError::OutcomeUncommitted)?;
        match *self.availability.borrow() {
            QueueAvailability::Open => {}
            QueueAvailability::Closing => return Err(ExecuteCommandError::SessionClosed),
            QueueAvailability::StorageUnavailable => {
                return Err(ExecuteCommandError::OutcomeUncommitted);
            }
        }
        let sender = self
            .sender
            .upgrade()
            .ok_or(ExecuteCommandError::SessionClosed)?;
        let permit = sender.try_reserve().map_err(|error| match error {
            mpsc::error::TrySendError::Full(_) => ExecuteCommandError::QueueFull,
            mpsc::error::TrySendError::Closed(_) => ExecuteCommandError::SessionClosed,
        })?;
        let admission = match records
            .as_ref()
            .ok_or(ExecuteCommandError::OutcomeUncommitted)?
            .admit(&request)
        {
            Ok(admission) => admission,
            Err(CommandRecordError::IdentityConflict) => {
                return Err(ExecuteCommandError::IdentityConflict);
            }
            Err(error) => {
                *records = None;
                permit.send(SessionEvent::CommandStorageFailed(error.to_string()));
                return Err(ExecuteCommandError::OutcomeUncommitted);
            }
        };
        let receipt = match request.command.submission() {
            Some(input) if messages.is_some() && !admission.finished =>
            {
                Some(
                    forge_protocol::message::SessionEvent::new(
                        self.session_id.clone(),
                        forge_protocol::contract::SessionEventName::InputReceived,
                        crate::session::notification::Notification::Input {
                            operation_id: request.id.as_str(),
                            id: input.id.as_str(),
                            sequence: admission.sequence,
                        },
                    )
                    .expect("session notification is serializable"),
                )
            }
            _ => None,
        };
        permit.send(SessionEvent::Command {
            request,
            messages,
            reply,
        });
        Ok(receipt)
    }
}

/// Queue question requests without keeping the session alive through its tools.
#[derive(Clone)]
pub(crate) struct QuestionEvents {
    sender: mpsc::WeakSender<SessionEvent>,
}

/// Authorize a question write for the session applying the request.
pub(crate) struct QuestionUpdatePermit<'step> {
    session: &'step str,
}

impl<'step> QuestionUpdatePermit<'step> {
    /// Create the permit for one driver update step of this session.
    pub(super) fn for_update_step(session: &'step str) -> Self {
        Self { session }
    }

    /// Get the session whose questions may change.
    pub(crate) fn session(&self) -> &str {
        self.session
    }

    /// Exercise storage transactions without creating a second production mutation entry point.
    #[cfg(test)]
    pub(crate) fn for_test(session: &'step str) -> Self {
        Self { session }
    }
}

impl QuestionEvents {
    /// Commit a captured plan/workflow decision without entering a caller-command lane.
    pub(crate) async fn answer_plan(
        &self,
        answer: crate::session::planning::PlanQuestionAnswerRequest,
    ) -> Result<crate::session::planning::SavedPlanAnswer, super::QuestionEventError> {
        self.submit(|reply| SessionEvent::PlanQuestionAnswer { answer, reply })
            .await
    }

    /// Commit a user decision or model mutation at the owner event boundary.
    pub(crate) async fn change(
        &self,
        change: super::QuestionChange,
    ) -> Result<crate::session::questions::QuestionSnapshot, super::QuestionEventError> {
        self.submit(|reply| SessionEvent::QuestionChange { change, reply })
            .await
    }

    /// Publish scoped model questions and return their committed identities.
    pub(crate) async fn ask(
        &self,
        creation: super::QuestionCreation,
    ) -> Result<Vec<crate::session::questions::QuestionId>, super::QuestionEventError> {
        self.submit(|reply| SessionEvent::QuestionCreate { creation, reply })
            .await
    }

    /// Register a waiting tool's destination before publishing its required questions.
    pub(crate) async fn begin_wait(
        &self,
        creation: super::QuestionCreation,
    ) -> Result<crate::session::questions::QuestionWait, super::QuestionEventError> {
        self.submit(|reply| SessionEvent::QuestionWait { creation, reply })
            .await
    }

    /// Retain an admitted event independently of a dropped waiter, with bounded intake and typed failure.
    async fn submit<T>(
        &self,
        event: impl FnOnce(oneshot::Sender<Result<T, super::QuestionEventError>>) -> SessionEvent,
    ) -> Result<T, super::QuestionEventError> {
        let sender = self
            .sender
            .upgrade()
            .ok_or(super::QuestionEventError::SessionClosed)?;
        let (reply, response) = oneshot::channel();
        sender.try_send(event(reply)).map_err(|error| match error {
            mpsc::error::TrySendError::Full(_) => super::QuestionEventError::QueueFull,
            mpsc::error::TrySendError::Closed(_) => super::QuestionEventError::SessionClosed,
        })?;
        drop(sender);
        // Release the request turn only once the session can see this event.
        crate::session::ordering::complete();
        response
            .await
            .map_err(|_| super::QuestionEventError::ReplyLost)?
    }
}

impl SessionSender {
    /// Read an admitted command directly so a control request can capture its current target.
    pub(crate) fn retained_command(
        &self,
        id: &CommandId,
    ) -> Result<Option<CommandRecord>, CommandRecordError> {
        let records = self
            .intake
            .records
            .lock()
            .map_err(|_| CommandRecordError::IntakeUnavailable)?;
        Ok(records.as_ref().and_then(|records| records.lookup(id)))
    }

    /// Read composer prompts that still need their input changes applied.
    pub(crate) fn admitted_prompts(
        &self,
    ) -> Result<Vec<super::command::AdmittedPrompt>, CommandRecordError> {
        if !matches!(*self.intake.availability.borrow(), QueueAvailability::Open) {
            return Ok(Vec::new());
        }
        let records = self
            .intake
            .records
            .lock()
            .map_err(|_| CommandRecordError::IntakeUnavailable)?;
        Ok(records.as_ref().map_or_else(Vec::new, CommandRecords::admitted_prompts))
    }

    /// Settle initialization through the owner and attach output for either outcome.
    pub(crate) async fn initialize_provider(
        &self,
        initialized: Result<
            super::provider_lifecycle::ProviderInitialization,
            super::provider_lifecycle::ProviderLifecycleError,
        >,
        messages: Option<MessageSender>,
    ) -> Result<(), super::provider_lifecycle::ProviderLifecycleError> {
        let (reply, response) = oneshot::channel();
        self.sender
            .send(SessionEvent::ProviderInitialized {
                initialized,
                messages,
                reply,
            })
            .await
            .map_err(|_| super::provider_lifecycle::ProviderLifecycleError::SessionClosed)?;
        response
            .await
            .map_err(|_| super::provider_lifecycle::ProviderLifecycleError::SessionClosed)?
    }
    /// Capture a coherent reconnect response while reserving its ordered output boundary.
    pub(crate) async fn reconnect_snapshot(
        &self,
        cursor: Option<u64>,
    ) -> Result<super::ReconnectSnapshot, super::ReconnectError> {
        if let Some(cursor) = cursor {
            super::publication::PublicationSequence::try_from(cursor)
                .map_err(super::ReconnectError::Publication)?;
        }
        let (reply, response) = oneshot::channel();
        self.sender
            .try_send(SessionEvent::ReconnectSnapshot { reply })
            .map_err(|error| match error {
                mpsc::error::TrySendError::Full(_) => super::ReconnectError::QueueFull,
                mpsc::error::TrySendError::Closed(_) => super::ReconnectError::SessionClosed,
            })?;
        response
            .await
            .map_err(|_| super::ReconnectError::ReplyLost)?
    }

    /// Resume ordered output on the reconnecting transport only after its complete snapshot was admitted.
    pub(crate) async fn confirm_reconnect_to(
        &self,
        lease: super::publication::ReconnectLease,
        messages: Option<MessageSender>,
    ) -> Result<(), super::ReconnectError> {
        let (reply, response) = oneshot::channel();
        self.sender
            .try_send(SessionEvent::ReconnectConfirmed {
                lease,
                messages,
                reply,
            })
            .map_err(|error| match error {
                mpsc::error::TrySendError::Full(_) => super::ReconnectError::QueueFull,
                mpsc::error::TrySendError::Closed(_) => super::ReconnectError::SessionClosed,
            })?;
        response
            .await
            .map_err(|_| super::ReconnectError::ReplyLost)?
    }

    /// Report permission-timeout feedback as an internal fact without acquiring execution ownership.
    pub(crate) async fn approval_timeout(&self, schedule_revision: u64) -> Result<()> {
        self.sender
            .send(SessionEvent::ApprovalTimeout { schedule_revision })
            .await
            .map_err(|_| {
                crate::error::HarnessError::Rejected(
                    "exchange owner closed before timeout feedback".to_owned(),
                )
            })
    }

    /// Get a non-owning event handle for scoped tool callbacks and user question decisions.
    pub(crate) fn question_events(&self) -> QuestionEvents {
        QuestionEvents {
            sender: self.sender.downgrade(),
        }
    }
    /// Queue a typed command and wait for its committed result.
    /// Dropping the caller's wait does not cancel an admitted command.
    #[cfg(test)]
    pub(crate) async fn execute_command(
        &self,
        command: super::command::Command,
    ) -> Result<CommandResult, ExecuteCommandError> {
        let id = CommandId::new(uuid::Uuid::new_v4().to_string())
            .expect("generated command UUID is nonempty");
        self.submit_command(
            Arc::new(CommandRequest { id, command }),
            None,
        )
        .await
    }

    /// Observe automatic question admission in tests without adding a caller command or owning its work.
    #[cfg(test)]
    pub(crate) async fn reconcile_questions(
        &self,
        messages: Option<MessageSender>,
    ) -> Result<super::QuestionInputProgress, super::QuestionInputError> {
        let (reply, response) = oneshot::channel();
        self.sender
            .try_send(SessionEvent::QuestionsReady { messages, reply })
            .map_err(|error| match error {
                mpsc::error::TrySendError::Full(_) => super::QuestionInputError::QueueFull,
                mpsc::error::TrySendError::Closed(_) => super::QuestionInputError::SessionClosed,
            })?;
        response
            .await
            .map_err(|_| super::QuestionInputError::ReplyLost)?
    }

    /// Queue an editor command with its original ID so retries reuse the recorded result.
    pub(crate) async fn execute_identified(
        &self,
        request: impl Into<Arc<CommandRequest>>,
        messages: MessageSender,
    ) -> Result<CommandResult, ExecuteCommandError> {
        self.submit_command(request.into(), Some(messages)).await
    }

    /// Query retained results independently of the active command and its response waiter.
    pub(crate) async fn command_status(
        &self,
        id: CommandId,
    ) -> Result<Option<CommandRecord>, ExecuteCommandError> {
        let (reply, response) = oneshot::channel();
        self.sender
            .try_send(SessionEvent::Status { id, reply })
            .map_err(|error| match error {
                mpsc::error::TrySendError::Full(_) => ExecuteCommandError::QueueFull,
                mpsc::error::TrySendError::Closed(_) => ExecuteCommandError::SessionClosed,
            })?;
        response
            .await
            .map_err(|_| ExecuteCommandError::ReplyLost)?
    }

    /// Submit bounded caller intake without exposing tickets to ordinary callers.
    async fn submit_command(
        &self,
        request: Arc<CommandRequest>,
        messages: Option<MessageSender>,
    ) -> Result<CommandResult, ExecuteCommandError> {
        let (reply, response) = oneshot::channel();
        let receipt = self.intake.submit(request, messages.clone(), reply)?;
        crate::session::ordering::complete();
        if let (Some(output), Some(receipt)) = (messages, receipt) {
            // Losing a transport observer never withdraws a durable command.
            let _ = output.send_control_event(receipt).await;
        }
        response
            .await
            .map_err(|_| ExecuteCommandError::ReplyLost)?
    }

    /// Let the session select and send the next available input.
    pub(crate) async fn schedule_next_message(
        &self,
        messages: MessageSender,
    ) -> Result<ScheduleResult, ScheduleError> {
        let (reply, response) = oneshot::channel();
        self.sender
            .send(SessionEvent::ScheduleNextMessage { messages, reply })
            .await
            .map_err(|_| ScheduleError::SessionClosed)?;
        response.await.map_err(|_| ScheduleError::ReplyLost)?
    }

    /// Recover only the selected observation generation through owner-retained stages.
    pub(crate) async fn recover_observation(
        &self,
        queue: Arc<crate::session::provider::threads::EventQueue>,
    ) -> Result<(), super::provider_lifecycle::ProviderLifecycleError> {
        self.request_observation_recovery(queue).await?.await
    }

    /// Enqueue a recovery of the selected observation generation and return its pending result.
    ///
    /// The session has queued the request when this returns, ahead of any event the caller
    /// sends afterwards, so a caller that must not wait for the recovery can still order its
    /// own command behind it.
    pub(crate) async fn request_observation_recovery(
        &self,
        queue: Arc<crate::session::provider::threads::EventQueue>,
    ) -> Result<
        impl std::future::Future<
            Output = Result<(), super::provider_lifecycle::ProviderLifecycleError>,
        > + Send
        + 'static,
        super::provider_lifecycle::ProviderLifecycleError,
    > {
        let (reply, response) = oneshot::channel();
        self.sender
            .send(SessionEvent::RecoverObservation { queue, reply })
            .await
            .map_err(|_| super::provider_lifecycle::ProviderLifecycleError::SessionClosed)?;
        Ok(async move {
            response.await.map_err(|_| {
                super::provider_lifecycle::ProviderLifecycleError::ObservationUnavailable
            })?
        })
    }

    /// Apply pending provider events even when no editor transport is attached.
    pub(crate) async fn apply_provider_events(
        &self,
        messages: Option<MessageSender>,
    ) -> Result<(), ProviderObservationError> {
        let (reply, response) = oneshot::channel();
        self.sender
            .send(SessionEvent::ApplyProviderEvents { messages, reply })
            .await
            .map_err(|_| ProviderObservationError::SessionClosed)?;
        response
            .await
            .map_err(ProviderObservationError::IntakeReplyDropped)?
    }

    /// Offer the editor transport to the publisher before a direct request or worker queues changes.
    pub(crate) async fn attach_publications(&self, messages: MessageSender) -> Result<()> {
        self.sender
            .send(SessionEvent::AttachPublications { messages })
            .await
            .map_err(|_| {
                crate::error::HarnessError::Rejected(
                    "session publication owner is closed".to_owned(),
                )
            })
    }

    /// Close intake and let admitted work settle before the driver ends.
    pub(crate) async fn close(&self) {
        self.shutdown_retry.notify_one();
        let _ = self.sender.send(SessionEvent::Close).await;
    }
}

/// Carry one caller request or internal fact into the driver's intake.
pub(super) enum SessionEvent {
    RecoverObservation {
        queue: Arc<crate::session::provider::threads::EventQueue>,
        reply: oneshot::Sender<Result<(), super::provider_lifecycle::ProviderLifecycleError>>,
    },
    ApprovalTimeout {
        schedule_revision: u64,
    },
    ProviderInitialized {
        initialized: Result<
            super::provider_lifecycle::ProviderInitialization,
            super::provider_lifecycle::ProviderLifecycleError,
        >,
        messages: Option<MessageSender>,
        reply: oneshot::Sender<Result<(), super::provider_lifecycle::ProviderLifecycleError>>,
    },
    ReconnectSnapshot {
        reply: oneshot::Sender<Result<super::ReconnectSnapshot, super::ReconnectError>>,
    },
    ReconnectConfirmed {
        lease: super::publication::ReconnectLease,
        messages: Option<MessageSender>,
        reply: oneshot::Sender<Result<(), super::ReconnectError>>,
    },
    PlanQuestionAnswer {
        answer: crate::session::planning::PlanQuestionAnswerRequest,
        reply: oneshot::Sender<
            Result<crate::session::planning::SavedPlanAnswer, super::QuestionEventError>,
        >,
    },
    QuestionChange {
        change: super::QuestionChange,
        reply: oneshot::Sender<
            Result<crate::session::questions::QuestionSnapshot, super::QuestionEventError>,
        >,
    },
    QuestionCreate {
        creation: super::QuestionCreation,
        reply: oneshot::Sender<
            Result<Vec<crate::session::questions::QuestionId>, super::QuestionEventError>,
        >,
    },
    QuestionWait {
        creation: super::QuestionCreation,
        reply: oneshot::Sender<
            Result<crate::session::questions::QuestionWait, super::QuestionEventError>,
        >,
    },
    #[cfg(test)]
    QuestionsReady {
        messages: Option<MessageSender>,
        reply: oneshot::Sender<Result<super::QuestionInputProgress, super::QuestionInputError>>,
    },
    ScheduleNextMessage {
        messages: MessageSender,
        reply: oneshot::Sender<Result<ScheduleResult, ScheduleError>>,
    },
    CommandStorageFailed(String),
    Command {
        request: Arc<CommandRequest>,
        messages: Option<MessageSender>,
        reply: CommandReply,
    },
    ApplyProviderEvents {
        messages: Option<MessageSender>,
        reply: oneshot::Sender<Result<(), ProviderObservationError>>,
    },
    AttachPublications {
        messages: MessageSender,
    },
    Status {
        id: CommandId,
        reply: oneshot::Sender<Result<Option<CommandRecord>, ExecuteCommandError>>,
    },
    Close,
}
