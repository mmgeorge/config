//! Events and results exchanged between an input send and the session loop.

use std::sync::Arc;

use forge_protocol::message::SessionEvent;
use tokio::sync::oneshot;

use crate::{
    attachment::InputAttachment,
    session::{
        ForegroundResult, ForegroundTurn,
        command::InputRevision,
        compaction::CompactionEvent,
        failure::OperationError,
        provider::{ProviderError, submission::Submission},
        provider_slot::ProviderPermit,
        provider::ProviderReadGuard,
        settings::SettingsEvent,
        exchange_stop::{StoppedWork, StopEvent},
        updates::{SessionUpdate, SessionUpdateStream},
    },
};

use super::super::{InputUpdate, submissions::InputSubmissionError};

/// Result of resolving attachment selections.
pub(in crate::session) type AttachmentResult =
    Result<crate::error::Result<Vec<InputAttachment>>, tokio::task::JoinError>;
/// Result of preparing a native submission receipt.
pub(in crate::session) type SubmissionResult =
    Result<Result<Arc<Submission>, ProviderError>, tokio::task::JoinError>;
/// Foreground reply or the loss of its response channel.
pub(in crate::session) type TurnResult =
    Result<crate::error::Result<ForegroundResult>, oneshot::error::RecvError>;
/// Native steering reply or the loss of its worker.
pub(in crate::session) type SteeringResult =
    Result<Result<(), ProviderError>, tokio::task::JoinError>;

/// Keep outstanding work until the session records the input failure.
pub(in crate::session) struct InputCleanup {
    pub(in crate::session) input: InputRevision,
    pub(in crate::session) failure: OperationError,
    pub(in crate::session) submission_error: Option<InputSubmissionError>,
    pub(in crate::session) collects_foreground: bool,
    pub(in crate::session) retained: StoppedWork,
    pub(in crate::session) provider_permit: Option<ProviderPermit>,
    pub(in crate::session) reply: Option<PendingTurnReply>,
    pub(in crate::session) terminal_events: Vec<SessionEvent>,
}

/// Wait for the reply after sending a replacement turn.
pub(in crate::session) struct PendingTurnReply {
    pub(in crate::session) work: uuid::Uuid,
    pub(in crate::session) response: oneshot::Receiver<crate::error::Result<ForegroundResult>>,
}

impl PendingTurnReply {
    /// Keep terminal updates if the editor stops waiting for the send.
    pub(in crate::session) async fn forward(
        self,
        publications: Arc<crate::session::publication::SessionPublications>,
    ) -> (uuid::Uuid, Result<(), crate::session::publication::PublicationError>) {
        let outcome = match self.response.await {
            Ok(Ok(result)) => publications.publish_batch(result.event),
            _ => Ok(()),
        };
        (self.work, outcome)
    }
}

/// Transfer a prepared foreground with its output and exclusive execution lifetime.
pub(in crate::session) struct InputForegroundStart {
    pub(in crate::session) id: uuid::Uuid,
    /// Native receipt for a new input. A compaction continuation has no new input.
    pub(in crate::session) receipt: Option<forge_provider_api::SubmissionId>,
    pub(in crate::session) transaction: ForegroundTurn,
    pub(in crate::session) updates: SessionUpdateStream,
    pub(in crate::session) provider_permit: ProviderPermit,
    pub(in crate::session) reply: oneshot::Sender<crate::error::Result<ForegroundResult>>,
    pub(in crate::session) committed: Vec<SessionUpdate>,
    pub(in crate::session) input: Option<InputUpdate>,
}

/// Describe the committed publications, foreground handoff, or terminal input effect of one update.
pub(in crate::session) enum InputSendProgress {
    Waiting {
        events: Vec<SessionEvent>,
        updates: Vec<SessionUpdate>,
        input: Option<InputUpdate>,
    },
    Foreground(InputForegroundStart),
    Finished {
        events: Vec<SessionEvent>,
        input: Option<InputUpdate>,
        reply: Option<PendingTurnReply>,
    },
}

impl InputSendProgress {
    /// Advance an internal phase without manufacturing an outward state change.
    pub(super) fn waiting() -> Self {
        Self::Waiting {
            events: Vec::new(),
            updates: Vec::new(),
            input: None,
        }
    }
}

/// Check shutdown and command storage before applying this input.
pub(in crate::session) struct InputPermissions {
    pub(in crate::session) session_closing: bool,
    pub(in crate::session) storage_available: bool,
}

/// Report the next fact from a send, its session changes, or its receipt.
pub(in crate::session) enum InputSendEvent {
    ProviderRead(Result<ProviderReadGuard, tokio::task::JoinError>),
    Settings(SettingsEvent),
    Compaction(CompactionEvent),
    Stop(StopEvent),
    Attachments(AttachmentResult),
    Submission(SubmissionResult),
    Foreground(TurnResult),
    /// Collect the steering result separately from the earlier handoff.
    Steered(SteeringResult),
    /// Release serial admission once the captured queue owns this steering input.
    SteeringQueued(Result<(), tokio::sync::watch::error::RecvError>),
    SendSettled,
    Ready,
}
