//! Events and results exchanged between an input send and the session loop.

use crate::session::EditorUpdate;
use tokio::sync::oneshot;

use crate::session::{
    ExchangeResult, InputRequest,
    command::InputRevision,
    failure::OperationError,
    provider::ProviderError,
    provider_slot::ProviderPermit,
    turn_stop::{StopEvent, StoppedWork},
    updates::{SessionUpdate, SessionUpdateStream},
};

use super::super::{InputUpdate, submissions::InputSubmissionError};
use super::prepare::PreparedInput;

/// Prompt reply or the loss of its response channel.
pub(in crate::session) type TurnResult =
    Result<crate::error::Result<ExchangeResult>, oneshot::error::RecvError>;
/// Native steering reply or the loss of its worker.
pub(in crate::session) type SteeringResult =
    Result<Result<(), ProviderError>, tokio::task::JoinError>;

/// Keep outstanding work until the session records the input failure.
pub(in crate::session) struct InputCleanup {
    pub(in crate::session) input: InputRevision,
    pub(in crate::session) failure: OperationError,
    pub(in crate::session) submission_error: Option<InputSubmissionError>,
    pub(in crate::session) stops_request: bool,
    pub(in crate::session) work: StoppedWork,
    pub(in crate::session) provider_permit: Option<ProviderPermit>,
    pub(in crate::session) terminal_events: Vec<EditorUpdate>,
}

/// Transfer a prepared request with its output and exclusive execution lifetime.
pub(in crate::session) struct PromptStart {
    pub(in crate::session) id: uuid::Uuid,
    /// Native receipt for a new input. A prompt resumed after compaction has no new input.
    pub(in crate::session) receipt: Option<forge_provider_api::SubmissionId>,
    pub(in crate::session) request: InputRequest,
    pub(in crate::session) updates: SessionUpdateStream,
    pub(in crate::session) provider_permit: ProviderPermit,
    pub(in crate::session) reply: oneshot::Sender<crate::error::Result<ExchangeResult>>,
    pub(in crate::session) input: Option<InputUpdate>,
}

/// Describe the committed editor updates, request handoff, or terminal result of one update.
pub(in crate::session) enum InputSendProgress {
    Waiting {
        events: Vec<EditorUpdate>,
        updates: Vec<SessionUpdate>,
        input: Option<InputUpdate>,
    },
    Prompt(PromptStart),
    Finished {
        events: Vec<EditorUpdate>,
        input: Option<InputUpdate>,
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
    Prepared(StopEvent<PreparedInput>),
    Prompt(TurnResult),
    /// Collect the steering result separately from the earlier handoff.
    Steered(SteeringResult),
    /// Release serial admission once the captured queue owns this steering input.
    SteeringQueued(Result<(), tokio::sync::watch::error::RecvError>),
    Ready,
}
