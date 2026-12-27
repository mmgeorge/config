//! Events and results exchanged between an input send and the session loop.

use crate::session::EditorUpdate;

use crate::session::{
    ExchangeResult,
    exchange::QueuedTurn,
    command::InputRevision,
    error::OperationError,
    provider::ProviderError,
    provider_slot::ProviderPermit,
    turn_stop::{StopEvent, StoppedWork},
    updates::SessionUpdate,
};

use super::super::{InputUpdate, submissions::InputSubmissionError};
use super::prepare::InputClaim;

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

/// Describe the committed editor updates, request handoff, or terminal result of one update.
pub(in crate::session) enum InputSendProgress {
    Waiting {
        events: Vec<EditorUpdate>,
        updates: Vec<SessionUpdate>,
        input: Option<InputUpdate>,
    },
    /// Start a turn. A continuation after compaction has no new receipt.
    Prompt {
        turn: QueuedTurn,
        receipt: Option<forge_provider_api::SubmissionId>,
        input: Option<InputUpdate>,
    },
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
    Claimed(Result<InputClaim, OperationError>),
    Prepared(StopEvent),
    Prompt(crate::error::Result<Box<ExchangeResult>>),
    /// Collect the steering result separately from the earlier handoff.
    Steered(SteeringResult),
    /// Release serial admission once the captured queue owns this steering input.
    SteeringQueued(Result<(), tokio::sync::watch::error::RecvError>),
    /// A compaction continuation has no new receipt and settles on send confirmation.
    ContinuationSent,
}
