//! Preserve input admission decisions independently of diagnostic wording.

use serde::{Deserialize, Serialize};

/// Reject an input mutation before changing queued content or a provider send.
/// Persist the category with its receipt; callers never infer it from text.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize, thiserror::Error)]
#[serde(rename_all = "snake_case")]
pub enum InputRejectedError {
    /// Host results and user input use different queues.
    #[error("input does not belong to this delivery channel")]
    WrongChannel,
    /// Input identity was submitted previously, including after removal or send.
    #[error("message identity was already submitted")]
    AlreadySubmitted,
    /// Retry requires proof that the message was never sent.
    #[error("only a definitely unsent message can be retried")]
    #[serde(rename = "delivery_unconfirmed")]
    SendUnconfirmed,
    /// Retry cannot replace content while another edit owns the input.
    #[error("finish editing the message before retrying")]
    EditInProgress,
    /// The queue's pause state changed before resume.
    #[error("delivery control changed before resume")]
    ControlChanged,
    /// A submitted input lacks an identity or usable content/configuration.
    #[error("message identity and text are required")]
    MissingContent,
    /// A queued input already owns the submitted identity.
    #[error("message already exists")]
    AlreadyQueued,
    /// Edit admission requires a nonempty edit identity.
    #[error("edit reservation identity is required")]
    MissingEditIdentity,
    /// An edit is already owned by another reservation.
    #[error("message is being edited by another owner")]
    EditOwned,
    /// An atomic edit repeats the same input identity.
    #[error("edit repeats a message")]
    DuplicateEdit,
    /// An edit commit no longer owns the input reservation.
    #[error("edit reservation is no longer owned")]
    EditExpired,
    /// Another operation already sent or removed the input.
    #[error("message was already delivered or removed")]
    InputMissing,
    /// Input changed after the edit began.
    #[error("message changed before the edit was accepted")]
    RevisionChanged,
    /// Potentially sent content cannot be edited or removed.
    #[error("message delivery has already started")]
    #[serde(rename = "delivery_started")]
    SendStarted,
}
