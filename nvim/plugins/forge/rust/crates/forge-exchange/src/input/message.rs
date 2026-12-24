//! Keep queued content, send state and provider receipts consistent.

use super::{AttachmentSelection, InputConfig, InputId};
use forge_provider_api::SubmissionId;
use serde::{Deserialize, Serialize};

use super::{InputStatus, InputIntent, InputKind, InputRoute};

/// Prefer a user's steer over a question reply, then a host tool result.
#[derive(Clone, Copy, Eq, Ord, PartialEq, PartialOrd)]
pub enum SteeringPriority {
    User,
    Question,
    HostResult,
}

/// Input content before the session queues it.
#[derive(Clone, Debug)]
pub struct InputDraft {
    pub id: InputId,
    pub text: String,
    pub kind: InputKind,
    pub attachments: Vec<AttachmentSelection>,
    pub config: Option<InputConfig>,
    pub intent: InputIntent,
}

/// Retain content together with exactly one valid send state.
#[derive(Clone, Debug, Deserialize, PartialEq)]
#[serde(try_from = "InputRecord")]
pub struct InputMessage {
    pub id: InputId,
    pub revision: u64,
    pub text: String,
    pub kind: InputKind,
    pub attachments: Vec<AttachmentSelection>,
    pub config: Option<InputConfig>,
    pub intent: InputIntent,
    /// Original composer content carried only until the session admits the prompt.
    authored: Option<super::PromptDraft>,
    /// Immutable authored prompt allocated by the live queue.
    prompt_id: Option<super::PromptId>,
    /// Typed Harness input for messages Harness produces, such as task entries; `text` is then
    /// its display text. A Status diff request retains its typed context here too.
    turn: Option<Box<forge_provider_api::forge::TurnInput>>,
    state: SendState,
}

/// An input and the exact revision selected by its caller.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct InputRevision {
    /// Selected session input.
    pub id: InputId,
    /// Expected content and send state revision.
    pub revision: u64,
}

impl From<&InputMessage> for InputRevision {
    fn from(message: &InputMessage) -> Self {
        Self {
            id: message.id.clone(),
            revision: message.revision,
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
enum SendState {
    Queued {
        reservation: Option<String>,
    },
    Sending {
        route: InputRoute,
        submission: Option<SubmissionId>,
    },
    Accepted {
        route: InputRoute,
        submission: SubmissionId,
    },
    Failed {
        route: Option<InputRoute>,
        submission: Option<SubmissionId>,
        reservation: Option<String>,
        error: String,
    },
}

/// Restore queue fields and send state after a failed write.
pub struct InputStatusUndo {
    revision: u64,
    intent: InputIntent,
    state: SendState,
}

/// Own the changed input fields until its edit is durable.
pub struct ContentUndo {
    text: String,
    attachments: Vec<AttachmentSelection>,
    config: Option<Option<InputConfig>>,
    prompt: Option<forge_provider_api::PromptInput>,
}

/// Decode an input before validating its status and receipt.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct InputRecord {
    id: InputId,
    #[serde(default)]
    revision: u64,
    text: String,
    #[serde(default)]
    #[serde(rename = "purpose")]
    kind: InputKind,
    #[serde(default)]
    attachments: Vec<AttachmentSelection>,
    config: Option<InputConfig>,
    #[serde(default)]
    intent: InputIntent,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    authored: Option<super::PromptDraft>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    turn: Option<Box<forge_provider_api::forge::TurnInput>>,
    #[serde(default, rename = "delivery")]
    status: InputStatus,
    route: Option<InputRoute>,
    reservation: Option<String>,
    submission_id: Option<String>,
    error: Option<String>,
}

/// Reject incompatible status and receipt fields before queueing an input.
#[derive(Debug, thiserror::Error)]
pub enum InputMessageError {
    #[error("input delivery requires its selected route")]
    MissingRoute,
    #[error("input delivery requires its submission receipt")]
    MissingReceipt,
    #[error("failed input requires a reason")]
    MissingReason,
    /// The submission identity parser rejected the supplied value.
    #[error("input submission identity is invalid")]
    InvalidReceiptCause(#[source] Box<dyn std::error::Error + Send + Sync>),
    #[error("input reservation identity is empty")]
    InvalidReservation,
    #[error("input delivery contains fields belonging to another phase")]
    InvalidPhase,
    #[error("only a new user input can carry an authored draft")]
    InvalidAuthoredDraft,
}

impl InputMessage {
    /// Create new unsent content without accepting caller-supplied send status.
    pub fn queued(draft: InputDraft) -> Self {
        let InputDraft {
            id,
            text,
            kind,
            attachments,
            config,
            intent,
        } = draft;
        Self {
            id,
            revision: 0,
            text,
            kind,
            attachments,
            config,
            intent,
            authored: None,
            prompt_id: None,
            turn: None,
            state: SendState::Queued { reservation: None },
        }
    }

    /// Clear queue and provider metadata supplied by an editor before accepting a new prompt.
    pub fn reset_for_submission(&mut self, turn: Option<forge_provider_api::forge::TurnInput>) {
        self.revision = 0;
        self.prompt_id = None;
        self.turn = turn.map(Box::new);
        self.queue();
    }

    /// Omit unavailable attachments from both the sent prompt and the saved editor draft.
    pub fn retain_attachments(&mut self, keep: impl Fn(&AttachmentSelection) -> bool) {
        self.attachments.retain(&keep);
        if let Some(draft) = &mut self.authored {
            draft.attachments.retain(keep);
        }
    }

    /// Attach the original composer draft to a new user input request.
    pub fn with_authored_draft(mut self, draft: Option<super::PromptDraft>) -> Self {
        self.authored = draft;
        self
    }

    /// Borrow the original composer draft carried by the admission request.
    pub fn authored_draft(&self) -> Option<&super::PromptDraft> {
        self.authored.as_ref()
    }

    /// Remove request-only composer content before publishing live queue state.
    pub fn take_authored_draft(&mut self) -> Option<super::PromptDraft> {
        self.authored.take()
    }

    /// Attach the typed Harness input that this message's text labels.
    pub fn with_turn(mut self, turn: forge_provider_api::forge::TurnInput) -> Self {
        self.turn = Some(Box::new(turn));
        self
    }

    /// Get the authored prompt identity assigned before dispatch.
    pub fn prompt_id(&self) -> Option<super::PromptId> {
        self.prompt_id
    }

    /// Bind the saved authored input to this live queue entry.
    pub fn bind_prompt(&mut self, id: super::PromptId) {
        self.prompt_id = Some(id);
    }

    /// Get the typed Harness input, when Harness produced this message.
    pub fn turn(&self) -> Option<&forge_provider_api::forge::TurnInput> {
        self.turn.as_deref()
    }

    /// Replace queued content while retaining the original context for a Status diff request.
    pub fn replace_content(
        &mut self,
        text: String,
        attachments: Vec<AttachmentSelection>,
        config: Option<InputConfig>,
    ) -> ContentUndo {
        use forge_provider_api::{PromptInput, forge::TurnKind};
        let mut prompt = None;
        if let Some(turn) = &mut self.turn
            && matches!(turn.kind(), TurnKind::StatusDiff { .. })
        {
            turn.map_user_input(|original| {
                prompt = Some(original);
                PromptInput::Text(text.clone())
            });
        }
        ContentUndo {
            text: std::mem::replace(&mut self.text, text),
            attachments: std::mem::replace(&mut self.attachments, attachments),
            config: config.map(|config| self.config.replace(config)),
            prompt,
        }
    }

    pub fn restore_content(&mut self, prior: ContentUndo) {
        self.text = prior.text;
        self.attachments = prior.attachments;
        if let Some(config) = prior.config {
            self.config = config;
        }
        if let Some(prompt) = prior.prompt {
            self.turn
                .as_mut()
                .expect("retained edited turn")
                .map_user_input(|_| prompt);
        }
    }

    pub fn status_undo(&self) -> InputStatusUndo {
        InputStatusUndo {
            revision: self.revision,
            intent: self.intent.clone(),
            state: self.state.clone(),
        }
    }

    pub fn restore_status(&mut self, prior: InputStatusUndo) {
        self.revision = prior.revision;
        self.intent = prior.intent;
        self.state = prior.state;
    }

    /// Admit a direct user prompt alongside a running check.
    pub fn is_direct_prompt(&self) -> bool {
        self.intent == InputIntent::Auto && matches!(self.kind, InputKind::User)
    }

    /// Classify content that can join a running turn, independent of send state.
    pub fn steering_priority(&self) -> Option<SteeringPriority> {
        if self.intent != InputIntent::Auto || self.config.is_some() || self.text.trim().is_empty() {
            return None;
        }
        match self.kind {
            InputKind::User => Some(SteeringPriority::User),
            InputKind::Question { .. } => Some(SteeringPriority::Question),
            InputKind::CheckResult { .. } | InputKind::ChildResults { .. } => {
                Some(SteeringPriority::HostResult)
            }
            _ => None,
        }
    }

    /// Check for an accepted user steer before it appears in the exchange.
    pub fn is_accepted_user_steer(&self) -> bool {
        matches!(self.kind, InputKind::User)
            && self.status() == InputStatus::Accepted
            && self.route() == Some(InputRoute::Steering)
    }

    /// Identify a user steer the queue can still retain or return to the next turn.
    pub fn is_pending_steering(&self) -> bool {
        self.steering_priority() == Some(SteeringPriority::User)
            && match self.status() {
                InputStatus::Queued => self.reservation().is_none(),
                InputStatus::Sending => self.route() == Some(InputRoute::Steering),
                InputStatus::Accepted | InputStatus::Failed => false,
            }
    }

    /// Keep the original prompt reference but give its retry a fresh queue identity.
    pub fn retry_copy(&self, id: InputId, reason: &str) -> Self {
        Self {
            id,
            revision: 1,
            text: self.text.clone(),
            kind: self.kind.clone(),
            attachments: self.attachments.clone(),
            config: self.config.clone(),
            intent: InputIntent::Queue,
            authored: None,
            prompt_id: self.prompt_id,
            turn: self.turn.clone(),
            state: SendState::Failed {
                route: None,
                submission: None,
                reservation: None,
                error: reason.into(),
            },
        }
    }

    /// A Stop receipt can be recovered explicitly while later prompts remain eligible.
    pub fn is_stop_return(&self) -> bool {
        self.id.as_str().starts_with(super::STOP_DRAFT_PREFIX)
            && self.error() == Some(super::STOP_DRAFT_RESTORED)
    }

    /// Consume content independently of send status.
    pub fn into_draft(self) -> InputDraft {
        let Self {
            id,
            revision: _,
            text,
            kind,
            attachments,
            config,
            intent,
            authored: _,
            prompt_id: _,
            turn: _,
            state: _,
        } = self;
        InputDraft {
            id,
            text,
            kind,
            attachments,
            config,
            intent,
        }
    }

    /// Get the presentation category for the current phase.
    pub fn status(&self) -> InputStatus {
        match self.state {
            SendState::Queued { .. } => InputStatus::Queued,
            SendState::Sending { .. } => InputStatus::Sending,
            SendState::Accepted { .. } => InputStatus::Accepted,
            SendState::Failed { .. } => InputStatus::Failed,
        }
    }

    /// Get the route once the session has selected it.
    pub fn route(&self) -> Option<InputRoute> {
        match self.state {
            SendState::Queued { .. } => None,
            SendState::Sending { route, .. } | SendState::Accepted { route, .. } => {
                Some(route)
            }
            SendState::Failed { route, .. } => route,
        }
    }

    /// Get the current editor reservation, available only for queued or failed input.
    pub fn reservation(&self) -> Option<&str> {
        match &self.state {
            SendState::Queued { reservation } | SendState::Failed { reservation, .. } => {
                reservation.as_deref()
            }
            SendState::Sending { .. } | SendState::Accepted { .. } => None,
        }
    }

    /// Get the exact submission identity bound by the owner.
    pub fn submission_id(&self) -> Option<&str> {
        self.submission().map(SubmissionId::as_str)
    }

    fn submission(&self) -> Option<&SubmissionId> {
        match &self.state {
            SendState::Queued { .. } => None,
            SendState::Sending { submission, .. }
            | SendState::Failed { submission, .. } => submission.as_ref(),
            SendState::Accepted { submission, .. } => Some(submission),
        }
    }

    /// Get the normalized failure reason without manufacturing a failure for cancelled input.
    pub fn error(&self) -> Option<&str> {
        match &self.state {
            SendState::Failed { error, .. } => Some(error),
            SendState::Queued { .. }
            | SendState::Sending { .. }
            | SendState::Accepted { .. } => None,
        }
    }

    /// Reset edited or explicitly retried content to unsent state, retiring old receipt authority.
    pub fn queue(&mut self) {
        self.state = SendState::Queued { reservation: None };
    }

    /// Claim unsent content for the route chosen by the exchange owner.
    pub fn claim(&mut self, route: InputRoute) {
        self.state = SendState::Sending {
            route,
            submission: None,
        };
        // A claimed copy is being sent, so no Stop decides its place in the queue any more.
    }

    /// Reserve or release only content that is queued or failed.
    pub fn reserve(&mut self, reservation: Option<String>) -> Result<(), InputMessageError> {
        if reservation.as_ref().is_some_and(String::is_empty) {
            return Err(InputMessageError::InvalidReservation);
        }
        match &mut self.state {
            SendState::Queued {
                reservation: current,
            }
            | SendState::Failed {
                reservation: current,
                ..
            } => {
                *current = reservation;
                Ok(())
            }
            SendState::Sending { .. } | SendState::Accepted { .. } => {
                Err(InputMessageError::InvalidPhase)
            }
        }
    }

    /// Validate the route and receipt before setting the new status.
    pub fn set_status(
        &mut self,
        status: InputStatus,
        submission: Option<String>,
        error: Option<String>,
    ) -> Result<(), InputMessageError> {
        self.state = if status == InputStatus::Queued {
            SendState::Queued { reservation: None }
        } else {
            let submission = match submission {
                Some(id) => Some(
                    SubmissionId::try_from(id)
                        .map_err(|error| InputMessageError::InvalidReceiptCause(Box::new(error)))?,
                ),
                None => self.submission().cloned(),
            };
            SendState::validate(
                status,
                self.route(),
                self.reservation().map(str::to_owned),
                submission,
                error,
            )?
        };
        Ok(())
    }
}

impl TryFrom<InputRecord> for InputMessage {
    type Error = InputMessageError;

    fn try_from(record: InputRecord) -> Result<Self, Self::Error> {
        let InputRecord {
            id,
            revision,
            text,
            kind,
            attachments,
            config,
            intent,
            authored,
            turn,
            status,
            route,
            reservation,
            submission_id,
            error,
        } = record;
        if reservation.as_ref().is_some_and(String::is_empty) {
            return Err(InputMessageError::InvalidReservation);
        }
        if authored.is_some()
            && (!matches!(kind, InputKind::User) || status != InputStatus::Queued)
        {
            return Err(InputMessageError::InvalidAuthoredDraft);
        }
        let submission = submission_id
            .map(SubmissionId::try_from)
            .transpose()
            .map_err(|error| InputMessageError::InvalidReceiptCause(Box::new(error)))?;
        let state = SendState::validate(status, route, reservation, submission, error)?;
        Ok(Self {
            id,
            revision,
            text,
            kind,
            attachments,
            config,
            intent,
            authored,
            prompt_id: None,
            turn,
            state,
        })
    }
}

impl SendState {
    fn validate(
        status: InputStatus,
        route: Option<InputRoute>,
        reservation: Option<String>,
        submission: Option<SubmissionId>,
        error: Option<String>,
    ) -> Result<Self, InputMessageError> {
        Ok(match status {
            InputStatus::Queued => {
                if route.is_some() || submission.is_some() || error.is_some() {
                    return Err(InputMessageError::InvalidPhase);
                }
                SendState::Queued { reservation }
            }
            InputStatus::Sending => {
                if reservation.is_some() || error.is_some() {
                    return Err(InputMessageError::InvalidPhase);
                }
                SendState::Sending {
                    route: route.ok_or(InputMessageError::MissingRoute)?,
                    submission,
                }
            }
            InputStatus::Accepted => {
                if reservation.is_some() || error.is_some() {
                    return Err(InputMessageError::InvalidPhase);
                }
                SendState::Accepted {
                    route: route.ok_or(InputMessageError::MissingRoute)?,
                    submission: submission.ok_or(InputMessageError::MissingReceipt)?,
                }
            }
            InputStatus::Failed => SendState::Failed {
                route,
                submission,
                reservation,
                error: error.ok_or(InputMessageError::MissingReason)?,
            },
        })
    }
}

impl Serialize for InputMessage {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        use serde::ser::SerializeStruct;

        let field_count =
            12 + usize::from(self.authored.is_some()) + usize::from(self.turn.is_some());
        let mut record = serializer.serialize_struct("InputRecord", field_count)?;
        record.serialize_field("id", &self.id)?;
        record.serialize_field("revision", &self.revision)?;
        record.serialize_field("text", &self.text)?;
        record.serialize_field("purpose", &self.kind)?;
        record.serialize_field("attachments", &self.attachments)?;
        record.serialize_field("config", &self.config)?;
        record.serialize_field("intent", &self.intent)?;
        if let Some(authored) = &self.authored {
            record.serialize_field("authored", authored)?;
        }
        if let Some(turn) = &self.turn {
            record.serialize_field("turn", turn)?;
        }
        record.serialize_field("delivery", &self.status())?;
        record.serialize_field("route", &self.route())?;
        record.serialize_field("reservation", &self.reservation())?;
        record.serialize_field("submission_id", &self.submission_id())?;
        record.serialize_field("error", &self.error())?;
        record.end()
    }
}
