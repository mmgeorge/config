//! Keep canonical input delivery combinations valid independently of their wire projection.

use forge_provider_api::SubmissionId;
use serde::{Deserialize, Serialize};
use serde_json::Value;

use super::{InputDelivery, InputIntent, InputPurpose, InputRoute, SteeringInputKind};

/// Author input content without granting delivery, reservation, or receipt authority.
#[derive(Clone, Debug)]
pub(crate) struct InputDraft {
    pub id: String,
    pub text: String,
    pub purpose: InputPurpose,
    pub attachments: Vec<Value>,
    pub config: Option<Value>,
    pub intent: InputIntent,
}

/// Retain content together with exactly one valid delivery phase.
#[derive(Clone, Debug, Deserialize)]
#[serde(try_from = "InputRecord")]
pub struct InputMessage {
    pub id: String,
    pub revision: u64,
    pub text: String,
    pub purpose: InputPurpose,
    pub attachments: Vec<Value>,
    pub config: Option<Value>,
    pub intent: InputIntent,
    /// Original composer content carried only until the owner admits the prompt.
    authored: Option<crate::attachment::PromptDraft>,
    /// Original prompt retained by the canonical queue for a host-created copy.
    source_prompt: Option<String>,
    resend_of: Option<SubmissionId>,
    /// Whether the Stop that queued this resend copy still waits for its interrupt to settle.
    ///
    /// The Stop keeps the provider, which can acknowledge the stopped send until then, and an
    /// acknowledged send withdraws its copy. The copy is queued and durable from the Stop on,
    /// so a crash never loses the prompt, but whether it stays is undecided, and an editor
    /// that drew it would show a `delivery unknown` row that vanishes a moment later.
    resend_unsettled: bool,
    /// Typed Harness input for messages Harness produces, such as task entries; `text` is then
    /// its display text. A Status diff request retains its typed context here too.
    turn: Option<Box<forge_provider_api::forge::TurnInput>>,
    state: DeliveryState,
}

#[derive(Clone, Debug)]
enum DeliveryState {
    Queued {
        reservation: Option<String>,
    },
    Delivering {
        route: InputRoute,
        submission: Option<SubmissionId>,
    },
    Accepted {
        route: InputRoute,
        submission: SubmissionId,
    },
    Unknown {
        route: InputRoute,
        submission: SubmissionId,
        error: String,
    },
    Failed {
        route: Option<InputRoute>,
        submission: Option<SubmissionId>,
        reservation: Option<String>,
        error: String,
    },
}

/// Keep only the queue-owned fields changed during delivery and control transitions.
pub(super) struct DeliveryUndo {
    id: String,
    revision: u64,
    intent: InputIntent,
    source_prompt: Option<String>,
    resend_of: Option<SubmissionId>,
    resend_unsettled: bool,
    state: DeliveryState,
}

/// Own the changed input fields until its edit is durable.
pub(super) struct ContentUndo {
    text: String,
    attachments: Vec<Value>,
    config: Option<Option<Value>>,
    prompt: Option<forge_provider_api::PromptInput>,
}

/// Decode the transport representation before validating its delivery combinations.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
struct InputRecord {
    id: String,
    #[serde(default)]
    revision: u64,
    text: String,
    #[serde(default)]
    purpose: InputPurpose,
    #[serde(default)]
    attachments: Vec<Value>,
    config: Option<Value>,
    #[serde(default)]
    intent: InputIntent,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    authored: Option<crate::attachment::PromptDraft>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    resend_of: Option<SubmissionId>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    resend_unsettled: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    turn: Option<Box<forge_provider_api::forge::TurnInput>>,
    #[serde(default)]
    delivery: InputDelivery,
    route: Option<InputRoute>,
    reservation: Option<String>,
    submission_id: Option<String>,
    error: Option<String>,
}

/// Reject contradictory delivery data before it enters the canonical queue.
#[derive(Debug, thiserror::Error)]
pub enum InputMessageError {
    #[error("input delivery requires its selected route")]
    MissingRoute,
    #[error("input delivery requires its submission receipt")]
    MissingReceipt,
    #[error("failed or uncertain input requires a reason")]
    MissingReason,
    #[error("input submission identity is invalid")]
    InvalidReceipt,
    #[error("input reservation identity is empty")]
    InvalidReservation,
    #[error("input delivery contains fields belonging to another phase")]
    InvalidPhase,
    #[error("only a new user input can carry an authored draft")]
    InvalidAuthoredDraft,
}

impl InputMessage {
    /// Restore a user prompt with a fresh owner revision and validated durable delivery evidence.
    pub(crate) fn restore_prompt(
        draft: InputDraft,
        revision: u64,
        turn: Option<Box<forge_provider_api::forge::TurnInput>>,
        delivery: InputDelivery,
        route: Option<InputRoute>,
        receipt: Option<SubmissionId>,
        error: Option<String>,
    ) -> Result<Self, InputMessageError> {
        let mut message = Self::queued(draft);
        message.revision = revision;
        message.turn = turn;
        message.state = DeliveryState::validate(delivery, route, None, receipt, error)?;
        Ok(message)
    }

    /// Create new unsent content without accepting caller-supplied delivery metadata.
    pub(crate) fn queued(draft: InputDraft) -> Self {
        let InputDraft {
            id,
            text,
            purpose,
            attachments,
            config,
            intent,
        } = draft;
        Self {
            id,
            revision: 0,
            text,
            purpose,
            attachments,
            config,
            intent,
            authored: None,
            source_prompt: None,
            resend_of: None,
            resend_unsettled: false,
            turn: None,
            state: DeliveryState::Queued { reservation: None },
        }
    }

    /// Attach the original composer draft to a new user input request.
    pub(crate) fn with_authored_draft(
        mut self,
        draft: Option<crate::attachment::PromptDraft>,
    ) -> Self {
        self.authored = draft;
        self
    }

    /// Borrow the original composer draft carried by the admission request.
    pub(crate) fn authored_draft(&self) -> Option<&crate::attachment::PromptDraft> {
        self.authored.as_ref()
    }

    /// Remove request-only composer content before publishing live queue state.
    pub(crate) fn take_authored_draft(&mut self) -> Option<crate::attachment::PromptDraft> {
        self.authored.take()
    }

    /// Attach the typed Harness input that this message's text labels.
    pub(crate) fn with_turn(mut self, turn: forge_provider_api::forge::TurnInput) -> Self {
        self.turn = Some(Box::new(turn));
        self
    }

    /// Get the typed Harness input, when Harness produced this message.
    pub(crate) fn turn(&self) -> Option<&forge_provider_api::forge::TurnInput> {
        self.turn.as_deref()
    }

    /// Replace queued content while retaining the original context for a Status diff request.
    pub(super) fn replace_content(
        &mut self,
        text: String,
        attachments: Vec<Value>,
        config: Option<Value>,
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

    pub(super) fn restore_content(&mut self, prior: ContentUndo) {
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

    pub(super) fn delivery_undo(&self) -> DeliveryUndo {
        DeliveryUndo {
            id: self.id.clone(),
            revision: self.revision,
            intent: self.intent.clone(),
            source_prompt: self.source_prompt.clone(),
            resend_of: self.resend_of.clone(),
            resend_unsettled: self.resend_unsettled,
            state: self.state.clone(),
        }
    }

    pub(super) fn restore_delivery(&mut self, prior: DeliveryUndo) {
        self.id = prior.id;
        self.revision = prior.revision;
        self.intent = prior.intent;
        self.source_prompt = prior.source_prompt;
        self.resend_of = prior.resend_of;
        self.resend_unsettled = prior.resend_unsettled;
        self.state = prior.state;
    }

    /// Permit unsuccessful check evidence through the check-running input gate.
    pub(crate) fn reports_check_failure(&self) -> bool {
        matches!(self.purpose, InputPurpose::CheckResult { .. })
            && self.turn().is_some_and(|input| {
                input.check_results().any(|result| {
                    matches!(
                        result.state,
                        forge_provider_api::forge::CheckResultState::Failed
                            | forge_provider_api::forge::CheckResultState::Blocked
                    )
                })
            })
    }

    /// Admit a direct user prompt alongside a running check.
    pub(crate) fn is_direct_prompt(&self) -> bool {
        self.intent == InputIntent::Auto && matches!(self.purpose, InputPurpose::User)
    }

    /// Classify input that can target an invocation independently of queued follow-ups.
    pub(crate) fn steering_kind(&self) -> Option<SteeringInputKind> {
        if self.intent != InputIntent::Auto
            || self.config.is_some()
            || self.text.trim().is_empty()
            || self.text == "/compact"
        {
            return None;
        }
        match &self.purpose {
            InputPurpose::User => Some(SteeringInputKind::User),
            InputPurpose::Question { .. } => Some(SteeringInputKind::Question),
            InputPurpose::CheckResult { .. } => Some(SteeringInputKind::CheckResult),
            _ => None,
        }
    }

    /// Identify a user steer the queue can still retain or return to the next turn.
    pub(crate) fn is_pending_steering(&self) -> bool {
        self.is_direct_prompt()
            && self.config.is_none()
            && is_user_steering_text(&self.text)
            && match self.delivery() {
                InputDelivery::Queued => self.reservation().is_none(),
                InputDelivery::Delivering => self.route() == Some(InputRoute::Steering),
                InputDelivery::Accepted | InputDelivery::Failed | InputDelivery::Unknown => false,
            }
    }

    /// Report whether a Stop that retracts this message leaves its unsent copy at its position.
    ///
    /// A follow-up, or the resend copy of a stopped prompt, runs in queue order, so the entries
    /// behind it were submitted after it and its copy stays ahead of them. Like any failed
    /// entry at the head, the copy holds them until the user retries, edits, or removes it. An
    /// automatic prompt ran ahead of the queue instead, and holds no place among its entries.
    pub(super) fn keeps_queue_place(&self) -> bool {
        self.intent == InputIntent::Queue
    }

    /// Create the unsent entry that keeps a retracted prompt's content under a new identity.
    ///
    /// The provider journal answers a later preparation of an identity it has seen with that
    /// identity's record, and a retracted prompt's record can be `Accepted`, so a retry under the
    /// old identity would never be sent. The entry stays failed, which no owner delivers, until
    /// the user retries, edits, or removes it. It becomes a follow-up whatever the prompt's
    /// intent was, because the user stopped the prompt: a retry must wait its turn in the queue
    /// instead of steering active work, and a newer prompt must not wait behind it.
    pub(crate) fn retracted_copy(&self, id: String) -> Self {
        self.recoverable_copy(
            id,
            "Interrupted before the model replied. Retry to send it again.",
        )
    }

    pub(super) fn recoverable_copy(&self, id: String, reason: &str) -> Self {
        let Self {
            id: _,
            revision: _,
            text,
            purpose,
            attachments,
            config,
            intent: _,
            authored: _,
            source_prompt,
            resend_of: _,
            resend_unsettled: _,
            turn,
            state: _,
        } = self;
        Self {
            id,
            revision: 1,
            text: text.clone(),
            purpose: purpose.clone(),
            attachments: attachments.clone(),
            config: config.clone(),
            intent: InputIntent::Queue,
            authored: None,
            source_prompt: Some(source_prompt.clone().unwrap_or_else(|| self.id.clone())),
            resend_of: None,
            resend_unsettled: false,
            turn: turn.clone(),
            state: DeliveryState::Failed {
                route: None,
                submission: None,
                reservation: None,
                error: reason.into(),
            },
        }
    }

    /// Give an uncertain send a fresh identity while retaining its previous receipt.
    ///
    /// `unsettled` marks a copy whose Stop keeps the provider and still waits for its
    /// interrupt, which decides whether the copy stays. See [`Self::resend_unsettled`].
    pub(crate) fn queue_resend(&mut self, previous: SubmissionId, unsettled: bool) {
        if self.source_prompt.is_none() {
            self.source_prompt = Some(self.id.clone());
        }
        self.id = format!("resend:{}", previous.as_str());
        self.intent = InputIntent::Queue;
        self.resend_of = Some(previous);
        self.queue();
        self.resend_unsettled = unsettled;
    }

    /// Access canonical source attribution for a copy made during Stop.
    pub(crate) fn source_prompt(&self) -> Option<&str> {
        self.source_prompt.as_deref()
    }

    /// A Stop receipt can be recovered explicitly while later prompts remain eligible.
    pub(crate) fn is_stop_return(&self) -> bool {
        self.id.starts_with(super::STOP_DRAFT_PREFIX)
            && self.error() == Some(super::STOP_DRAFT_RESTORED)
    }

    /// Keep Stop recovery available while later input is eligible for automatic delivery.
    pub(crate) fn requires_explicit_stop_recovery(&self) -> bool {
        self.is_stop_return()
            || self.resend_receipt().is_some() && self.error() == Some(super::STOP_OPENING_UNKNOWN)
    }

    /// Get the former provider receipt while this entry represents an uncertain resend.
    pub(crate) fn resend_receipt(&self) -> Option<&SubmissionId> {
        self.resend_of.as_ref()
    }

    /// Restore committed copy attribution without reviving a previous owner's interrupt wait.
    pub(crate) fn restore_copy_source(&mut self, prompt: String, receipt: Option<SubmissionId>) {
        self.source_prompt = Some(prompt);
        self.resend_of = receipt;
    }

    /// Get whether this entry is the unsent copy a Stop queued for a prompt of unknown delivery.
    pub(crate) fn awaits_resend(&self) -> bool {
        self.resend_of.is_some() && matches!(self.state, DeliveryState::Queued { .. })
    }

    /// Get whether the Stop that queued this resend copy has not settled its interrupt yet.
    pub(crate) fn resend_unsettled(&self) -> bool {
        self.resend_unsettled && self.awaits_resend()
    }

    /// Record that the Stop's interrupt settled without an acknowledgment of the stopped send.
    pub(super) fn settle_resend(&mut self) {
        self.resend_unsettled = false;
    }

    /// Get whether this entry is the unsent copy a Stop queued for the send `previous` names.
    pub(super) fn awaits_resend_of(&self, previous: &SubmissionId) -> bool {
        self.awaits_resend() && self.resend_of.as_ref() == Some(previous)
    }

    /// Consume content independently of the queue's delivery authority.
    pub(crate) fn into_draft(self) -> InputDraft {
        let Self {
            id,
            revision: _,
            text,
            purpose,
            attachments,
            config,
            intent,
            authored: _,
            source_prompt: _,
            resend_of: _,
            resend_unsettled: _,
            turn: _,
            state: _,
        } = self;
        InputDraft {
            id,
            text,
            purpose,
            attachments,
            config,
            intent,
        }
    }

    /// Get the presentation category for the current phase.
    pub fn delivery(&self) -> InputDelivery {
        match self.state {
            DeliveryState::Queued { .. } => InputDelivery::Queued,
            DeliveryState::Delivering { .. } => InputDelivery::Delivering,
            DeliveryState::Accepted { .. } => InputDelivery::Accepted,
            DeliveryState::Unknown { .. } => InputDelivery::Unknown,
            DeliveryState::Failed { .. } => InputDelivery::Failed,
        }
    }

    /// Get the delivery route once the owner has selected it.
    pub fn route(&self) -> Option<InputRoute> {
        match self.state {
            DeliveryState::Queued { .. } => None,
            DeliveryState::Delivering { route, .. }
            | DeliveryState::Accepted { route, .. }
            | DeliveryState::Unknown { route, .. } => Some(route),
            DeliveryState::Failed { route, .. } => route,
        }
    }

    /// Get the current editor reservation, available only before delivery.
    pub fn reservation(&self) -> Option<&str> {
        match &self.state {
            DeliveryState::Queued { reservation } | DeliveryState::Failed { reservation, .. } => {
                reservation.as_deref()
            }
            DeliveryState::Delivering { .. }
            | DeliveryState::Accepted { .. }
            | DeliveryState::Unknown { .. } => None,
        }
    }

    /// Get the exact submission identity bound by the owner.
    pub fn submission_id(&self) -> Option<&str> {
        self.submission().map(SubmissionId::as_str)
    }

    fn submission(&self) -> Option<&SubmissionId> {
        match &self.state {
            DeliveryState::Queued { .. } => None,
            DeliveryState::Delivering { submission, .. }
            | DeliveryState::Failed { submission, .. } => submission.as_ref(),
            DeliveryState::Accepted { submission, .. }
            | DeliveryState::Unknown { submission, .. } => Some(submission),
        }
    }

    /// Get the normalized failure reason without manufacturing a failure for cancelled input.
    pub fn error(&self) -> Option<&str> {
        match &self.state {
            DeliveryState::Unknown { error, .. } | DeliveryState::Failed { error, .. } => {
                Some(error)
            }
            DeliveryState::Queued { .. }
            | DeliveryState::Delivering { .. }
            | DeliveryState::Accepted { .. } => None,
        }
    }

    /// Reset edited or explicitly retried content to unsent state, retiring old receipt authority.
    pub(super) fn queue(&mut self) {
        self.state = DeliveryState::Queued { reservation: None };
        self.resend_unsettled = false;
    }

    /// Claim unsent content for the route chosen by the exchange owner.
    pub(super) fn claim(&mut self, route: InputRoute) {
        self.state = DeliveryState::Delivering {
            route,
            submission: None,
        };
        // A claimed copy is being sent, so no Stop decides its place in the queue any more.
        self.resend_unsettled = false;
    }

    /// Reserve or release only content whose delivery has not begun.
    pub(super) fn reserve(&mut self, reservation: Option<String>) -> Result<(), InputMessageError> {
        if reservation.as_ref().is_some_and(String::is_empty) {
            return Err(InputMessageError::InvalidReservation);
        }
        match &mut self.state {
            DeliveryState::Queued {
                reservation: current,
            }
            | DeliveryState::Failed {
                reservation: current,
                ..
            } => {
                *current = reservation;
                Ok(())
            }
            DeliveryState::Delivering { .. }
            | DeliveryState::Accepted { .. }
            | DeliveryState::Unknown { .. } => Err(InputMessageError::InvalidPhase),
        }
    }

    /// Validate the complete replacement phase before changing canonical delivery state.
    pub(super) fn set_delivery(
        &mut self,
        delivery: InputDelivery,
        submission: Option<String>,
        error: Option<String>,
    ) -> Result<(), InputMessageError> {
        self.state = if delivery == InputDelivery::Queued {
            DeliveryState::Queued { reservation: None }
        } else {
            let submission = match submission {
                Some(id) => Some(
                    SubmissionId::try_from(id).map_err(|_| InputMessageError::InvalidReceipt)?,
                ),
                None => self.submission().cloned(),
            };
            DeliveryState::validate(
                delivery,
                self.route(),
                self.reservation().map(str::to_owned),
                submission,
                error,
            )?
        };
        Ok(())
    }
}

/// Identify literal authored text that a steering interrupt can carry.
pub(crate) fn is_user_steering_text(text: &str) -> bool {
    let text = text.trim();
    !text.is_empty()
        && text != "/compact"
        && (!text.starts_with('/')
            || crate::task::command::SessionCommand::parse_text(text, None)
                .is_ok_and(|command| command.is_none()))
}

impl TryFrom<InputRecord> for InputMessage {
    type Error = InputMessageError;

    fn try_from(record: InputRecord) -> Result<Self, Self::Error> {
        let InputRecord {
            id,
            revision,
            text,
            purpose,
            attachments,
            config,
            intent,
            authored,
            resend_of,
            resend_unsettled,
            turn,
            delivery,
            route,
            reservation,
            submission_id,
            error,
        } = record;
        if reservation.as_ref().is_some_and(String::is_empty) {
            return Err(InputMessageError::InvalidReservation);
        }
        if authored.is_some()
            && (!matches!(purpose, InputPurpose::User) || delivery != InputDelivery::Queued)
        {
            return Err(InputMessageError::InvalidAuthoredDraft);
        }
        let submission = submission_id
            .map(SubmissionId::try_from)
            .transpose()
            .map_err(|_| InputMessageError::InvalidReceipt)?;
        let state = DeliveryState::validate(delivery, route, reservation, submission, error)?;
        Ok(Self {
            id,
            revision,
            text,
            purpose,
            attachments,
            config,
            intent,
            authored,
            source_prompt: None,
            resend_of,
            resend_unsettled,
            turn,
            state,
        })
    }
}

impl DeliveryState {
    fn validate(
        delivery: InputDelivery,
        route: Option<InputRoute>,
        reservation: Option<String>,
        submission: Option<SubmissionId>,
        error: Option<String>,
    ) -> Result<Self, InputMessageError> {
        Ok(match delivery {
            InputDelivery::Queued => {
                if route.is_some() || submission.is_some() || error.is_some() {
                    return Err(InputMessageError::InvalidPhase);
                }
                DeliveryState::Queued { reservation }
            }
            InputDelivery::Delivering => {
                if reservation.is_some() || error.is_some() {
                    return Err(InputMessageError::InvalidPhase);
                }
                DeliveryState::Delivering {
                    route: route.ok_or(InputMessageError::MissingRoute)?,
                    submission,
                }
            }
            InputDelivery::Accepted => {
                if reservation.is_some() || error.is_some() {
                    return Err(InputMessageError::InvalidPhase);
                }
                DeliveryState::Accepted {
                    route: route.ok_or(InputMessageError::MissingRoute)?,
                    submission: submission.ok_or(InputMessageError::MissingReceipt)?,
                }
            }
            InputDelivery::Unknown => {
                if reservation.is_some() {
                    return Err(InputMessageError::InvalidPhase);
                }
                DeliveryState::Unknown {
                    route: route.ok_or(InputMessageError::MissingRoute)?,
                    submission: submission.ok_or(InputMessageError::MissingReceipt)?,
                    error: error.ok_or(InputMessageError::MissingReason)?,
                }
            }
            InputDelivery::Failed => DeliveryState::Failed {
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

        let field_count = 12
            + usize::from(self.authored.is_some())
            + usize::from(self.resend_of.is_some())
            + usize::from(self.resend_unsettled)
            + usize::from(self.turn.is_some());
        let mut record = serializer.serialize_struct("InputRecord", field_count)?;
        record.serialize_field("id", &self.id)?;
        record.serialize_field("revision", &self.revision)?;
        record.serialize_field("text", &self.text)?;
        record.serialize_field("purpose", &self.purpose)?;
        record.serialize_field("attachments", &self.attachments)?;
        record.serialize_field("config", &self.config)?;
        record.serialize_field("intent", &self.intent)?;
        if let Some(authored) = &self.authored {
            record.serialize_field("authored", authored)?;
        }
        if let Some(resend_of) = &self.resend_of {
            record.serialize_field("resend_of", resend_of)?;
        }
        if self.resend_unsettled {
            record.serialize_field("resend_unsettled", &self.resend_unsettled)?;
        }
        if let Some(turn) = &self.turn {
            record.serialize_field("turn", turn)?;
        }
        record.serialize_field("delivery", &self.delivery())?;
        record.serialize_field("route", &self.route())?;
        record.serialize_field("reservation", &self.reservation())?;
        record.serialize_field("submission_id", &self.submission_id())?;
        record.serialize_field("error", &self.error())?;
        record.end()
    }
}
