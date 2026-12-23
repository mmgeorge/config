//! Validate plan-question decisions before admitting them to the session owner.

use forge_protocol::message::{Request, SessionEvent};
use serde::{Deserialize, Serialize};
use serde_json::value::RawValue;

use crate::session::state::{ActiveElicitation, ElicitationOwner};

use super::{PlanElicitation, PlanQuestionResponse};

/// Select the persisted question source without exposing storage paths to callers.
#[derive(Clone, Copy, Deserialize, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanQuestionOwner {
    /// The question set belongs to one exchange's persisted workflow state.
    Interaction,
    /// The question set belongs to the selected plan's planning decisions.
    Plan,
    /// The question set belongs to revision-scoped plan review evidence.
    #[serde(alias = "plan_acceptance")]
    PlanReview,
}

impl PlanQuestionOwner {
    /// Get the presentation owner corresponding to this selected source.
    pub(crate) fn elicitation_owner(self) -> ElicitationOwner {
        match self {
            Self::Interaction => ElicitationOwner::Interaction,
            Self::Plan => ElicitationOwner::Plan,
            Self::PlanReview => ElicitationOwner::PlanReview,
        }
    }
}

/// Distinguish ingress, stale authority, retry conflicts, and persistence failures.
#[derive(Debug, thiserror::Error)]
pub(crate) enum PlanQuestionAnswerError {
    /// The external answer or its response does not match the supported request schema.
    #[error("question answer request is invalid")]
    InvalidRequest(#[source] serde_json::Error),
    /// An operation, source, set, question, writer, or revision cannot identify valid authority.
    #[error("question answer requires nonempty identities and a positive revision")]
    InvalidIdentity,
    /// An immutable operation identity already belongs to a different answer payload.
    #[error("question answer identity was reused for another response")]
    IdentityConflict,
    /// The selected question source or its dependent planning task no longer accepts answers.
    #[error("question owner is no longer awaiting this answer")]
    TargetMissing,
    /// The selected content revision or question set differs from the stored source.
    #[error("question set changed before the answer could commit")]
    Changed,
    /// A saved result cannot be decoded using the historical answer-result schema.
    #[error("stored question answer result is invalid")]
    ReceiptCodec(#[source] serde_json::Error),
    /// A saved result identifies another operation, source, or question set.
    #[error("stored question answer result does not match its request")]
    ReceiptMismatch,
    /// The response is not valid for its identified question or dependent task state.
    #[error("question answer cannot be applied")]
    InvalidAnswer(#[source] crate::error::HarnessError),
    /// Existing persistence/publication infrastructure could not certify the answer state.
    #[error("question answer state could not be read or committed")]
    State(#[source] crate::error::HarnessError),
}

impl PlanQuestionAnswerError {
    /// Get a stable error code without interpreting diagnostic strings.
    pub(crate) fn code(&self) -> &'static str {
        match self {
            Self::InvalidRequest(_) | Self::InvalidIdentity => "question_answer_invalid",
            Self::IdentityConflict => "question_answer_identity_conflict",
            Self::TargetMissing => "question_target_missing",
            Self::Changed => "question_revision_changed",
            Self::ReceiptCodec(_) | Self::ReceiptMismatch => "question_answer_receipt_invalid",
            Self::InvalidAnswer(_) => "question_answer_rejected",
            Self::State(_) => "question_answer_state_unavailable",
        }
    }
}

impl From<rusqlite::Error> for PlanQuestionAnswerError {
    /// Preserve the SQL cause while keeping the public storage failure category stable.
    fn from(error: rusqlite::Error) -> Self {
        Self::State(error.into())
    }
}

impl From<serde_json::Error> for PlanQuestionAnswerError {
    /// Preserve failures encoding or reading the stored answer state.
    fn from(error: serde_json::Error) -> Self {
        Self::State(error.into())
    }
}

/// Distinguish a newly encoded answer from an immutable historical response representation.
enum AnswerReceipt {
    Current,
    // A typed replay would change plan_acceptance to plan_review and supply defaults
    // such as answer_revision and resolution_source that old receipts omitted.
    Historical(PlanAnswerReceipt<Box<RawValue>>),
}

/// A validated answer before any source attachments are rendered.
#[derive(Clone)]
pub(crate) struct PlanQuestionAnswerRequest {
    request: AnswerPlanQuestion,
}

impl TryFrom<AnswerPlanQuestion> for PlanQuestionAnswerRequest {
    type Error = PlanQuestionAnswerError;
    fn try_from(request: AnswerPlanQuestion) -> Result<Self, Self::Error> {
        Self::validated(request)
    }
}

impl PlanQuestionAnswerRequest {
    pub(crate) fn parse(receipt: &Request) -> Result<Self, PlanQuestionAnswerError> {
        let request = receipt
            .decode_params::<AnswerPlanQuestion>()
            .map_err(PlanQuestionAnswerError::InvalidRequest)?;
        Self::try_from(request)
    }

    pub(crate) fn skip(receipt: &Request) -> Result<Self, PlanQuestionAnswerError> {
        #[derive(Deserialize)]
        struct Skip {
            operation_id: String,
            target: PlanQuestionTarget,
            question_id: String,
            #[serde(default)]
            attachments: Vec<crate::attachment::AttachmentSelection>,
            answer_order: Option<(String, u64)>,
        }
        let skip = receipt
            .decode_params::<Skip>()
            .map_err(PlanQuestionAnswerError::InvalidRequest)?;
        let request = AnswerPlanQuestion {
            operation_id: skip.operation_id,
            target: skip.target,
            question_id: skip.question_id,
            response: PlanQuestionResponse::Skipped,
            attachments: skip.attachments,
            answer_order: skip.answer_order,
        };
        Self::try_from(request)
    }

    fn validated(request: AnswerPlanQuestion) -> Result<Self, PlanQuestionAnswerError> {
        if [
            request.operation_id.as_str(),
            request.target.id.as_str(),
            request.target.set_id.as_str(),
            request.question_id.as_str(),
        ]
        .iter()
        .any(|id| id.trim().is_empty())
            || request.target.revision == 0
            || request
                .answer_order
                .as_ref()
                .is_some_and(|(writer, _)| writer.trim().is_empty())
        {
            return Err(PlanQuestionAnswerError::InvalidIdentity);
        }
        Ok(Self { request })
    }

    /// Get the immutable operation identity used by answer receipts and owner logging.
    pub(crate) fn operation_id(&self) -> &str {
        &self.request.operation_id
    }

    /// Get the normalized storage source selected at ingress.
    pub(crate) fn owner(&self) -> PlanQuestionOwner {
        self.request.target.owner
    }

    /// Get the selected source identity without allowing queued work to choose a newer source.
    pub(crate) fn source_id(&self) -> &str {
        &self.request.target.id
    }

    /// Get the selected question set identity.
    pub(crate) fn set_id(&self) -> &str {
        &self.request.target.set_id
    }

    /// Get the positive question-content revision observed by the caller.
    pub(crate) fn revision(&self) -> u32 {
        self.request.target.revision
    }

    /// Get the selected question within its immutable set.
    pub(crate) fn question_id(&self) -> &str {
        &self.request.question_id
    }

    /// Get the normalized user response, including explicit skipping.
    pub(crate) fn response(&self) -> &PlanQuestionResponse {
        &self.request.response
    }

    /// Check whether the answer includes explicit source selections.
    pub(crate) fn needs_prompt_preparation(&self) -> bool {
        !self.request.attachments.is_empty()
            || self.authored_text().is_some_and(|text| {
                matches!(
                    crate::session::provider::parse_user_input(text),
                    forge_provider_api::PromptInput::Skill { .. }
                )
            })
    }

    fn authored_text(&self) -> Option<&str> {
        match &self.request.response {
            PlanQuestionResponse::Other { text } => Some(text),
            PlanQuestionResponse::Selected { feedback, .. } => feedback.as_deref(),
            PlanQuestionResponse::Skipped => None,
        }
    }

    /// Render source selections into the committed response, leaving the receipt intact.
    pub(crate) fn prepare_prompt(
        &mut self,
        providers: forge_provider_api::registry::ProviderCatalog,
        data_root: &std::path::Path,
        workspace: &str,
        session_id: &str,
        provider: &str,
    ) -> Result<(), PlanQuestionAnswerError> {
        let text = match &mut self.request.response {
            PlanQuestionResponse::Other { text } => text,
            PlanQuestionResponse::Selected {
                feedback: Some(text),
                ..
            } if !text.trim().is_empty() => text,
            _ => {
                return Err(PlanQuestionAnswerError::InvalidAnswer(
                    crate::error::HarnessError::Rejected(
                        "only freeform question replies accept attachments".to_string(),
                    ),
                ));
            }
        };
        *text = crate::skill::expand_text_prompt(
            providers, data_root, workspace, session_id, provider, text,
        )
        .map_err(PlanQuestionAnswerError::InvalidAnswer)?;
        let references = crate::attachment::render_source_references(
            std::path::Path::new(workspace),
            std::mem::take(&mut self.request.attachments),
        )
        .map_err(PlanQuestionAnswerError::InvalidAnswer)?;
        if !references.is_empty() {
            if !text.trim().is_empty() {
                text.push_str("\n\n");
            }
            text.push_str(&references);
        }
        Ok(())
    }

    /// Get the optional writer-local answer sequence used to reject late answers.
    pub(crate) fn answer_order(&self) -> Option<&(String, u64)> {
        self.request.answer_order.as_ref()
    }

    pub(crate) fn receipt(&self) -> &AnswerPlanQuestion {
        &self.request
    }
}

/// Publish the committed answer with the same wire shape as historical receipts.
pub(crate) struct PlanQuestionAnswerCommit {
    answer: PlanAnswerReceipt,
    receipt: AnswerReceipt,
}

impl PlanQuestionAnswerCommit {
    pub(crate) fn active_elicitation(&self) -> &ActiveElicitation {
        &self.answer.active_elicitation
    }

    /// Get the interaction update from a new commit without replaying an old answer.
    pub(crate) fn committed_interaction(&self) -> Option<(&str, &PlanElicitation)> {
        if !matches!(self.receipt, AnswerReceipt::Current) {
            return None;
        }
        let id = self.answer.active_elicitation.exchange_id.as_deref()?;
        Some((id, &self.answer.active_elicitation.elicitation))
    }

    /// Create a committed result from the validated request and its stored question state.
    pub(crate) fn new(
        request: &PlanQuestionAnswerRequest,
        elicitation: PlanElicitation,
    ) -> Result<Self, PlanQuestionAnswerError> {
        if elicitation.question_set.id != request.set_id()
            || elicitation.revision != request.revision()
        {
            return Err(PlanQuestionAnswerError::Changed);
        }
        let owner = request.owner().elicitation_owner();
        Ok(Self {
            receipt: AnswerReceipt::Current,
            answer: PlanAnswerReceipt {
                operation_id: request.operation_id().into(),
                active_elicitation: ActiveElicitation {
                    owner,
                    plan_id: match owner {
                        ElicitationOwner::Interaction => None,
                        ElicitationOwner::Plan | ElicitationOwner::PlanReview => {
                            Some(request.source_id().into())
                        }
                    },
                    exchange_id: match owner {
                        ElicitationOwner::Interaction => Some(request.source_id().into()),
                        ElicitationOwner::Plan | ElicitationOwner::PlanReview => None,
                    },
                    elicitation,
                },
            },
        })
    }

    /// Decode and validate an old result before returning its original committed answer snapshot.
    pub(crate) fn recover(
        request: &PlanQuestionAnswerRequest,
        encoded: &str,
    ) -> Result<Self, PlanQuestionAnswerError> {
        let receipt: PlanAnswerReceipt<Box<RawValue>> =
            crate::codec::from_str(encoded).map_err(PlanQuestionAnswerError::ReceiptCodec)?;
        let stored: ActiveElicitation = crate::codec::from_str(receipt.active_elicitation.get())
            .map_err(PlanQuestionAnswerError::ReceiptCodec)?;
        let mut committed = Self::new(request, stored.elicitation)
            .map_err(|_| PlanQuestionAnswerError::ReceiptMismatch)?;
        let expected = &committed.answer;
        if receipt.operation_id != expected.operation_id
            || stored.owner != expected.active_elicitation.owner
            || stored.plan_id != expected.active_elicitation.plan_id
            || stored.exchange_id != expected.active_elicitation.exchange_id
        {
            return Err(PlanQuestionAnswerError::ReceiptMismatch);
        }
        committed.receipt = AnswerReceipt::Historical(receipt);
        Ok(committed)
    }

    /// Encode the immutable notification at its wire boundary, retaining historical owner spellings.
    pub(crate) fn notification(&self, session: &str) -> Result<SessionEvent, serde_json::Error> {
        let name = forge_protocol::contract::SessionEventName::QuestionUpdated;
        match &self.receipt {
            AnswerReceipt::Current => {
                SessionEvent::new(session.to_owned(), name, self.active_elicitation())
            }
            AnswerReceipt::Historical(receipt) => {
                SessionEvent::new(session.to_owned(), name, &receipt.active_elicitation)
            }
        }
    }
}

impl Serialize for PlanQuestionAnswerCommit {
    /// Preserve historical response fields and defaults instead of rewriting an immutable retry result.
    fn serialize<Serializer>(
        &self,
        serializer: Serializer,
    ) -> Result<Serializer::Ok, Serializer::Error>
    where
        Serializer: serde::Serializer,
    {
        match &self.receipt {
            AnswerReceipt::Current => self.answer.serialize(serializer),
            AnswerReceipt::Historical(receipt) => receipt.serialize(serializer),
        }
    }
}

/// Send an answer to a specific review, plan or interaction revision.
#[derive(Clone, Deserialize, PartialEq, Serialize)]
pub struct AnswerPlanQuestion {
    pub operation_id: String,
    pub target: PlanQuestionTarget,
    pub question_id: String,
    pub response: PlanQuestionResponse,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attachments: Vec<crate::attachment::AttachmentSelection>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub answer_order: Option<(String, u64)>,
}

impl forge_protocol::RpcRequest for AnswerPlanQuestion {
    const METHOD: &'static str = "session.active.question.answer";
    type Response = PlanAnswerReceipt;
}

/// Address the exact question set shown to the user.
#[derive(Clone, Deserialize, PartialEq, Serialize)]
pub struct PlanQuestionTarget {
    pub owner: PlanQuestionOwner,
    pub id: String,
    pub set_id: String,
    pub revision: u32,
}

/// Read the original response without rewriting historical receipt fields.
#[derive(Deserialize, Serialize)]
pub struct PlanAnswerReceipt<Snapshot = ActiveElicitation> {
    pub operation_id: String,
    pub active_elicitation: Snapshot,
}
