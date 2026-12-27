//! Validate and apply answers to plan review questions.

use forge_protocol::message::{Request, SessionEvent};
use serde::{Deserialize, Serialize};

use forge_plan::{PlanElicitation, PlanQuestionResponse};

/// Review questions and the plan they belong to.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct ActiveElicitation {
    pub(crate) plan_id: String,
    pub(crate) elicitation: PlanElicitation,
}

/// Distinguish ingress, stale authority, retry conflicts, and persistence failures.
#[derive(Debug, thiserror::Error)]
pub(crate) enum PlanQuestionAnswerError {
    /// The external answer or its response does not match the supported request schema.
    #[error("question answer request is invalid")]
    InvalidRequest(#[source] serde_json::Error),
    /// An operation, source, set, question, or writer cannot identify valid authority.
    #[error("question answer requires nonempty identities")]
    InvalidIdentity,
    /// An immutable operation identity already belongs to a different answer payload.
    #[error("question answer identity was reused for another response")]
    IdentityConflict,
    /// The selected question source or its dependent planning task no longer accepts answers.
    #[error("question owner is no longer awaiting this answer")]
    TargetMissing,
    /// The selected question set differs from the stored source.
    #[error("question set changed before the answer could commit")]
    Changed,
    /// A saved result cannot be decoded using the answer-result schema.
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

    fn validated(request: AnswerPlanQuestion) -> Result<Self, PlanQuestionAnswerError> {
        if [
            request.operation_id.as_str(),
            request.target.id.as_str(),
            request.target.set_id.as_str(),
            request.question_id.as_str(),
        ]
        .iter()
        .any(|id| id.trim().is_empty())
            || request
                .answer_order
                .as_ref()
                .is_some_and(|(writer, _)| writer.trim().is_empty())
        {
            return Err(PlanQuestionAnswerError::InvalidIdentity);
        }
        Ok(Self { request })
    }

    /// Get the operation ID used to recognize a retry.
    pub(crate) fn operation_id(&self) -> &str {
        &self.request.operation_id
    }

    /// Borrow the validated answer, preserving the submitted wording for retry comparisons.
    pub(crate) fn answer(&self) -> &AnswerPlanQuestion {
        &self.request
    }

    /// Apply this response only to its original question set.
    pub(crate) fn apply_to(
        &self,
        elicitation: &mut PlanElicitation,
    ) -> Result<(), PlanQuestionAnswerError> {
        self.check_question_set(elicitation)?;
        let question_id = self.request.question_id.as_str();
        let order = self.request.answer_order.as_ref();
        if order.is_some_and(|(writer, sequence)| {
            elicitation
                .answer_order
                .get(question_id)
                .is_some_and(|(previous_writer, previous)| {
                    previous_writer == writer && previous >= sequence
                })
        }) {
            return Ok(());
        }
        elicitation
            .answer(question_id, self.request.response.clone())
            .map_err(|error| PlanQuestionAnswerError::InvalidAnswer(error.into()))?;
        if let Some(order) = order {
            elicitation
                .answer_order
                .insert(question_id.into(), order.clone());
        }
        Ok(())
    }

    fn check_question_set(
        &self,
        elicitation: &PlanElicitation,
    ) -> Result<(), PlanQuestionAnswerError> {
        let target = &self.request.target;
        if elicitation.question_set.id != target.set_id {
            return Err(PlanQuestionAnswerError::Changed);
        }
        Ok(())
    }

    /// Check whether the answer includes explicit source selections.
    pub(crate) fn has_attachments(&self) -> bool {
        !self.request.attachments.is_empty()
    }

    /// Borrow the response text and source selections for prompt preparation.
    pub(crate) fn prompt_parts(
        &mut self,
    ) -> Result<
        (
            &mut String,
            &mut Vec<crate::attachment::AttachmentSelection>,
        ),
        PlanQuestionAnswerError,
    > {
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
        Ok((text, &mut self.request.attachments))
    }
}

/// Return the operation and the answers it committed.
#[derive(Debug, Deserialize, Serialize)]
pub struct PlanAnswerReceipt {
    pub(crate) operation_id: String,
    pub(crate) active_elicitation: ActiveElicitation,
}

impl PlanAnswerReceipt {
    /// Create a committed result from the validated request and its stored question state.
    pub(crate) fn new(
        request: &PlanQuestionAnswerRequest,
        elicitation: PlanElicitation,
    ) -> Result<Self, PlanQuestionAnswerError> {
        request.check_question_set(&elicitation)?;
        Ok(Self {
            operation_id: request.operation_id().into(),
            active_elicitation: ActiveElicitation {
                plan_id: request.answer().target.id.clone(),
                elicitation,
            },
        })
    }

    /// Decode a saved result and require it to match the retried request.
    pub(crate) fn recover(
        request: &PlanQuestionAnswerRequest,
        encoded: &str,
    ) -> Result<Self, PlanQuestionAnswerError> {
        let receipt: Self =
            crate::codec::from_str(encoded).map_err(PlanQuestionAnswerError::ReceiptCodec)?;
        if receipt.operation_id != request.operation_id()
            || receipt.active_elicitation.plan_id != request.answer().target.id
            || request
                .check_question_set(&receipt.active_elicitation.elicitation)
                .is_err()
        {
            return Err(PlanQuestionAnswerError::ReceiptMismatch);
        }
        Ok(receipt)
    }

    /// Encode the committed answers for the editor.
    pub fn notification(&self, session: &str) -> Result<SessionEvent, serde_json::Error> {
        SessionEvent::new(
            session.to_owned(),
            forge_protocol::contract::SessionEventName::QuestionUpdated,
            &self.active_elicitation,
        )
    }
}

/// Send an answer to a specific plan review question.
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
    pub id: String,
    pub set_id: String,
}
