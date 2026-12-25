//! Editor operations for durable decisions and workflow continuation.
pub use crate::plan_answer::{
    AnswerPlanQuestion, PlanAnswerReceipt, PlanQuestionSource, PlanQuestionTarget,
};
use crate::session::questions::{QuestionAction, QuestionCommand};
pub use forge_exchange::question::{
    QuestionAnswer, QuestionRecord, QuestionResolution, QuestionSnapshot,
};
use forge_exchange::question::QuestionId;
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

/// Address one revision of an ordinary session question.
#[derive(Deserialize, Serialize)]
pub struct Answer {
    pub(crate) command: QuestionCommand,
}

impl Answer {
    /// Ask for clarification without resolving the question.
    pub fn clarify(
        operation_id: impl Into<String>,
        question: &QuestionRecord,
        text: impl Into<String>,
    ) -> Self {
        Self::new(
            operation_id.into(),
            question,
            QuestionAction::Clarify { text: text.into() },
        )
    }

    /// Submit a selected option or a freeform response.
    pub fn resolve(
        operation_id: impl Into<String>,
        question: &QuestionRecord,
        answer: QuestionAnswer,
    ) -> Self {
        Self::new(
            operation_id.into(),
            question,
            QuestionAction::Answer { answer },
        )
    }

    fn new(operation_id: String, question: &QuestionRecord, action: QuestionAction) -> Self {
        Self {
            command: QuestionCommand {
                operation_id,
                question_id: question.id.clone(),
                revision: question.content.revision,
                action,
                attachments: Vec::new(),
            },
        }
    }
}

impl RpcRequest for Answer {
    const METHOD: &'static str = "session.active.question.answer";
    type Response = QuestionSnapshot;
}

/// Submit a decision set for validation as one operation.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct AnswerBatch {
    pub operation_id: String,
    pub answers: Vec<QuestionDecision>,
}

impl RpcRequest for AnswerBatch {
    const METHOD: &'static str = "session.active.question.answer_batch";
    type Response = QuestionSnapshot;
}

/// One answer or optional dismissal captured against the displayed revision.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct QuestionDecision {
    pub question_id: QuestionId,
    pub revision: u64,
    pub action: DecisionAction,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attachments: Vec<crate::attachment::AttachmentSelection>,
}

/// Restrict batch entries to answers and dismissals.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum DecisionAction {
    Answer { answer: QuestionAnswer },
    Dismiss,
}

/// Resume an addressed set of questions or let the owner select its pending review.
#[derive(Deserialize, Serialize, Default)]
pub struct ContinueQuestion {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub operation_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub target: Option<PlanQuestionTarget>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub message: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub completed_turn: Option<crate::task::TaskTurnId>,
}

impl RpcRequest for ContinueQuestion {
    const METHOD: &'static str = "session.active.question.continue";
    type Response = super::TaskReceipt;
}
