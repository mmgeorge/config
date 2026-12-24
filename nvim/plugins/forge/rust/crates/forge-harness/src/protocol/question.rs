//! Editor operations for durable decisions and workflow continuation.
pub use crate::session::planning::question_answer::{
    AnswerPlanQuestion, PlanAnswerReceipt, PlanQuestionSource, PlanQuestionTarget,
};
pub use crate::session::questions::batch::{AnswerBatch, DecisionAction, QuestionDecision};
use crate::session::questions::{QuestionAction, QuestionCommand};
pub use forge_exchange::question::{
    QuestionAnswer, QuestionRecord, QuestionResolution, QuestionSnapshot,
};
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
    pub completed_turn: Option<crate::session::tasks::TaskTurnId>,
}

impl RpcRequest for ContinueQuestion {
    const METHOD: &'static str = "session.active.question.continue";
    type Response = super::TaskReceipt;
}
