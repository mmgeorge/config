//! Editor operations for durable decisions and workflow continuation.
pub use crate::plan_answer::AnswerPlanQuestion;
pub use crate::plan_answer::PlanQuestionTarget;
use crate::session::questions::QuestionCommand;
pub use forge_exchange::question::QuestionAnswer;
use forge_exchange::question::QuestionId;
pub use forge_exchange::question::QuestionRecord;
pub use forge_exchange::question::QuestionResolution;
pub use forge_exchange::question::QuestionSnapshot;
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

/// Address one revision of an ordinary session question.
#[derive(Deserialize, Serialize)]
pub struct Answer {
    pub(crate) command: QuestionCommand,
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

/// Approve a plan after the user answers its review questions.
#[derive(Deserialize, Serialize)]
pub struct ContinueQuestion {
    pub operation_id: String,
    pub target: PlanQuestionTarget,
}

impl RpcRequest for ContinueQuestion {
    const METHOD: &'static str = "session.active.question.continue";
    type Response = super::TaskReceipt;
}
