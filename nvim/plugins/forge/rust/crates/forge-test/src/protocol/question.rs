//! Replies to session questions.
use forge_exchange::question::{QuestionAnswer, QuestionId, QuestionRecord, QuestionSnapshot};
use forge_protocol::RpcRequest;
use serde::Serialize;

/// Address one revision of an ordinary session question.
#[derive(Serialize)]
pub struct Answer {
    command: QuestionCommand,
}

impl Answer {
    /// Ask for clarification without resolving the question.
    pub fn clarify(operation_id: &str, question: &QuestionRecord, text: &str) -> Self {
        Self::new(
            operation_id,
            question,
            QuestionAction::Clarify { text: text.into() },
        )
    }

    /// Submit a selected option or a freeform response.
    pub fn resolve(operation_id: &str, question: &QuestionRecord, answer: QuestionAnswer) -> Self {
        Self::new(operation_id, question, QuestionAction::Answer { answer })
    }

    fn new(operation_id: &str, question: &QuestionRecord, action: QuestionAction) -> Self {
        Self {
            command: QuestionCommand {
                operation_id: operation_id.into(),
                question_id: question.id.clone(),
                revision: question.content.revision,
                action,
            },
        }
    }
}

impl RpcRequest for Answer {
    const METHOD: &'static str = "session.active.question.answer";
    type Response = QuestionSnapshot;
}

#[derive(Serialize)]
struct QuestionCommand {
    operation_id: String,
    question_id: QuestionId,
    revision: u64,
    action: QuestionAction,
}

#[derive(Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum QuestionAction {
    Answer { answer: QuestionAnswer },
    Clarify { text: String },
}
