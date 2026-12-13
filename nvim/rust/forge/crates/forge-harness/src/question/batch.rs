//! Validate an indivisible set of user decisions before owner admission.

use crate::error::{Result, ensure};
use serde::{Deserialize, Serialize};

use super::{QuestionAction, QuestionAnswer, QuestionCommand, QuestionId};

/// Restrict batch entries to decisions; clarification and corrections remain independent.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum DecisionAction {
    Answer { answer: QuestionAnswer },
    Dismiss,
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

/// An ordered, nonempty set with one operation identity and no duplicate questions.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(try_from = "AnswerBatch")]
pub(crate) struct QuestionBatch {
    operation_id: String,
    answers: Vec<QuestionDecision>,
}

/// Submit a decision set for validation as one operation.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct AnswerBatch {
    pub operation_id: String,
    pub answers: Vec<QuestionDecision>,
}

impl forge_protocol::RpcRequest for AnswerBatch {
    const METHOD: &'static str = "session.active.question.answer_batch";
    type Response = super::QuestionSnapshot;
}

impl QuestionBatch {
    /// Get the receipt identity for the complete submission.
    pub(crate) fn operation_id(&self) -> &str {
        &self.operation_id
    }

    /// Get the first target for owner-event tracing.
    pub(crate) fn first_question(&self) -> &QuestionId {
        &self.answers[0].question_id
    }

    /// Expand decisions for the shared mutation engine without committing between them.
    pub(super) fn into_commands(self) -> Vec<QuestionCommand> {
        self.answers
            .into_iter()
            .enumerate()
            .map(|(index, answer)| QuestionCommand {
                operation_id: format!("{}:{index}", self.operation_id),
                question_id: answer.question_id,
                revision: answer.revision,
                attachments: answer.attachments,
                action: match answer.action {
                    DecisionAction::Answer { answer } => QuestionAction::Answer { answer },
                    DecisionAction::Dismiss => QuestionAction::Dismiss,
                },
            })
            .collect()
    }
}

impl TryFrom<AnswerBatch> for QuestionBatch {
    type Error = crate::error::HarnessError;

    /// Reject incomplete and ambiguous batches before entering the owner queue.
    fn try_from(request: AnswerBatch) -> Result<Self> {
        ensure!(
            !request.operation_id.trim().is_empty(),
            "question operation identity is required"
        );
        ensure!(!request.answers.is_empty(), "question batch is empty");
        let mut ids = std::collections::BTreeSet::new();
        for answer in &request.answers {
            ensure!(answer.revision > 0, "question revision is required");
            ensure!(
                ids.insert(answer.question_id.as_str()),
                "duplicate question in batch"
            );
        }
        Ok(Self {
            operation_id: request.operation_id,
            answers: request.answers,
        })
    }
}
