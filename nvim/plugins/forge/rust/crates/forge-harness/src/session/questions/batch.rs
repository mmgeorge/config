//! Validate an indivisible set of user decisions before the session queues them.

use crate::error::{Result, ensure};
use crate::protocol::question::{AnswerBatch, DecisionAction, QuestionDecision};
use serde::{Deserialize, Serialize};

use super::{QuestionAction, QuestionCommand};

/// An ordered, nonempty set with one operation identity and no duplicate questions.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(try_from = "AnswerBatch")]
pub(crate) struct QuestionBatch {
    operation_id: String,
    answers: Vec<QuestionDecision>,
}

impl QuestionBatch {
    /// Get the receipt identity for the complete submission.
    pub(crate) fn operation_id(&self) -> &str {
        &self.operation_id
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

    /// Reject incomplete and ambiguous batches before entering the session queue.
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
