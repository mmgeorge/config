//! Add questions to the current exchange and recover their IDs on a retry.

use crate::error::{Result, ensure};
use serde::{Deserialize, Serialize};

use super::{
    QuestionContent, QuestionId, QuestionOption, QuestionRecord,
    QuestionRequirement, QuestionResolution,
};

/// Describe model input before Harness assigns canonical identities.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct QuestionDraft {
    pub(crate) header: String,
    pub(crate) question: String,
    #[serde(default)]
    pub(crate) requirement: QuestionRequirement,
    #[serde(default)]
    pub(crate) options: Vec<crate::plan::PlanQuestionOption>,
}

/// Distinguish work that can resume from a read-only question discussion.
pub(crate) enum QuestionOrigin<'task> {
    Chat,
    Task(&'task crate::task::Task),
    Discussion(Option<&'task crate::task::Task>),
    Tool(Option<&'task crate::task::Task>),
}

/// Hash the original creation fields in their persisted order.
pub(super) fn creation_digest(
    exchange_id: &str,
    origin: &QuestionOrigin<'_>,
    drafts: &[QuestionDraft],
) -> Result<String> {
    let source = match origin {
        QuestionOrigin::Chat => "chat",
        QuestionOrigin::Task(_) => "task",
        QuestionOrigin::Discussion(_) => "discussion",
        QuestionOrigin::Tool(_) => "tool",
    };
    forge_plan::digest_serialized(&(
        2_u8,
        exchange_id,
        source,
        origin.task().map(|task| task.id.as_str()),
        drafts,
    ))
    .map_err(Into::into)
}

impl QuestionOrigin<'_> {
    /// Assign stable identities and task attribution to new questions.
    pub(super) fn questions(
        &self,
        operation_id: &str,
        exchange_id: &str,
        drafts: Vec<QuestionDraft>,
    ) -> Result<Vec<QuestionRecord>> {
        let task = self.task();
        let mut questions = Vec::with_capacity(drafts.len());
        for (index, draft) in drafts.into_iter().enumerate() {
            questions.push(QuestionRecord {
                id: QuestionId::for_operation(operation_id, index),
                exchange_id: exchange_id.into(),
                task_id: task.map(|task| task.id.as_str().into()),
                phase: task.map(crate::task::Task::phase),
                requirement: draft.requirement,
                content: draft.into_content(1)?,
                previous: Vec::new(),
                resolution: QuestionResolution::Pending,
                discussion: Vec::new(),
            });
        }
        Ok(questions)
    }

    /// Get task attribution without allowing a follow-up for discussion.
    pub(super) fn task(&self) -> Option<&crate::task::Task> {
        match self {
            Self::Chat => None,
            Self::Task(task) => Some(task),
            Self::Discussion(task) | Self::Tool(task) => *task,
        }
    }
}

impl QuestionDraft {
    pub(super) fn into_content(self, revision: u64) -> Result<QuestionContent> {
        ensure!(
            !self.header.trim().is_empty() && !self.question.trim().is_empty(),
            "question heading and text are required"
        );
        let mut options = Vec::new();
        for (index, option) in self.options.into_iter().enumerate() {
            ensure!(!option.label.trim().is_empty(), "choice label is empty");
            options.push(QuestionOption {
                id: format!("{revision}:{index}"),
                label: option.label,
                description: option.description,
                recommended: option.recommended,
            });
        }
        Ok(QuestionContent {
            revision,
            header: self.header,
            question: self.question,
            options,
        })
    }
}
