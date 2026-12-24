//! Add questions to the current exchange and recover their IDs on a retry.

use crate::error::{Result, ensure};
use crate::session::provider::ThreadScope;
use serde::{Deserialize, Serialize};

use super::{
    AnswerRoute, AskingTool, ChatContinuation, QuestionContent, QuestionId, QuestionOption,
    QuestionRecord, QuestionReplayError, QuestionRequirement, QuestionResolution, SessionQuestions,
    next_revision,
};

/// Describe model input before Harness assigns canonical identities.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct QuestionDraft {
    pub(crate) header: String,
    pub(crate) question: String,
    #[serde(default)]
    pub(crate) requirement: QuestionRequirement,
    #[serde(default)]
    pub(crate) options: Vec<crate::session::planning::PlanQuestionOption>,
}

/// Distinguish work that can resume from a read-only question discussion.
pub(crate) enum QuestionOrigin<'task> {
    Chat,
    Task(&'task crate::session::tasks::Task),
    Discussion(Option<&'task crate::session::tasks::Task>),
    Tool(Option<&'task crate::session::tasks::Task>),
}

impl SessionQuestions {
    /// Set up fixture questions without an associated native tool call.
    #[cfg(test)]
    pub(crate) fn ask(
        &self,
        operation_id: &str,
        exchange_id: &str,
        origin: QuestionOrigin<'_>,
        drafts: Vec<QuestionDraft>,
    ) -> Result<Vec<QuestionId>> {
        self.ask_with_tool(operation_id, exchange_id, origin, drafts, None)
    }

    /// Save the new questions before exposing them to the waiting tool and editor.
    pub(crate) fn ask_with_tool(
        &self,
        operation_id: &str,
        exchange_id: &str,
        origin: QuestionOrigin<'_>,
        drafts: Vec<QuestionDraft>,
        call: Option<&crate::session::QuestionToolCall>,
    ) -> Result<Vec<QuestionId>> {
        ensure!(
            !operation_id.trim().is_empty() && !exchange_id.trim().is_empty(),
            "question operation and exchange identities are required"
        );
        ensure!(!drafts.is_empty(), "at least one question is required");
        let digest = creation_digest(exchange_id, &origin, &drafts)?;
        let mut history = self.writer.lease()?;
        let transaction = history.edit_questions(&self.session_id)?;
        if let Some(task) = origin.task() {
            ensure!(
                transaction.task_revision_matches(&task.id, &task.revision)?,
                "question task changed before persistence"
            );
        }
        ensure!(
            !self.runtime().cancelled_exchanges.contains(exchange_id),
            "question execution was cancelled"
        );
        if let Some(saved) = transaction.operation(operation_id)? {
            ensure!(saved.matches_digest(&digest), "question operation identity was reused");
            let ids = transaction.created_questions(exchange_id, operation_id, drafts.len())?;
            ensure!(ids.len() == drafts.len(), QuestionReplayError::Incomplete);
            return Ok(ids);
        }

        let questions = origin.questions(operation_id, exchange_id, drafts)?;
        let revision = next_revision(self.committed().snapshot.revision)?;
        transaction.set_next_revision(revision)?;
        let tool = call.and_then(|call| call.item_id().map(|item| (call, item)));
        if let Some((call, _)) = tool {
            let scope = call.scope();
            ensure!(
                scope.thread().session_id().as_str() == self.session_id
                    && scope.exchange_id.as_str() == exchange_id,
                "question tool changed its original exchange"
            );
        }
        let now = crate::session::provider::retry::now_ms();
        for question in &questions {
            transaction.add_question(question, now)?;
            if let Some((call, item)) = tool {
                transaction.attach_tool(
                    &question.id, &call.scope().turn_id, item, call.saved_tool_id(),
                )?;
            }
        }
        transaction.commit_operation(operation_id, &digest, revision)?;

        let ids: Vec<_> = questions.iter().map(|question| question.id.clone()).collect();
        if let Some((call, item)) = tool {
            let asking = AskingTool {
                exchange_id: exchange_id.into(),
                turn_id: call.scope().turn_id.as_str().into(),
                item_id: item.as_str().into(),
            };
            self.runtime().asking_tools.extend(ids.iter().map(|id| (id.clone(), asking.clone())));
        }
        if matches!(origin, QuestionOrigin::Chat)
            && questions.iter().any(|question| question.requirement == QuestionRequirement::Required)
        {
            self.runtime().chat_continuation
                .entry(exchange_id.into())
                .or_insert(ChatContinuation::Waiting);
        }
        self.committed().append(revision, questions);
        self.changed.send_replace(revision);
        Ok(ids)
    }

    /// Replay a creation without requiring the original invocation to remain live.
    pub(crate) fn replay_creation(
        &self,
        operation_id: &str,
        exchange_id: &str,
        origin: QuestionOrigin<'_>,
        drafts: &[QuestionDraft],
    ) -> std::result::Result<Option<Vec<QuestionId>>, QuestionReplayError> {
        let history = self.writer.lease()?;
        let transaction = history.read_questions(&self.session_id)?;
        let Some(saved) = transaction.operation(operation_id)? else {
            return Ok(None);
        };
        if !saved.matches_digest(&creation_digest(exchange_id, &origin, drafts)?) {
            return Err(QuestionReplayError::IdentityConflict);
        }
        let ids = transaction.created_questions(exchange_id, operation_id, drafts.len())?;
        if ids.len() != drafts.len() {
            return Err(QuestionReplayError::Incomplete);
        }
        Ok(Some(ids))
    }
}

/// Hash the original creation fields in their persisted order.
fn creation_digest(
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
    fn questions(
        &self,
        operation_id: &str,
        exchange_id: &str,
        drafts: Vec<QuestionDraft>,
    ) -> Result<Vec<QuestionRecord>> {
        let task = self.task();
        let answer_route = if matches!(self, Self::Tool(_)) {
            AnswerRoute::ToolResult
        } else {
            AnswerRoute::Message
        };
        let mut questions = Vec::with_capacity(drafts.len());
        for (index, draft) in drafts.into_iter().enumerate() {
            questions.push(QuestionRecord {
                id: QuestionId::for_operation(operation_id, index),
                exchange_id: exchange_id.into(),
                task_id: task.map(|task| task.id.as_str().into()),
                phase: task.map(crate::session::tasks::Task::phase),
                requirement: draft.requirement,
                answer_route,
                content: draft.into_content(1)?,
                previous: Vec::new(),
                resolution: QuestionResolution::Pending,
                discussion: Vec::new(),
            });
        }
        Ok(questions)
    }

    /// Get task attribution without granting discussion a continuation.
    fn task(&self) -> Option<&crate::session::tasks::Task> {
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
