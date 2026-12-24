//! Select the temporary question model or resume the exchange that asked a required question.

use crate::error::{Context, Result};
use crate::session::{
    ContextUsage, Session, TurnTarget,
    input::InputKind,
    provider::{PromptMode, ProviderInput},
    questions::{AnswerRoute, QuestionMessageKind, QuestionRequirement},
    tasks::TaskStatus,
};
use crate::settings::{AskModel, SettingsStore};

use super::{StagedTurn, TurnStart};

/// Keep the display label and context usage to restore after the temporary model is done.
pub(crate) struct QuestionDiscussion {
    pub(crate) visible_text: String,
    previous_usage: Option<ContextUsage>,
}

impl Session {
    /// Select question discussion against the current question and model settings.
    pub(crate) fn prepare_question_discussion(
        &mut self,
        start: &TurnStart,
    ) -> Result<Option<QuestionDiscussion>> {
        let snapshot = self.observer.questions.snapshot();
        if !start.is_question_message() && !snapshot.required_pending()
        {
            return Ok(None);
        }
        let selection = self.read_question_model()?;
        let catalog = match (&selection.model, &start.question_catalog) {
            (Some(_), Some(catalog)) => catalog.as_slice(),
            (Some(_), None) => {
                crate::error::bail!("question model selection changed before loading the catalog")
            }
            (None, _) => &[],
        };
        let selected = selection
            .resolve(&self.info, catalog)
            .map_err(|error| crate::HarnessError::External(Box::new(error)))?;
        let visible_text = if let InputKind::Question {
            question_id,
            message_kind,
            ..
        } = &start.kind
        {
            let question = snapshot
                .questions
                .iter()
                .find(|question| &question.id == question_id)
                .context("question discussion source is missing")?;
            let label = match message_kind {
                QuestionMessageKind::Clarification => "Clarification",
                QuestionMessageKind::Answer => "Answer",
                QuestionMessageKind::Correction => "Correction",
                QuestionMessageKind::Reply => "Reply",
            };
            format!("{label}: {}", question.content.header)
        } else {
            start.text.clone()
        };
        let discussion = QuestionDiscussion {
            visible_text,
            previous_usage: self.info.context_usage.clone(),
        };
        self.question_model = Some(selected);
        self.question_discussion = true;
        Ok(Some(discussion))
    }

    /// Restore requested-model inheritance while leaving actual execution model unconfirmed.
    pub(crate) fn finish_question_discussion(
        &mut self,
        discussion: QuestionDiscussion,
    ) -> Result<()> {
        self.question_discussion = false;
        self.question_model = None;
        self.info.resolved_model = None;
        self.info.context_usage = discussion.previous_usage;
        self.save_session()
    }

    /// Continue a detached required tool answer under its original exchange and task authority.
    pub(super) fn resume_required_answer(
        &mut self,
        start: &mut TurnStart,
    ) -> Result<Option<StagedTurn>> {
        let InputKind::Question {
            question_id,
            message_kind: QuestionMessageKind::Answer,
            reply,
            additional_replies,
            ..
        } = &start.kind
        else {
            return Ok(None);
        };
        let snapshot = self.observer.questions.snapshot();
        let question = snapshot
            .questions
            .iter()
            .find(|question| &question.id == question_id)
            .context("required answer source is missing")?;
        if question.requirement != QuestionRequirement::Required
            || question.answer_route != AnswerRoute::ToolResult
        {
            return Ok(None);
        }
        // Validate the question's originating exchange and task before starting its reply.
        let exchange_id = match self.current_exchange()? {
            Some(exchange) => exchange.id.clone(),
            None => self
                .store
                .latest_exchange(&self.info.id)?
                .context("required answer lost its originating exchange")?
                .id,
        };
        crate::error::ensure!(
            exchange_id == question.exchange_id,
            "required answer cannot replace a newer exchange"
        );
        let task = self.tasks.current()?;
        crate::error::ensure!(
            task.as_ref().map(|task| task.id.as_str()) == question.task_id.as_deref(),
            "required answer task authority changed"
        );
        crate::error::ensure!(
            task.as_ref().is_none_or(|task| task.entry_accepted()
                && matches!(
                    task.status(),
                    TaskStatus::Running
                        | TaskStatus::Waiting
                )),
            "required answer task is no longer active"
        );

        let input = ProviderInput::question_replies(reply, additional_replies);
        let mode = task.as_ref().map_or(PromptMode::Chat, |task| {
            self.task_input_mode(task, start)
        });
        if let Some(task) = task.as_ref() {
            start.planning = self.planning_context(task, mode)?;
        }

        let text = start.text.clone();
        // Bind the authorization to the exact prepared answer under the open exchange.
        let staged = self.stage_turn(
            &text,
            mode,
            TurnTarget::Answer(question),
            input,
            start.input_submission.take(),
        )?;
        Ok(Some(staged))
    }

    /// Read the current Ask model selection before and after catalog loading.
    pub(super) fn read_question_model(&self) -> Result<AskModel> {
        SettingsStore::read_only(&self.observer.data_root)?
            .get(&self.info.workspace, &self.info.id, &self.info.provider)?
            .ask_model()
    }
}
