//! Start a clarification or resume the exchange that asked a required question.

use std::sync::Arc;

use crate::error::{Context, Result};
use crate::plan::PlanPrompt;
use crate::session::{
    ContextUsage,
    Session,
    TurnTarget,
    command::InputSubmissionTarget,
    input::InputKind,
    provider::{PromptMode, ProviderInput},
    questions::{AnswerRoute, QuestionMessageKind, QuestionRequirement},
};
use crate::task::TaskStatus;
use crate::settings::{AskModel, SettingsStore};

use super::{InputStart, PreparedPrompt};

/// Keep the display label and context usage to restore after the temporary model is done.
pub(crate) struct QuestionDiscussion {
    pub(crate) visible_text: String,
    previous_usage: Option<ContextUsage>,
}

impl Session {
    /// Check that the selected question still exists before sending a clarification.
    pub(in crate::session) fn ask_about_choice(
        &mut self,
        start: &mut InputStart,
    ) -> Result<Option<PreparedPrompt>> {
        let InputKind::Clarification { target } = &start.kind else {
            return Ok(None);
        };
        if !matches!(target, InputSubmissionTarget::Interaction { .. }) {
            crate::error::ensure!(
                crate::session::input_target::is_current(
                    &self.view.data_root,
                    &self.info.id,
                    target,
                    false,
                )?,
                "selected clarification question changed before dispatch"
            );
        }
        start.question_discussion = self.prepare_question_discussion(start)?;
        let text = &start.text;
        let (target, mode, prompt) = match target {
            InputSubmissionTarget::Plan { .. } => {
                crate::error::bail!("plan question clarification requires a retained discussion");
            }
            InputSubmissionTarget::Interaction {
                id,
                set_id,
                revision,
                question_id,
            } => {
                let mut exchange = self
                    .current_exchange()?
                    .filter(|exchange| exchange.id == id.as_str())
                    .context("selected question exchange is no longer active")?;
                let mut questions = self
                    .view.questions
                    .interaction(id.as_str())
                    .context("selected exchange questions are missing")?;
                crate::error::ensure!(
                    questions.question_set.id == set_id.as_str()
                        && questions.revision == revision.get()
                        && questions.question(question_id.as_str()).is_some(),
                    "selected clarification question changed before dispatch"
                );
                questions.begin_clarification(question_id.as_str())?;
                let prompt = PlanPrompt::question_follow_up(
                    &questions,
                    crate::session::provider::parse_user_input(text),
                );
                let question = crate::session::QuestionInput {
                    set_id: questions.question_set.id.clone(),
                    question_id: Some(question_id.as_str().into()),
                    answer: Vec::new(),
                };
                let record = Arc::make_mut(&mut exchange);
                record.set_elicitation(Some(questions));
                record.append_question_input(
                    crate::session::InputIntent::Clarification,
                    text.clone(),
                    question,
                    self.clock.now_ms(),
                )?;
                self.store
                    .save_interaction_question(&exchange, self.clock.now_ms())?;
                start.resume_when_answered = true;
                (TurnTarget::Clarification(exchange), self.task_prompt_mode()?, prompt)
            }
            InputSubmissionTarget::PlanReview { id, .. } => {
                let plan = self
                    .store
                    .load_plan(id.as_str())?
                    .context("selected review plan is missing")?;
                let questions = plan
                    .review_questions()
                    .context("selected review questions are missing")?;
                let prompt = PlanPrompt::question_follow_up(
                    questions,
                    crate::session::provider::parse_user_input(text),
                );
                // Only a later explicit command may execute the plan.
                (TurnTarget::Current, PromptMode::Chat, prompt)
            }
            InputSubmissionTarget::Chat
            | InputSubmissionTarget::StatusDiff { .. }
            | InputSubmissionTarget::Question { .. } => {
                crate::error::bail!("clarification source is not supported")
            }
        };
        self.stage_turn(
            text, mode, target, ProviderInput::new(prompt), start.input_submission.take(),
        ).map(Some)
    }

    /// Select question discussion against the current question and model settings.
    pub(crate) fn prepare_question_discussion(
        &mut self,
        start: &InputStart,
    ) -> Result<Option<QuestionDiscussion>> {
        let snapshot = self.view.questions.snapshot();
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
        start: &mut InputStart,
    ) -> Result<Option<PreparedPrompt>> {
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
        let snapshot = self.view.questions.snapshot();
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
        SettingsStore::read_only(&self.view.data_root)?
            .get(&self.info.workspace, &self.info.id, &self.info.provider)?
            .ask_model()
    }
}
