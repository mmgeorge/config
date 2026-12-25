//! Choose the exchange and provider input for a queued message.

use forge_provider_api::forge::{TurnInput, TurnKind};

use crate::error::{Context, Result};
use crate::plan::{PlanPrompt, PlanState};
use crate::session::{
    ExchangeAdmission,
    PromptRejectedError,
    Session,
    TurnTarget,
    input::InputKind,
    provider::{ExchangeId, PromptMode, ProviderInput},
};
use crate::task::{TaskKind, TaskStatus, WorkflowSnapshot};

use super::{PreparedPrompt, InputStart};

impl Session {
    /// Route a queued message to its exact continuation or stage a new exchange.
    pub(super) fn stage_queued_input(
        &mut self,
        start: &mut InputStart,
    ) -> Result<PreparedPrompt> {
        if let Some(exchange) = start.check_scope_id.take() {
            let input = ProviderInput::from_user_text(start.text.clone());
            let mut staged = self.resume_queued_input(start, &exchange, input)?;
            staged.resumed_user_steer = true;
            return Ok(staged);
        }
        if let InputKind::CheckResult { exchange_id, .. } = &start.kind {
            let exchange = ExchangeId::from(exchange_id.clone());
            let turn = start.turn.clone().context("the queued result is missing its provider input")?;
            return self.resume_queued_input(start, &exchange, ProviderInput::new(turn));
        }
        if let Some(staged) = self.ask_about_choice(start)? {
            return Ok(staged);
        }
        if let Some(staged) = self.resume_required_answer(start)? {
            return Ok(staged);
        }
        if let Some(discussion) = self.prepare_question_discussion(start)? {
            let label = discussion.visible_text.clone();
            start.question_discussion = Some(discussion);
            let input = match &start.kind {
                InputKind::Question { reply, additional_replies, .. } => {
                    ProviderInput::question_replies(reply, additional_replies)
                }
                _ => status_diff(start).map_or_else(
                    || ProviderInput::from_user_text(start.text.clone()),
                    ProviderInput::new,
                ),
            };
            return self.stage_turn(
                &label,
                PromptMode::Chat,
                TurnTarget::Open(&ExchangeAdmission::chat(label.clone())),
                input,
                start.input_submission.take(),
            );
        }
        if matches!(
            &start.kind,
            InputKind::QuestionFollowUp { .. } | InputKind::ResumeQuestions { .. }
        ) {
            return self.stage_question_followup(start);
        }
        if let Some(staged) = self.stage_task_input(start)? {
            return Ok(staged);
        }
        crate::error::ensure!(matches!(&start.kind, InputKind::User), "unsupported prompt kind");
        self.stage_user_input(start)
    }

    fn resume_queued_input(
        &mut self,
        start: &mut InputStart,
        exchange: &ExchangeId,
        input: ProviderInput,
    ) -> Result<PreparedPrompt> {
        let mode = self.task_prompt_mode()?;
        if let Some(task) = self.tasks.current()? {
            start.planning = self.planning_context(&task, mode)?;
        }
        self.stage_turn(
            &start.text,
            mode,
            TurnTarget::Resume(exchange),
            input,
            start.input_submission.take(),
        )
    }

    fn stage_question_followup(&mut self, start: &mut InputStart) -> Result<PreparedPrompt> {
        crate::error::ensure!(
            self.tasks.current()?.is_none(),
            "a question follow-up cannot replace an active task"
        );
        let input = start.turn.clone().map_or_else(
            || ProviderInput::from_user_text(start.text.clone()),
            ProviderInput::new,
        );
        self.stage_turn(
            &start.text,
            PromptMode::Chat,
            TurnTarget::Open(&ExchangeAdmission::chat(start.text.clone())),
            input,
            start.input_submission.take(),
        )
    }

    fn stage_user_input(&mut self, start: &mut InputStart) -> Result<PreparedPrompt> {
        // Read the task and its plan from the same snapshot. A tool can replace the artifact
        // between reads of live state.
        let runtime = self.view.session_cache.runtime()?;
        let task = runtime.active_task.as_ref();
        let opening = ExchangeAdmission::chat(start.text.clone());
        let mode = match task {
            // During implementation, discussion carries the task context even when work is paused.
            Some(task) if task.kind() == TaskKind::Implement => PromptMode::ExecutePlan,
            // A stopped plan and a task awaiting its entry can still accept a chat prompt.
            Some(task) if task.status() == TaskStatus::Paused
                || !task.entry_accepted()
                || matches!(&task.workflow, WorkflowSnapshot::Plan { plan }
                    if plan.artifact.state == PlanState::Failed) => PromptMode::Chat,
            _ => {
                let plan = runtime.active_plan();
                if plan.is_some_and(|plan| plan.state == PlanState::AwaitingInput)
                    || self.view.questions.has_interaction()
                {
                    return Err(PromptRejectedError(
                        "question clarification requires an explicit source and question revision".into(),
                    ).into());
                }
                match plan {
                    Some(plan) if plan.state == PlanState::ConfiguringChecks => {
                        self.check_setup = true;
                        start.reset_check_setup = true;
                        let prompt = PlanPrompt::checks_setup(&plan.request);
                        if let Some(task) = task {
                            start.planning = self.planning_context(task, PromptMode::Chat)?;
                        }
                        return self.stage_turn(
                            &prompt.label(),
                            PromptMode::Chat,
                            TurnTarget::Open(&opening),
                            ProviderInput::new(prompt),
                            start.input_submission.take(),
                        );
                    }
                    Some(plan) if matches!(plan.state, PlanState::Generating | PlanState::Revising) => {
                        PromptMode::Plan
                    }
                    Some(plan) if plan.state == PlanState::AwaitingReview => {
                        let task = task.context("planning requires an active task")?;
                        start.planning = self.planning_context(task, PromptMode::PlanDiscussion)?;
                        PromptMode::PlanDiscussion
                    }
                    _ => PromptMode::Chat,
                }
            }
        };
        let input = status_diff(start)
            .map_or_else(|| ProviderInput::parse(&start.text), ProviderInput::new);
        self.stage_turn(
            &start.text,
            mode,
            TurnTarget::Open(&opening),
            input,
            start.input_submission.take(),
        )
    }
}

fn status_diff(start: &InputStart) -> Option<TurnInput> {
    start.turn.as_ref()
        .filter(|turn| matches!(turn.kind(), TurnKind::StatusDiff { .. }))
        .cloned()
}
