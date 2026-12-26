//! Choose the exchange and provider input for a queued message.

use forge_provider_api::forge::{TurnInput, TurnKind};

use crate::error::{Context, Result};
use crate::plan::{PlanPrompt, PlanState};
use crate::session::{
    ExchangeAdmission, Session, TurnTarget,
    input::InputKind,
    provider::{ExchangeId, PromptMode, ProviderInput},
};
use crate::task::{TaskKind, TaskStatus, WorkflowSnapshot};

use super::{Opening, PreparedPrompt};

impl Session {
    /// Route a queued message to its exact continuation or stage a new exchange.
    pub(super) fn stage_queued_input(
        &mut self,
        opening: &mut Opening<'_>,
    ) -> Result<PreparedPrompt> {
        #[cfg(test)]
        if let Some((mode, display, input)) = opening.draft.local_interaction.take() {
            return self.stage_turn(
                &opening.draft.text,
                mode,
                display
                    .as_ref()
                    .map_or(TurnTarget::Current, TurnTarget::Open),
                input,
                opening.draft.input_submission.take(),
            );
        }
        if let Some(exchange) = opening.draft.check_scope_id.take() {
            let input = ProviderInput::from_user_text(opening.draft.text.clone());
            let mut staged = self.resume_queued_input(opening, &exchange, input)?;
            staged.resumed_user_steer = true;
            return Ok(staged);
        }
        if let InputKind::CheckResult { exchange_id, .. } = &opening.input.kind {
            let exchange = ExchangeId::from(exchange_id.clone());
            let turn = opening
                .draft
                .turn
                .clone()
                .context("the queued result is missing its provider input")?;
            return self.resume_queued_input(opening, &exchange, ProviderInput::new(turn));
        }
        if let Some(staged) = self.ask_about_choice(opening)? {
            return Ok(staged);
        }
        if let Some(staged) = self.resume_required_answer(opening)? {
            return Ok(staged);
        }
        if let Some(discussion) = self.prepare_question_discussion(opening)? {
            let label = discussion.visible_text.clone();
            opening.input.question_discussion = Some(discussion);
            let input = match &opening.input.kind {
                InputKind::Question {
                    reply,
                    additional_replies,
                    ..
                } => ProviderInput::question_replies(reply, additional_replies),
                _ => status_diff(opening).map_or_else(
                    || ProviderInput::from_user_text(opening.draft.text.clone()),
                    ProviderInput::new,
                ),
            };
            return self.stage_turn(
                &label,
                PromptMode::Chat,
                TurnTarget::Open(&ExchangeAdmission::chat(label.clone())),
                input,
                opening.draft.input_submission.take(),
            );
        }
        if let Some(staged) = self.stage_task_input(opening)? {
            return Ok(staged);
        }
        crate::error::ensure!(
            matches!(&opening.input.kind, InputKind::User),
            "unsupported prompt kind"
        );
        self.stage_user_input(opening)
    }

    fn resume_queued_input(
        &mut self,
        opening: &mut Opening<'_>,
        exchange: &ExchangeId,
        input: ProviderInput,
    ) -> Result<PreparedPrompt> {
        let mode = self.task_prompt_mode()?;
        if let Some(task) = self.tasks.current()? {
            opening.input.planning = self.planning_context(&task, mode)?;
        }
        self.stage_turn(
            &opening.draft.text,
            mode,
            TurnTarget::Resume(exchange),
            input,
            opening.draft.input_submission.take(),
        )
    }

    fn stage_user_input(&mut self, opening: &mut Opening<'_>) -> Result<PreparedPrompt> {
        // Read the task and its plan from the same snapshot. A tool can replace the artifact
        // between reads of live state.
        let runtime = self.view.session_cache.runtime()?;
        let task = runtime.active_task.as_ref();
        let mut admission = ExchangeAdmission::chat(opening.draft.text.clone());
        let mode = match task {
            // During implementation, discussion carries the task context even when work is paused.
            Some(task) if task.kind() == TaskKind::Implement => PromptMode::ExecutePlan,
            // A stopped plan and a task awaiting its entry can still accept a chat prompt.
            Some(task)
                if task.status() == TaskStatus::Paused
                    || !task.entry_accepted()
                    || matches!(&task.workflow, WorkflowSnapshot::Plan { plan }
                    if plan.artifact.state == PlanState::Failed) =>
            {
                PromptMode::Chat
            }
            _ => {
                let plan = runtime.active_plan();
                match plan {
                    Some(plan) if plan.state == PlanState::ConfiguringChecks => {
                        admission.check_setup = true;
                        let prompt = PlanPrompt::checks_setup(&plan.request);
                        if let Some(task) = task {
                            opening.input.planning =
                                self.planning_context(task, PromptMode::Chat)?;
                        }
                        return self.stage_turn(
                            &prompt.label(),
                            PromptMode::Chat,
                            TurnTarget::Open(&admission),
                            ProviderInput::new(prompt),
                            opening.draft.input_submission.take(),
                        );
                    }
                    Some(plan)
                        if matches!(plan.state, PlanState::Generating | PlanState::Revising) =>
                    {
                        PromptMode::Plan
                    }
                    Some(plan) if plan.state == PlanState::AwaitingReview => {
                        let task = task.context("planning requires an active task")?;
                        opening.input.planning =
                            self.planning_context(task, PromptMode::PlanDiscussion)?;
                        PromptMode::PlanDiscussion
                    }
                    _ => PromptMode::Chat,
                }
            }
        };
        let input = status_diff(opening).map_or_else(
            || ProviderInput::parse(&opening.draft.text),
            ProviderInput::new,
        );
        self.stage_turn(
            &opening.draft.text,
            mode,
            TurnTarget::Open(&admission),
            input,
            opening.draft.input_submission.take(),
        )
    }
}

fn status_diff(opening: &Opening<'_>) -> Option<TurnInput> {
    opening
        .draft
        .turn
        .as_ref()
        .filter(|turn| matches!(turn.kind(), TurnKind::StatusDiff { .. }))
        .cloned()
}
