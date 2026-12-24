use crate::error::{Context, Result};
use crate::session::provider::{PromptMode, ProviderInput};
use crate::session::{ExchangeNode, PlanPrompt, Session, TurnTarget, turn};

/// Preserve the owner-selected paused exchange and its postprocessing during continuation.
pub(crate) enum SelectedContinuation {
    NoWork,
    Staged {
        interaction: Box<turn::start::StagedTurn>,
        clarification: Option<turn::start::ClarificationContext>,
        planning: Option<turn::start::PlanningContext>,
    },
}

impl Session {
    /// Stage the existing paused exchange without polling provider work under the session state.
    pub(crate) fn prepare_selected_continuation(
        &mut self,
        selected: &crate::session::provider::ExchangeId,
        text: String,
        steering: Option<&[crate::session::command::InputId]>,
    ) -> Result<SelectedContinuation> {
        crate::error::ensure!(
            self.can_resume_exchange(selected)?,
            "selected exchange no longer requires resumption"
        );
        let interaction = self
            .live_exchange(selected.as_str())?
            .context("no Harness interaction is available to resume")?;
        crate::error::ensure!(
            interaction.is_waiting(),
            "the selected Harness exchange is not paused for resumption"
        );
        let pending_plan = if self.active_plan_awaits_input()? {
            Some(self.active_elicitation_plan()?)
        } else {
            None
        };
        let elicitation = pending_plan
            .as_ref()
            .and_then(|plan| plan.elicitation.as_ref())
            .or(interaction.elicitation());
        if let Some(elicitation) = elicitation {
            if !elicitation.clarification_active {
                return Ok(SelectedContinuation::NoWork);
            }
            let clarification = interaction
                .node_list
                .iter()
                .rev()
                .find_map(|node| match node {
                    ExchangeNode::ExchangeInput { prompt }
                        if prompt.intent == crate::session::InputIntent::Clarification
                            && prompt.question.as_ref().is_some_and(|target| {
                                target.set_id == elicitation.question_set.id
                            }) =>
                    {
                        Some(prompt)
                    }
                    _ => None,
                })
                .context("interrupted clarification has no recorded question input")?;
            // Both are the user's words: the recorded clarification and the resumed reply.
            let follow_up = format!("{}\n\n{text}", clarification.text);
            let user = forge_provider_api::PromptInput::Text(follow_up.clone());
            let prompt = if pending_plan.is_some() {
                PlanPrompt::clarification(elicitation, user)
            } else {
                PlanPrompt::question_follow_up(elicitation, user)
            };
            let mode = self.task_prompt_mode()?;
            let staged = self.stage_turn(
                &follow_up,
                mode,
                TurnTarget::Resume(selected),
                self.with_restart_steering(&interaction, ProviderInput::new(prompt), steering)?,
                None,
            )?;
            let clarification = Some(match pending_plan {
                Some(plan) => turn::start::ClarificationContext::Plan { plan_id: plan.id },
                None => turn::start::ClarificationContext::Interaction,
            });
            return Ok(SelectedContinuation::Staged {
                interaction: Box::new(staged),
                clarification,
                planning: None,
            });
        }
        crate::error::ensure!(
            !interaction.awaiting_input(),
            "the selected Harness exchange is awaiting a user decision"
        );
        let mode = self.task_prompt_mode()?;
        let planning = match self.tasks.current()? {
            Some(task) => self.planning_context(&task, mode)?,
            None if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) => {
                crate::error::bail!("planning requires an active task")
            }
            None => None,
        };
        let input = self.restarted_turn_input(&interaction, text.clone(), steering)?;
        let staged = self.stage_turn(
            &text,
            mode,
            TurnTarget::Resume(selected),
            input,
            None,
        )?;
        Ok(SelectedContinuation::Staged {
            interaction: Box::new(staged),
            clarification: None,
            planning,
        })
    }
}
