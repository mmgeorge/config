//! Resume the selected exchange on its existing provider thread.

use super::{InputStart, PreparedPrompt, StartStep};
use crate::error::{Context, Result};
use crate::plan::PlanPrompt;
use crate::session::{
    InputIntent, InputRequest, Session, TurnTarget,
    command::InputId,
    provider::{ExchangeId, PromptMode, ProviderInput, SessionId},
    updates::SessionUpdateSink,
};

impl Session {
    /// Reuse the paused exchange unless a decision still needs the user's input.
    pub(in crate::session) fn resume_prompt(
        &mut self,
        selected: &ExchangeId,
        text: String,
        steering: Option<&[InputId]>,
        sink: SessionUpdateSink,
    ) -> Result<Option<InputRequest>> {
        let mut start = InputStart::begin(self, text, Default::default(), sink)?;
        let Some(mut prompt) = self.resumed_prompt(&mut start, selected, steering)? else {
            return Ok(None);
        };
        let thread = self.provider_threads()
            .existing_thread(&SessionId::from(self.info.id.as_str()))?
            .context("the selected exchange no longer has a provider thread")?;
        prompt.thread = Some(thread);
        start.prepared_prompt = Some(prompt);
        start.phase = StartStep::Prepared;
        Ok(Some(InputRequest::new(start)))
    }

    pub(in crate::session) fn resumed_prompt(
        &mut self,
        start: &mut InputStart,
        selected: &ExchangeId,
        steering: Option<&[InputId]>,
    ) -> Result<Option<PreparedPrompt>> {
        crate::error::ensure!(
            self.can_resume_exchange(selected)?,
            "selected exchange no longer requires resumption"
        );
        let exchange = self.live_exchange(selected.as_str())?
            .context("no Harness interaction is available to resume")?;
        crate::error::ensure!(
            exchange.is_waiting(),
            "the selected Harness exchange is not paused for resumption"
        );
        if self.active_plan_awaits_input()? {
            return Ok(None);
        }
        if let Some(questions) = exchange.elicitation() {
            if !questions.clarification_active {
                return Ok(None);
            }
            let original = exchange.input_nodes().rev().find(|input| {
                input.intent == InputIntent::Clarification
                    && input.question.as_ref().is_some_and(|target| {
                        target.set_id == questions.question_set.id
                    })
            }).context("interrupted clarification has no recorded question input")?;
            let text = format!("{}\n\n{}", original.text, start.text);
            let prompt = PlanPrompt::question_follow_up(
                questions,
                forge_provider_api::PromptInput::Text(text.clone()),
            );
            let input = self.with_restart_steering(&exchange, ProviderInput::new(prompt), steering)?;
            start.resume_when_answered = true;
            return self.stage_turn(
                &text, self.task_prompt_mode()?, TurnTarget::Resume(selected), input, None,
            ).map(Some);
        }
        crate::error::ensure!(
            !exchange.awaiting_input(),
            "the selected Harness exchange is awaiting a user decision"
        );
        let mode = self.task_prompt_mode()?;
        start.planning = match self.tasks.current()? {
            Some(task) => self.planning_context(&task, mode)?,
            None if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) => {
                crate::error::bail!("planning requires an active task")
            }
            None => None,
        };
        let input = self.restarted_turn_input(&exchange, start.text.clone(), steering)?;
        self.stage_turn(&start.text, mode, TurnTarget::Resume(selected), input, None).map(Some)
    }
}
