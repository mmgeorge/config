//! Resume the selected exchange on its existing provider thread.

use super::{ExchangeDraft, Input, Opening, PreparedPrompt};
use crate::error::{Context, Result};
use crate::session::{
    InputRequest, Session, TurnTarget,
    command::InputId,
    provider::{ExchangeId, PromptMode, SessionId},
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
        let mut input = Input::new(Default::default(), sink);
        let mut draft = ExchangeDraft::new(self, text)?;
        let mut opening = Opening {
            input: &mut input,
            draft: &mut draft,
        };
        let Some(mut prompt) = self.resumed_prompt(&mut opening, selected, steering)? else {
            return Ok(None);
        };
        let thread = self
            .provider_threads()
            .existing_thread(&SessionId::from(self.info.id.as_str()))?
            .context("the selected exchange no longer has a provider thread")?;
        prompt.thread = Some(thread);
        draft.prepared_prompt = Some(prompt);
        Ok(Some(InputRequest::new(input, draft)))
    }

    pub(in crate::session) fn resumed_prompt(
        &mut self,
        opening: &mut Opening<'_>,
        selected: &ExchangeId,
        steering: Option<&[InputId]>,
    ) -> Result<Option<PreparedPrompt>> {
        crate::error::ensure!(
            self.can_resume_exchange(selected)?,
            "selected exchange no longer requires resumption"
        );
        let exchange = self
            .live_exchange(selected.as_str())?
            .context("no Harness interaction is available to resume")?;
        crate::error::ensure!(
            exchange.is_waiting(),
            "the selected Harness exchange is not paused for resumption"
        );
        crate::error::ensure!(
            !exchange.awaiting_input(),
            "the selected Harness exchange is awaiting a user decision"
        );
        let mode = self.task_prompt_mode()?;
        opening.input.planning = match self.tasks.current()? {
            Some(task) => self.planning_context(&task, mode)?,
            None if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) => {
                crate::error::bail!("planning requires an active task")
            }
            None => None,
        };
        let input = self.restarted_turn_input(&exchange, opening.draft.text.clone(), steering)?;
        self.stage_turn(
            &opening.draft.text,
            mode,
            TurnTarget::Resume(selected),
            input,
            None,
        )
        .map(Some)
    }
}
