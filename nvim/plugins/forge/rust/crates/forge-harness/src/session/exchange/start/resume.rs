//! Resume the selected exchange on its existing provider thread.

use super::{ExchangeDraft, Input, Opening, PreparedPrompt};
use crate::error::{Context, Result};
use crate::session::{
    InputRequest, Session, TurnTarget,
    command::InputId,
    provider::{ExchangeId, PromptMode, SessionId},
    updates::SessionUpdateSink,
};

/// Reuse the paused exchange unless a decision still needs the user's input.
pub(in crate::session) fn resume_prompt(
    session: &mut Session,
    selected: &ExchangeId,
    text: String,
    steering: Option<&[InputId]>,
    sink: SessionUpdateSink,
) -> Result<Option<InputRequest>> {
    let mut input = Input::new(Default::default(), sink);
    let mut draft = ExchangeDraft::new(session, text)?;
    let mut opening = Opening {
        input: &mut input,
        draft: &mut draft,
    };
    let Some(mut prompt) = resumed_prompt(session, &mut opening, selected, steering)? else {
        return Ok(None);
    };
    let thread = session
        .provider_threads()
        .existing_thread(&SessionId::from(session.info.id.as_str()))?
        .context("the selected exchange no longer has a provider thread")?;
    prompt.thread = Some(thread);
    draft.prepared_prompt = Some(prompt);
    Ok(Some(InputRequest::new(input, draft)))
}

fn resumed_prompt(
    session: &mut Session,
    opening: &mut Opening<'_>,
    selected: &ExchangeId,
    steering: Option<&[InputId]>,
) -> Result<Option<PreparedPrompt>> {
    crate::error::ensure!(
        crate::session::exchange::open_exchange::can_resume_exchange(session, selected)?,
        "selected exchange no longer requires resumption"
    );
    let exchange = crate::session::exchange::open_exchange::live_exchange(session, selected.as_str())?
        .context("no Harness interaction is available to resume")?;
    crate::error::ensure!(
        exchange.is_waiting(),
        "the selected Harness exchange is not paused for resumption"
    );
    crate::error::ensure!(
        !exchange.awaiting_input(),
        "the selected Harness exchange is awaiting a user decision"
    );
    let mode = session.task_prompt_mode()?;
    opening.input.planning = match session.tasks.current()? {
        Some(task) => super::task::planning_context(session, &task, mode)?,
        None if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) => {
            crate::error::bail!("planning requires an active task")
        }
        None => None,
    };
    let input = crate::session::exchange::turn_input::restarted_turn_input(session, &exchange, opening.draft.text.clone(), steering)?;
    super::stage_turn(session,
        &opening.draft.text,
        mode,
        TurnTarget::Resume(selected),
        input,
        None,
    )
    .map(Some)
}
