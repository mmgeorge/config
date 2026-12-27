//! Send the turn's reply and prepare its acknowledgment.

use super::*;

/// Prepare the final updates and any source revisions the reply references.
pub(super) fn prepare_reply(
    session: &mut Session,
    finishing: &mut Finishing<'_>,
) -> Result<(
    PendingUpdates,
    Option<Box<crate::session::timeline::linked_diff::Capture>>,
)> {
    let mut events = std::mem::take(&mut finishing.input.events);
    if !finishing.finished.input_finished {
        finish_input(session, finishing.input)?;
        events.push(session.state_changed()?);
        finishing.finished.input_finished = true;
    }
    let active = &mut *finishing.active;
    let published = crate::session::exchange::open_exchange::live_exchange(session, &active.record().id)?;
    let still_live = published.is_some();
    let patch = match published {
        Some(published) if std::ptr::eq(published.as_ref(), active.record()) => {
            crate::session::exchange::timeline_updates::update_exchange_status(session, active.record())?
        }
        Some(_) => crate::session::exchange::timeline_updates::update_shared_exchange(session, active.shared_mut())?,
        None => crate::session::exchange::timeline_updates::idle_status_change(session)?,
    };
    let linked_diff = if still_live && finishing.finished.outcome.is_ok() {
        prepare_linked_diff(session, active.record())
    } else {
        None
    };
    let updates =
        crate::session::pending_updates::pending_updates_with_events(session, vec![SessionUpdate::DocumentChanged(patch)], events)?;
    Ok((updates, linked_diff))
}

/// Preserve the distinction between a refused send, a pause and user cancellation.
pub(super) fn turn_reply(session: &Session, finishing: &Finishing<'_>) -> Result<(), PromptFailure> {
    match &finishing.finished.outcome {
        Err(ProviderError::Interrupted) if session.provider_runtime.provider.session_lost() => {
            Err(PromptFailure::ReturnToQueue("Provider session binding was lost".into()))
        }
        Err(ProviderError::Interrupted) => Err(PromptFailure::Interrupted),
        Err(ProviderError::Cancelled) if finishing.running.turn.pausing() => {
            Err(PromptFailure::ReturnToQueue("Turn interrupted to apply configuration".into()))
        }
        Err(ProviderError::Cancelled) => Err(PromptFailure::Cancelled("Turn cancelled by user".into())),
        _ => Ok(()),
    }
}

fn finish_input(session: &mut Session, input: &mut Input) -> Result<()> {
    if let Some(discussion) = input.question_discussion.take() {
        crate::session::exchange::start::question::finish_question_discussion(session, discussion)?;
    }
    Ok(())
}

fn prepare_linked_diff(
    session: &Session,
    exchange: &Exchange,
) -> Option<Box<crate::session::timeline::linked_diff::Capture>> {
    let crate::workspace::WorkspaceKind::Git(workspace) = &session.runtime.workspace_kind else {
        return None;
    };
    if session.info.purpose != crate::session::SessionPurpose::Chat {
        return None;
    }
    crate::session::timeline::linked_diff::Capture::prepare(
        workspace,
        &session.runtime.repositories,
        exchange,
    )
    .map(Box::new)
}

/// Stop accepting input, then return unsent steering before acknowledging the turn.
pub(super) fn prepare_acknowledgment(
    session: &mut Session,
    finishing: &mut Finishing<'_>,
) -> Result<TurnAcknowledgment> {
    let running = &mut *finishing.running;
    running.turn.settlement().validate_mutations()?;
    let requirement = settlement_requirement(session, finishing.finished, running)?;
    let unsent = running.turn.steering.take_unsent();
    Ok(TurnAcknowledgment {
        cell: running.turn.settlement().clone(),
        requirement,
        unsent,
    })
}

fn settlement_requirement(
    session: &Session,
    finished: &FinishedTurn,
    running: &RunningTurn,
) -> Result<SettlementRequirement> {
    use crate::session::provider::submission::SubmissionRetirement;
    let mut requirement = SettlementRequirement::Native;
    if running.turn.stopping()
        && matches!(finished.outcome, Err(ProviderError::Cancelled))
        && let Some(receipt) = &running.turn.prompt().submission
        && matches!(receipt.retire(None)?, SubmissionRetirement::Cancelled)
    {
        requirement = SettlementRequirement::CancelledBeforeSend;
    }
    if matches!(
        finished.outcome,
        Err(ProviderError::Interrupted | ProviderError::Cancelled)
    ) && session.provider_runtime.provider.session_lost()
    {
        return Ok(SettlementRequirement::LostBinding(
            session.provider_runtime.provider.clone(),
        ));
    }
    Ok(requirement)
}
