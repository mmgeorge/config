//! Send the turn's reply and prepare its acknowledgment.

use super::session_changes::SessionChanges;
use super::*;

/// Send the final updates before the provider can treat the turn as finished.
pub(super) async fn send_reply(session: &SessionChanges) -> Result<()> {
    let (updates, linked_diff) = session.finish(prepare_reply).await?;
    let pinned = match linked_diff {
        Some(diff) => match diff.resolve().await {
            Ok(pinned) => Some(pinned),
            Err(error) => {
                tracing::warn!(%error, "could not pin linked diff revisions");
                None
            }
        },
        None => None,
    };
    session.send(updates).await?;
    if let Some(pinned) = pinned {
        session
            .finish(move |session, _| {
                session.store.stage_diff_revisions(pinned);
                Ok(())
            })
            .await?;
    }
    Ok(())
}

fn prepare_reply(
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
    let published = session.live_exchange(&active.record().id)?;
    let still_live = published.is_some();
    let patch = match published {
        Some(published) if std::ptr::eq(published.as_ref(), active.record()) => {
            session.update_exchange_status(active.record())?
        }
        Some(_) => session.update_shared_exchange(active.shared_mut())?,
        None => session.idle_status_change()?,
    };
    let linked_diff = if still_live && finishing.finished.outcome.is_ok() {
        prepare_linked_diff(session, active.record())
    } else {
        None
    };
    let updates =
        session.pending_updates_with_events(vec![SessionUpdate::DocumentChanged(patch)], events)?;
    Ok((updates, linked_diff))
}

/// Report how the turn ended to the caller that sent the prompt.
pub(super) fn turn_reply(
    session: &Session,
    finishing: &Finishing<'_>,
) -> Result<Result<CommandReply, ProtocolError>> {
    let pausing = finishing.running.turn.pausing();
    let (code, message) = match &finishing.finished.outcome {
        Err(ProviderError::Interrupted) if session.provider_runtime.provider.session_lost() => {
            ("provider_session_lost", "Provider session binding was lost")
        }
        Err(ProviderError::Interrupted) => ("turn_interrupted", "Provider turn interrupted"),
        Err(ProviderError::Cancelled) if pausing => (
            "turn_reconfigured",
            "Turn interrupted to apply configuration",
        ),
        Err(ProviderError::Cancelled) => ("turn_cancelled", "Turn cancelled by user"),
        _ => {
            let exchange = finishing.active.record();
            return Ok(Ok(CommandReply::Prompt(Box::new(PromptReceipt {
                exchange: SettledExchange {
                    id: exchange.id.clone(),
                    state: exchange.state(),
                },
                session: session.live_session_view()?,
                capability: session.capability.clone(),
            }))));
        }
    };
    Ok(Err(ProtocolError::new(code, message)))
}

fn finish_input(session: &mut Session, input: &mut Input) -> Result<()> {
    if let Some(discussion) = input.question_discussion.take() {
        session.finish_question_discussion(discussion)?;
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
    let unsent = running.turn.take_unsent_steering();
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
