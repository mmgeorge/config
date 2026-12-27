use super::finish_turn::{FinishedTurn, FinishStep};
use super::*;
use crate::session::recovery::RecoveryAction;

/// Apply a provider reply once earlier events and steering have settled.
pub(super) fn apply_provider_reply(
    session: &mut Session,
    active: &mut ActiveExchange,
    input_request: &mut InputRequest,
) -> Result<ExchangeAction> {
    let InputStage::Turn { running, finished } = &mut input_request.stage else {
        crate::error::bail!("the reply has no running turn");
    };
    let reply = match running.turn.take_reply()? {
        ProviderAttempt::Stale {
            prompt,
            command,
            retry,
        } => {
            running.turn.hold_for_retry(prompt, command, retry);
            *finished = Some(FinishedTurn::new(Ok(TurnReport::default())));
            return finish_turn::refresh_report(&running.turn);
        }
        ProviderAttempt::Ready(reply) => reply,
    };
    running.turn.drain_events()?;
    if !running.turn.is_settled() {
        running.turn.defer_reply(reply);
        return Ok(ExchangeAction::Wait);
    }
    if running.turn.refresh_steered_reply()? {
        return Ok(ExchangeAction::Wait);
    }
    finish_provider_turn(session, active, input_request, *reply)
}

fn finish_provider_turn(
    session: &mut Session,
    active: &mut ActiveExchange,
    input_request: &mut InputRequest,
    reply: Result<TurnReport, ProviderError>,
) -> Result<ExchangeAction> {
    let InputStage::Turn { running, finished } = &mut input_request.stage else {
        crate::error::bail!("the reply has no running turn");
    };
    let outcome = match reply {
        Ok(report) => Ok(report),
        Err(error)
            if error.is_clean_cancellation()
                || matches!(error, ProviderError::Interrupted)
                || (session.provider_runtime.provider.session_lost()
                    && matches!(error.outcome(), ProviderError::InputNotConsumed(None))) =>
        {
            let stopped = if running.turn.stopping() || error.is_clean_cancellation() {
                ProviderError::Cancelled
            } else {
                if session.provider_runtime.provider.session_lost() {
                    crate::session::plan_review::approval::review_approval_reject(session,
                        &active.record().id,
                        "provider session binding was lost",
                    )?;
                }
                ProviderError::Interrupted
            };
            if matches!(stopped, ProviderError::Cancelled)
                && running.turn.thread().forced_stop_requested()
                && running.turn.cancelling()
            {
                // The confirmed stop already interrupted this turn.
                return super::end_input::end_input_with(
                    input_request,
                    TurnCancelledError.into(),
                    RecoveryAction::Keep,
                );
            }
            Err(stopped)
        }
        Err(error) => {
            crate::session::plan_review::approval::review_approval_reject(session,
                &active.record().id,
                "native turn failed before terminal settlement",
            )?;
            let action = match running.turn.settlement().checkout()?.ticket() {
                Some(ticket) => {
                    RecoveryAction::settled_native_failure(&error, ticket.terminal_failure)
                }
                None => RecoveryAction::unconfirmed_native_failure(&error),
            };
            return super::end_input::end_input_with(input_request, error.into(), action);
        }
    };
    if let Ok(report) = &outcome {
        if continue_steering(session, active.record(), running, report)? {
            return Ok(ExchangeAction::Wait);
        }
        // Close parent admission before checkpoint work can make this exchange terminal.
        // Retain queued, unsent inputs for the final settlement to return safely.
        running.turn.steering.close();
    }
    // Publish the paused clock before checkpointing can delay the final reply.
    let paused = super::timeline_updates::pause_exchange(session, active)?;
    let paused = crate::session::pending_updates::pending_updates(session, vec![SessionUpdate::DocumentChanged(paused)])?;
    *finished = Some(FinishedTurn::new(outcome));
    Ok(FinishStep::Report.publish(paused))
}

fn continue_steering(
    session: &Session,
    exchange: &Exchange,
    running: &mut RunningTurn,
    report: &TurnReport,
) -> Result<bool> {
    if report.plan_submit.is_some()
        || report.lsp_edit_error.is_some()
        || exchange.awaiting_input()
        || running.turn.stopping()
        || exchange.requires_user_input()
    {
        return Ok(false);
    }
    let queued = &session.view.input.pending;
    let continued = running
        .turn
        .continue_with_steering(report, |id| queued.contains(id))?;
    if continued {
        running.questions.enabled = true;
    }
    Ok(continued)
}
