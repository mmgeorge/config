use super::finish::{FinishedTurn, TurnFinish};
use super::*;
use crate::session::failure_action::FailureAction;

impl Session {
    /// Apply a provider reply once earlier events and steering have settled.
    pub(super) fn apply_provider_reply(
        &mut self,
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
                return Ok(ExchangeAction::FinishTurn(TurnFinish {
                    paused: None,
                    resend: true,
                }));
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
        self.finish_provider_turn(active, input_request, *reply)
    }

    fn finish_provider_turn(
        &mut self,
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
                    || (self.provider_runtime.provider.session_lost()
                        && matches!(error.outcome(), ProviderError::InputNotConsumed(None))) =>
            {
                let stopped = if running.turn.stopping() || error.is_clean_cancellation() {
                    ProviderError::Cancelled
                } else {
                    if self.provider_runtime.provider.session_lost() {
                        self.review_approval_reject(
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
                    return self.fail_input_with(
                        input_request,
                        TurnCancelledError.into(),
                        FailureAction::Keep,
                    );
                }
                Err(stopped)
            }
            Err(error) => {
                self.review_approval_reject(
                    &active.record().id,
                    "native turn failed before terminal settlement",
                )?;
                let action = match running.turn.settlement().checkout()?.ticket() {
                    Some(ticket) => {
                        FailureAction::settled_native_failure(&error, ticket.terminal_failure)
                    }
                    None => FailureAction::unconfirmed_native_failure(&error),
                };
                return self.fail_input_with(input_request, error.into(), action);
            }
        };
        if let Ok(report) = &outcome {
            if self.continue_steering(active.record(), running, report)? {
                return Ok(ExchangeAction::Wait);
            }
            // Close parent admission before checkpoint work can make this exchange terminal.
            // Retain queued, unsent inputs for the final settlement to return safely.
            running.turn.close_steering();
        }
        // Publish the paused clock before checkpointing can delay the final reply.
        let paused = self.pause_exchange(active)?;
        let paused = self.pending_updates(vec![SessionUpdate::DocumentChanged(paused)])?;
        *finished = Some(FinishedTurn::new(outcome));
        Ok(ExchangeAction::FinishTurn(TurnFinish {
            paused: Some(paused),
            resend: false,
        }))
    }

    fn continue_steering(
        &self,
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
        let queued = &self.view.input.pending;
        let continued = running
            .turn
            .continue_with_steering(report, |id| queued.contains(id))?;
        if continued {
            running.questions.enabled = true;
        }
        Ok(continued)
    }
}
