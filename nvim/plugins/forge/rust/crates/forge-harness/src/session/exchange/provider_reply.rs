use super::*;

impl Session {
    /// Apply a provider reply once earlier events, steering and question stops have settled.
    pub(super) fn apply_provider_reply(
        &mut self,
        active: &mut ActiveExchange,
        input_request: &mut InputRequest,
    ) -> Result<ExchangeAction> {
        let stream = input_request.stream.as_deref_mut().context("missing provider stream")?;
        let reply = match stream.state.take_reply()? {
            ProviderAttempt::Stale { prompt, command, retry } => {
                stream.state = PromptState::Retry { prompt, command, retry };
                return self.refresh_before_retry(stream, &mut input_request.start);
            }
            ProviderAttempt::Ready(reply) => reply,
        };
        if let Err(error) = stream.drain_events() {
            return self.fail_request(stream, error);
        }
        if stream.question_stop_pending
            || !stream.steering.pending.is_empty()
            || stream.sending_events
            || !stream.pending_events.is_empty()
        {
            stream.state.defer_reply(reply);
            return Ok(ExchangeAction::Wait);
        }
        if stream.steering.refresh_readiness {
            stream.wait_for_steering()?;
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
        let stream = input_request.stream.as_deref_mut().context("missing provider stream")?;
        let start = &mut input_request.start;
        let question = stream.question_override.take();
        let outcome = match (reply, question.as_ref()) {
            (Ok(mut report), question) => {
                if let Some(question) = question {
                    report.merge_native(question.native.clone());
                }
                Ok(report)
            }
            (Err(error), Some(question)) if error.is_clean_cancellation() => {
                Ok(stream.settlement.interrupted_report(question.clone())?)
            }
            (Err(error), Some(_)) => return self.fail_request(stream, error.into()),
            (Err(error), None)
                if error.is_clean_cancellation()
                    || matches!(error, ProviderError::Interrupted)
                    || (self.provider_runtime.provider.session_lost()
                        && matches!(error.outcome(), ProviderError::InputNotConsumed(None))) =>
            {
                let stopped = if stream.collection.is_some() || error.is_clean_cancellation() {
                    ProviderError::Cancelled
                } else {
                    if self.provider_runtime.provider.session_lost() {
                        self.reject_terminal_requests(
                            active.record(),
                            stream,
                            "provider session binding was lost",
                        )?;
                    }
                    ProviderError::Interrupted
                };
                if matches!(stopped, ProviderError::Cancelled)
                    && (stream.should_restore_prompt(active)
                        || (stream.engine.forced_stop_requested()
                            && matches!(
                                stream.collection,
                                Some(StopReason::Cancel(_))
                            )))
                {
                    return self.settle_collected_cancellation(active, input_request);
                }
                Err(stopped)
            }
            (Err(error), None) => {
                self.reject_terminal_requests(
                    active.record(),
                    stream,
                    "native turn failed before terminal settlement",
                )?;
                use crate::session::recovery::Recovery;
                let recovery = match stream.settlement.checkout()?.ticket() {
                    Some(ticket) => Recovery::settled_native_failure(&error, ticket.terminal_failure),
                    None => Recovery::unconfirmed_native_failure(&error),
                };
                return self.start_failure_cleanup(stream, error.into(), recovery);
            }
        };
        if let Ok(report) = &outcome {
            if self.continue_steering(active.record(), stream, report, question.is_some())? {
                return Ok(ExchangeAction::Wait);
            }
            // Close parent admission before checkpoint work can make this exchange terminal.
            // Retain queued, unsent inputs for the final settlement to return safely.
            stream.steering.active.retire();
        }
        // Publish the paused clock before checkpointing can delay the final reply.
        let paused = self.pause_exchange(active)?;
        let paused =
            self.pending_updates(vec![SessionUpdate::DocumentChanged(paused)])?;
        stream.sending_events = true;
        let mode = stream.prompt.request.mode;
        if let Some(finalization) = stream.finalization.as_mut() {
            finalization.mode = mode;
            finalization.resume(outcome, question)?;
        } else {
            let submission = start.take_submission()?;
            let events = std::mem::take(&mut start.events);
            stream.finalization = Some(super::finish::ExchangeFinish::new(
                submission,
                mode,
                events,
                outcome,
                stream.settlement.clone(),
                question,
                stream.collection,
            ));
        }
        Ok(ExchangeAction::Run(
            ExchangeJob::SendEvents(paused),
        ))
    }

    fn continue_steering(
        &self,
        exchange: &Exchange,
        stream: &mut ProviderStream,
        report: &TurnReport,
        question_pending: bool,
    ) -> Result<bool> {
        if let Some(id) = &report.provider_session_id {
            stream.prompt.request.provider_session_id = Some(id.clone());
        }
        if question_pending
            || report.plan_submit.is_some()
            || report.lsp_edit_error.is_some()
            || exchange.awaiting_input()
            || stream.collection.is_some()
            || exchange.requires_user_input()
        {
            return Ok(false);
        }
        let Some(command) = stream.steering.next_steer()? else {
            return Ok(false);
        };
        let request = &mut stream.prompt.request;
        let record = command.submission.record()?;
        request.submission = Some(command.submission.clone());
        request.input = record.request.input.clone();
        request.pending_inputs = Default::default();
        request.pending_message_ids = match record.input_message_id.as_ref() {
            Some(id) if self.view.input.pending.contains(id) => [id.clone()].into(),
            _ => Default::default(),
        };
        stream.queue_prompt(Some(command), Default::default());
        Ok(true)
    }
}

impl ProviderSteering {
    fn next_steer(&mut self) -> Result<Option<crate::session::provider::SteerCommand>> {
        while let Some(input) = self.active.try_receive() {
            self.deferred.push_back(input);
        }
        // Generated inputs continue this exchange. Ordinary follow-ups start their own.
        for _ in 0..self.deferred.len() {
            let input = self.deferred.pop_front().expect("deferred input");
            if let Some(input) = input.release_as_follow_up()? {
                self.deferred.push_back(input);
            }
        }
        Ok(self.deferred.pop_front())
    }
}

impl ProviderStream {
    /// Wait for steering accepted before its start and terminal events reached the stream.
    fn wait_for_steering(&mut self) -> Result<()> {
        let mut checkout = self.settlement.checkout()?;
        drop(checkout.take());
        let engine = self.engine.clone();
        let scope = self.scope.clone();
        let settlement = self.settlement.clone();
        self.state.spawn(async move {
            let refreshed = engine.wait_ready(scope).await?;
            settlement.set_batches(refreshed.batches)?;
            checkout.replace(refreshed.ticket);
            Ok(ProviderAttempt::Ready(Box::new(refreshed.outcome)))
        });
        self.steering.refresh_readiness = false;
        Ok(())
    }
}
