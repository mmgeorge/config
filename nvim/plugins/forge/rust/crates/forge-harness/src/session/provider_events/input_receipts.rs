//! Record provider acknowledgements on the exchange that sent the input.

use super::*;
use crate::session::PreparedInput;
use crate::session::input::UserInputContent;
use crate::session::provider::events::AcceptedInput;

impl Session {
    /// A refused steer can arrive as the opening prompt of a successor invocation.
    pub(in crate::session) fn accept_input(
        &mut self,
        transaction: &mut RunningTurn,
        input: &AcceptedInput,
    ) -> Result<Vec<SessionUpdate>> {
        let context = &mut transaction.context;
        crate::error::ensure!(
            input.scope == context.scope
                || input.scope.thread_id() == context.scope.thread_id()
                    && input.scope.exchange_id == context.scope.exchange_id
                    && transaction.engine.admitted_invocation(&input.scope)?,
            "acceptance receipt crosses foreground invocation"
        );
        let runtime = context.runtime.as_mut().context("foreground runtime missing")?;
        runtime.can_restore_prompt = false;
        if *input.receipt.input_appended().borrow() {
            return Ok(Vec::new());
        }
        let (id, patch) = self.record_live_input(&mut context.exchange, input)?;
        let prompt = context.exchange.record().input_node(&id).expect("accepted input");
        // Typed answers are visible at acceptance. Notify the composer only on consumption.
        let prompt = prompt.consumption.is_consumed().then(|| Box::new(prompt.clone()));
        Ok(vec![
            SessionUpdate::TimelineNode { prompt },
            SessionUpdate::DocumentChanged(patch),
        ])
    }

    /// Finish an acknowledgement after its foreground invocation has closed.
    pub(in crate::session) fn accept_late_input(
        &mut self,
        input: &AcceptedInput,
    ) -> Result<Option<TimelineChange>> {
        let id = input.scope.exchange_id.as_str();
        if self.waiting_exchange_id() == Some(id)
            && let Some(exchange) = self.live_exchange(id)?
        {
            let mut active = ActiveExchange::new(exchange);
            return self.record_live_input(&mut active, input).map(|(_, patch)| Some(patch));
        }

        let current = self.exchange_for_settlement(id)?;
        let live = current.is_some();
        let mut exchange = match current {
            Some(exchange) => exchange,
            None => self.store.load_exchange(id)?.context("accepted receipt has no original exchange")?,
        };
        let now_ms = self.clock.now_ms();
        let (prepared, _) = self.save_input(&exchange, input, now_ms)?;
        input.receipt.mark_input_appended();
        // Finished exchanges only accept duplicates. Redrawing one would replace its successor's status.
        if exchange.is_finished() {
            return Ok(None);
        }
        let patch = if live {
            exchange.apply_accepted_input(prepared, now_ms);
            self.update_live_exchange(exchange)
        } else if self.store.has_exchange_summary(&self.info.id, id)? {
            self.refresh_indexed_exchange(id)
        } else {
            self.check_history_writer()?;
            self.reconcile_timeline()
        }?;
        Ok(Some(patch))
    }

    fn record_live_input(
        &mut self,
        active: &mut ActiveExchange,
        input: &AcceptedInput,
    ) -> Result<(String, TimelineChange)> {
        let now_ms = self.clock.now_ms();
        let (prepared, incremental) = self.save_input(active.record(), input, now_ms)?;
        let mut timeline = SessionTimeline::lock(&self.observer.timeline)?;
        if incremental && timeline.can_append_input(active.record()) {
            let (id, changed) = active.update(&mut timeline, |exchange| {
                let (prompt, changed) = exchange.apply_accepted_input(prepared, now_ms);
                Ok((prompt.id.clone(), changed))
            })?;
            input.receipt.mark_input_appended();
            let exchange = active.record();
            let prompt = exchange.input_node(&id).expect("accepted input");
            let status = self.exchange_status(Some(exchange))?;
            let patch = timeline.publish_input(&exchange.id, prompt, changed, &status)?;
            return Ok((id, patch));
        }
        drop(timeline);
        // Placement handles belong to this record, so install before merging any changed rows.
        let (prompt, _) = active.record_mut().apply_accepted_input(prepared, now_ms);
        let id = prompt.id.clone();
        input.receipt.mark_input_appended();
        let patch = self.publish_exchange(active.shared_mut());
        if patch.is_err() {
            self.retain_exchange(active)?;
        }
        Ok((id, patch?))
    }

    /// Commit the receipt before changing the live exchange, outside the timeline lock.
    fn save_input(
        &mut self,
        exchange: &Exchange,
        input: &AcceptedInput,
        now_ms: i64,
    ) -> Result<(PreparedInput, bool)> {
        let submission = input.receipt.record()?;
        let receipt = input.receipt.receipt_id();
        let id = submission.input_message_id.clone().unwrap_or_else(|| receipt.as_str().to_owned());
        let content = self.observer.questions.input_content(submission.request.input.turn(), &input.text)?;
        let incremental = matches!(content, UserInputContent::UserText { .. } | UserInputContent::CheckResult { .. })
            && !self.observer.questions.has_exchange_questions(&exchange.id);
        let (intent, text) = content.exchange_input();
        let mut prepared = exchange.prepare_accepted_input(
            &input.scope, id, receipt.clone(), intent, text, input.route, now_ms,
        )?;
        prepared.retain_steering_attachments(input.route, submission.request.input.attachments());
        self.store.save_accepted_input(exchange, &input.scope, &input.receipt, &prepared, now_ms)?;
        Ok((prepared, incremental))
    }
}
