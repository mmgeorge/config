//! Apply provider acknowledgments to the exchange that sent the input.

use super::*;
use crate::session::PreparedInput;
use crate::session::input::UserInputContent;
use crate::session::provider::events::AcceptedInput;
use crate::session::provider::submission::{SubmissionRecord, SubmissionStatus};
use forge_history::turn::TurnKey;

impl Session {
    /// A refused steer can arrive as the opening prompt of a successor invocation.
    pub(in crate::session) fn accept_input(
        &mut self,
        active: &mut ActiveExchange,
        stream: &ProviderStream,
        input: &AcceptedInput,
    ) -> Result<Vec<SessionUpdate>> {
        crate::error::ensure!(
            input.scope == stream.scope
                || stream.engine.admitted_inputs(&stream.scope, &input.scope)?.is_some(),
            "acceptance receipt crosses provider invocation"
        );
        active.can_restore_prompt = false;
        if *input.receipt.input_appended().borrow() {
            return Ok(Vec::new());
        }
        let (id, patch) = self.record_live_input(active, input)?;
        let prompt = active.record().input_node(&id).expect("accepted input");
        // Typed answers are visible at acceptance. Notify the composer only on consumption.
        let prompt = prompt.consumption.is_consumed().then(|| Box::new(prompt.clone()));
        Ok(vec![
            SessionUpdate::TimelineNode { prompt },
            SessionUpdate::DocumentChanged(patch),
        ])
    }

    /// Finish an acknowledgement after its provider invocation has closed.
    pub(in crate::session) fn accept_late_input(
        &mut self,
        input: &AcceptedInput,
    ) -> Result<Option<TimelineChange>> {
        let id = input.scope.exchange_id.as_str();
        if self.waiting_exchange_id() == Some(id)
            && let Some(exchange) = self.live_exchange(id)?
        {
            return self.update_waiting_exchange(exchange, |session, active| {
                session.record_live_input(active, input).map(|(_, patch)| Some(patch))
            });
        }

        let live = self.timeline_exchange(id)?;
        let saved;
        let exchange = match live.as_deref() {
            Some(exchange) => exchange,
            None => {
                saved = self.store.load_exchange(id)?.context("accepted input has no original exchange")?;
                &saved
            }
        };
        let now_ms = self.clock.now_ms();
        let (prepared, _) = self.save_input(exchange, input, now_ms)?;
        input.receipt.mark_input_appended();
        // Finished exchanges only accept duplicates. Redrawing one would replace its successor's status.
        if exchange.is_finished() {
            return Ok(None);
        }
        let patch = if let Some(mut exchange) = live {
            std::sync::Arc::make_mut(&mut exchange).apply_accepted_input(prepared, now_ms);
            self.update_shared_exchange(&mut exchange)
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
        let mut timeline = SessionTimeline::lock(&self.view.timeline)?;
        if incremental && timeline.can_append_input(active.record()) {
            let (id, changed) = active.update(&mut timeline, |exchange| {
                let (prompt, changed) = exchange.apply_accepted_input(prepared, now_ms);
                Ok((prompt.id.clone(), changed))
            })?;
            input.receipt.mark_input_appended();
            let exchange = active.record();
            let prompt = exchange.input_node(&id).expect("accepted input");
            let status = self.exchange_status(Some(exchange))?;
            let patch = timeline.append_input(&exchange.id, prompt, changed, &status)?;
            return Ok((id, patch));
        }
        drop(timeline);
        // Placement handles belong to this record, so install before merging any changed rows.
        let (prompt, _) = active.record_mut().apply_accepted_input(prepared, now_ms);
        let id = prompt.id.clone();
        input.receipt.mark_input_appended();
        let patch = self.update_shared_exchange(active.shared_mut());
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
        let content = self.view.questions.input_content(submission.request.input.turn(), &input.text)?;
        let incremental = matches!(content, UserInputContent::UserText { .. } | UserInputContent::CheckResult { .. })
            && !self.view.questions.has_exchange_questions(&exchange.id);
        let (intent, text) = content.exchange_input();
        let mut prepared = exchange.prepare_accepted_input(
            &input.scope, id, receipt.clone(), intent, text, input.route, now_ms,
        )?;
        prepared.retain_steering_attachments(input.route, submission.request.input.attachments());
        let prompt = prepared.prompt(exchange);
        let consumed = prompt.consumption.is_consumed();
        validate_accepted_input(exchange, input, &submission, prompt, consumed)?;
        self.store.save_accepted_input(
            TurnKey {
                session_id: &exchange.session_id,
                exchange_id: &exchange.id,
                turn_id: input.scope.turn_id.as_str(),
            },
            &prompt.id,
            submission.prompt_id(),
            receipt,
            consumed,
            prepared.display_at_ms(exchange, now_ms),
        )?;
        Ok((prepared, incremental))
    }
}

fn validate_accepted_input(
    exchange: &Exchange,
    input: &AcceptedInput,
    submission: &SubmissionRecord,
    prompt: &forge_exchange::ExchangeInput,
    consumed: bool,
) -> Result<()> {
    let scope = &input.scope;
    let thread = scope.thread();
    crate::error::ensure!(
        scope.exchange_id.as_str() == exchange.id
            && thread.session_id().as_str() == exchange.session_id
            && thread.agent_id().as_str() == exchange.agent_id,
        "accepted input crosses original ownership"
    );
    crate::error::ensure!(
        prompt.submission_id.as_ref() == Some(input.receipt.receipt_id()),
        "acceptance belongs to another receipt"
    );
    crate::error::ensure!(
        submission.request.thread()? == thread
            && submission.input_message_id.as_deref().is_none_or(|id| id == prompt.id.as_str())
            && submission.current_steering_attempt().is_some_and(|(target, _)| target == scope),
        "input receipt crosses original ownership"
    );
    crate::error::ensure!(
        matches!(submission.send_state, SubmissionStatus::Accepted { .. })
            || consumed
                && (matches!(submission.send_state, SubmissionStatus::Sending { .. })
                    || submission.retired_for_stop()
                        && matches!(submission.send_state, SubmissionStatus::Discarded)),
        "steering receipt has no provider acceptance"
    );
    Ok(())
}
