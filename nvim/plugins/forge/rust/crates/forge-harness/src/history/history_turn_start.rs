use crate::error::{Context, Result, ensure};
use crate::session::provider::ScopeOwner;
use crate::session::provider::submission::Submission;
use crate::session::{Exchange, ExchangeState, NativeTurnStart};
use forge_exchange::turn::TurnState;
use forge_provider_api::SubmissionId;

use super::{SqliteStore, pending_messages::PendingInbox};

impl SqliteStore {
    /// Stage root turn start and its carried input rows in memory without committing to SQLite.
    ///
    /// Turn rows, carried steering rows, and compaction timestamps are flushed in the single
    /// batched settlement transaction when the exchange finishes.
    pub(crate) fn stage_root_native_turn_start(
        &mut self,
        exchange: &mut Exchange,
        start: &NativeTurnStart,
        pending_message_ids: &[String],
        submission: Option<&Submission>,
        pending: Option<&PendingInbox>,
    ) -> Result<(bool, bool)> {
        let collecting = exchange.collection.is_some();
        let continuation = exchange.state() == ExchangeState::Finalizing
            && exchange.finalization_outcome() == Some(crate::session::ExchangeOutcome::Complete);
        if (exchange.state() != ExchangeState::Running && !continuation)
            || start.address.scope.exchange_id.as_str() != exchange.id
        {
            return Ok((false, false));
        }
        let turn = exchange.turn.last().context("native start lost its turn")?;
        ensure!(
            turn.provider() == &start.address
                && turn.state() == TurnState::Running
                && turn.items().is_empty()
                && (if collecting {
                    exchange.cancellation_requested == start.previous_cancellation_requested
                } else {
                    !exchange.cancellation_requested
                })
                && !exchange.stop_unrecorded_provider_work
                && start.address.scope.owner().session_id().as_str() == exchange.session_id
                && start.address.scope.owner().agent_id().as_str() == exchange.agent_id,
            "native start lost its admitted state"
        );
        let record = submission.map(Submission::record).transpose()?;
        let receipt = record
            .as_ref()
            .map(|r| r.id.parse::<SubmissionId>())
            .transpose()?;
        let mut adopted = Vec::new();
        let mut confirmed = None;
        let mut dispatched = None;
        let scope = &start.address.scope;
        let started_at_ms = start.observation.started_at_ms;
        let (accepted_prelude, pending_rows) = super::event_store::prepare_pending_steering(
            exchange,
            scope,
            pending,
            pending_message_ids,
            receipt.as_ref(),
            started_at_ms,
        )?;
        let mut rows = Vec::new();
        if let Some(record) = record.as_ref() {
            let owner = scope.owner();
            ensure!(
                scope.exchange_id.as_str() == exchange.id
                    && owner.session_id().as_str() == exchange.session_id
                    && record.request.owner()? == owner,
                "replacement start crosses original ownership"
            );
            let sub_id = SubmissionId::try_from(record.id.as_str())?;
            let carried = exchange
                .restarted_steering_inputs(&sub_id)
                .map(|prompt| prompt.id.clone())
                .collect::<Vec<_>>();
            for id in &carried {
                let row = exchange
                    .input_node(id)
                    .context("replacement lost its carried steer")?;
                if row.submission_id.is_some() {
                    continue;
                }
                let queued = pending
                    .and_then(|inbox| inbox.get(id))
                    .context("replacement lost its adopted pending steer")?;
                let (input, source) = queued.decode()?.into_input_and_source()?;
                ensure!(
                    matches!(source, super::pending_messages::PendingSource::Steering { exchange_id } if exchange_id == exchange.id),
                    "replacement carries a pending steer from another exchange"
                );
                let prompt = input
                    .authored_prompt_id()
                    .context("adopted steer has no authored prompt")?;
                rows.push(super::event_store::DeferredSteerRow {
                    turn_id: scope.turn_id.as_str().to_owned(),
                    prompt_id: prompt,
                    input_id: id.clone(),
                    submission_id: Some(sub_id.as_str().to_owned()),
                    consumption_observed: true,
                    display_at_ms: started_at_ms,
                });
                adopted.push(id.clone());
            }
            if !carried.is_empty() {
                confirmed = Some(sub_id.clone());
            }
            if let Some(prompt) = record.authored_prompt()
                && record.current_steering_attempt()
                    == Some((scope, forge_exchange::input::InputRoute::Turn))
                && let Some(input_id) = &record.input_message_id
            {
                let prepared = exchange.prepare_recovered_dispatch(
                    scope,
                    input_id.clone(),
                    sub_id,
                    record.request.input.text(),
                    started_at_ms,
                )?;
                rows.push(super::event_store::DeferredSteerRow {
                    turn_id: scope.turn_id.as_str().to_owned(),
                    prompt_id: prompt,
                    input_id: input_id.clone(),
                    submission_id: Some(record.id.clone()),
                    consumption_observed: true,
                    display_at_ms: started_at_ms,
                });
                dispatched = Some(prepared);
            }
        }
        if let Some(inbox) = pending {
            for id in pending_message_ids.iter().chain(&adopted) {
                inbox.remove(id);
            }
        }
        let settlement = self
            .pending_settlements
            .entry(exchange.id.clone())
            .or_default();
        settlement
            .steers
            .extend(rows.into_iter().chain(pending_rows));
        settlement.restarted_compaction_at = Some(started_at_ms);

        let changed = confirmed.is_some_and(|receipt| {
            !exchange
                .confirm_restarted_steering(&receipt, &start.address.scope)
                .is_empty()
        });
        let mut added = dispatched.is_some();
        if let Some(dispatched) = dispatched {
            exchange.apply_prepared_input(dispatched);
        }
        for prepared in accepted_prelude {
            if !exchange.has_input_node(&prepared.prompt(exchange).id) {
                exchange.apply_prepared_input(prepared);
                added = true;
            }
        }
        Ok((true, changed || added))
    }
}
