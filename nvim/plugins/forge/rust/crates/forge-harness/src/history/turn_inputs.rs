use crate::error::{Context, Result, ensure};
use crate::session::provider::{
    InvocationScope, ThreadScope,
    submission::{Submission, SubmissionRecord},
};
use crate::session::{Exchange, ExchangeOutcome, ExchangeState, NativeTurnStart, PreparedInput};
use forge_exchange::{input::InputRoute, turn::TurnState};
use forge_provider_api::SubmissionId;

use super::{
    DeferredSteerRow, HistoryStore,
    pending_messages::{PendingInputs, PendingSource},
    steering::prepare_pending_steering,
};

#[derive(Default)]
struct RestartedInputs {
    steers: Vec<DeferredSteerRow>,
    adopted: Vec<String>,
    confirmed: bool,
    recovered_prompt: Option<PreparedInput>,
}

/// Read the authored prompt for a steer that a replacement turn adopted.
pub(super) fn adopted_steer_prompt(
    exchange: &Exchange,
    queued: &super::pending_messages::PendingMessage,
) -> Result<super::PromptId> {
    ensure!(
        matches!(&queued.source, PendingSource::Steering { exchange_id } if exchange_id == &exchange.id),
        "replacement carries a pending steer from another exchange"
    );
    queued.input.prompt_id().context("adopted steer has no authored prompt")
}

impl HistoryStore {
    /// Stage the inputs accepted by a root turn and mark when a restart became active.
    ///
    /// The exchange close transaction writes the turn, steering and compaction rows.
    pub(crate) fn stage_root_native_turn_start(
        &mut self,
        exchange: &mut Exchange,
        start: &NativeTurnStart,
        pending_message_ids: &[String],
        submission: Option<&Submission>,
        pending: Option<&PendingInputs>,
    ) -> Result<(bool, bool)> {
        let scope = &start.address.scope;
        let continuation = exchange.state() == ExchangeState::Finalizing
            && exchange.finalization_outcome() == Some(ExchangeOutcome::Complete);
        if (exchange.state() != ExchangeState::Running && !continuation)
            || scope.exchange_id.as_str() != exchange.id
        {
            return Ok((false, false));
        }
        validate_started_turn(exchange, start)?;
        let record = submission.map(Submission::record).transpose()?;
        let receipt = record
            .as_ref()
            .map(|record| record.id.parse::<SubmissionId>())
            .transpose()?;
        let (prepared, pending_rows) = prepare_pending_steering(
            exchange,
            scope,
            pending,
            pending_message_ids,
            receipt.as_ref(),
            start.started_at_ms,
        )?;
        let restarted = match record.as_ref().zip(receipt.as_ref()) {
            Some((record, receipt)) => prepare_restarted_inputs(
                exchange,
                scope,
                pending,
                record,
                receipt,
                start.started_at_ms,
            )?,
            None => RestartedInputs::default(),
        };
        if let Some(pending_inputs) = pending {
            for id in pending_message_ids.iter().chain(&restarted.adopted) {
                pending_inputs.remove(id);
            }
        }
        let settlement = self.pending_settlements.entry(exchange.id.clone()).or_default();
        settlement.steers.extend(restarted.steers.into_iter().chain(pending_rows));
        settlement.restarted_compaction_at = Some(start.started_at_ms);
        let confirmed = receipt.filter(|_| restarted.confirmed).is_some_and(|receipt| {
            !exchange.confirm_restarted_steering(&receipt, scope).is_empty()
        });
        Ok((true, apply_started_inputs(exchange, restarted.recovered_prompt, prepared) || confirmed))
    }
}

fn validate_started_turn(exchange: &Exchange, start: &NativeTurnStart) -> Result<()> {
    let turn = exchange.turn.last().context("native start lost its turn")?;
    let thread = start.address.scope.thread();
    let cancelled = exchange.collection.is_some() && start.previous_cancellation_requested;
    ensure!(
        turn.provider() == &start.address
            && turn.state() == TurnState::Running
            && turn.items().is_empty()
            && exchange.cancellation_requested == cancelled
            && !exchange.stop_unrecorded_provider_work
            && thread.session_id().as_str() == exchange.session_id
            && thread.agent_id().as_str() == exchange.agent_id,
        "native start lost its admitted state"
    );
    Ok(())
}

fn prepare_restarted_inputs(
    exchange: &Exchange,
    scope: &InvocationScope,
    pending: Option<&PendingInputs>,
    record: &SubmissionRecord,
    receipt: &SubmissionId,
    started_at_ms: i64,
) -> Result<RestartedInputs> {
    ensure!(
        record.request.thread()? == scope.thread(),
        "replacement start crosses original ownership"
    );
    let mut inputs = RestartedInputs::default();
    for carried in exchange.restarted_steering_inputs(receipt) {
        let id = &carried.id;
        inputs.confirmed = true;
        if carried.submission_id.is_some() {
            continue;
        }
        let prompt = pending
            .and_then(|pending_inputs| pending_inputs.get(id))
            .context("replacement lost its adopted pending steer")?;
        let prompt_id = adopted_steer_prompt(exchange, &prompt)?;
        inputs.steers.push(DeferredSteerRow::consumed(
            scope, prompt_id, id, Some(receipt), started_at_ms,
        ));
        inputs.adopted.push(id.clone());
    }
    if let Some(prompt) = record.prompt_id()
        && record.current_steering_attempt() == Some((scope, InputRoute::Turn))
        && let Some(input_id) = &record.input_message_id
    {
        inputs.recovered_prompt = Some(exchange.prepare_recovered_prompt(
            scope, input_id.clone(), receipt.clone(), record.request.input.text(), started_at_ms,
        )?);
        inputs.steers.push(DeferredSteerRow::consumed(
            scope, prompt, input_id, Some(receipt), started_at_ms,
        ));
    }
    Ok(inputs)
}

fn apply_started_inputs(
    exchange: &mut Exchange,
    recovered_prompt: Option<PreparedInput>,
    prepared: Vec<PreparedInput>,
) -> bool {
    let mut added = recovered_prompt.is_some();
    if let Some(recovered_prompt) = recovered_prompt {
        exchange.apply_prepared_input(recovered_prompt);
    }
    for prepared in prepared {
        if !exchange.has_input_node(&prepared.prompt(exchange).id) {
            exchange.apply_prepared_input(prepared);
            added = true;
        }
    }
    added
}
