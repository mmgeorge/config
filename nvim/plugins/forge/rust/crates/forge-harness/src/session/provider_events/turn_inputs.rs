//! Confirm provider input against the active exchange before staging its history rows.

use std::sync::Arc;

use crate::clock::{Clock as _, SystemClock};
use crate::error::{Context, Result, ensure};
use crate::history::{DeferredSteerRow, HistoryStore};
use crate::session::provider::submission::{Submission, SubmissionRecord, SubmissionStore};
use forge_exchange::{
    Exchange, ExchangeOutcome, ExchangeState, MessageChange, NativeTurnStart, PreparedInput,
    TerminalTurn,
    input::{InputRoute, PromptId},
    turn::{TurnOutcome, TurnState},
};
use forge_history::pending_messages::{PendingInputs, PendingMessage, PendingSource};
use forge_provider_api::{InvocationScope, ItemEvent, ItemStart, SubmissionId, TurnAddress};
use forge_thread_identity::ThreadScope;

#[derive(Default)]
struct RestartedInputs {
    steers: Vec<DeferredSteerRow>,
    adopted: Vec<String>,
    confirmed: bool,
    recovered_prompt: Option<PreparedInput>,
}

/// Reject an echo of input that Forge sent to another turn, before the exchange records it.
pub(super) fn check_echo_owner(
    submissions: &Arc<SubmissionStore>,
    turn: &TurnAddress,
    event: &ItemEvent,
) -> Result<()> {
    let ItemEvent::Started(ItemStart::UserMessage(start)) = event else {
        return Ok(());
    };
    let Some(submission_id) = &start.submission_id else {
        return Ok(());
    };
    let record = submissions.submission(submission_id.as_str())?.record()?;
    ensure!(
        record.request.thread()? == turn.scope.thread()
            && record
                .current_steering_attempt()
                .is_none_or(|(scope, _)| scope == &turn.scope),
        "native input echo belongs to another invocation owner"
    );
    Ok(())
}

/// Confirm native user input and stage its steering rows.
pub(super) fn confirm_message_input(
    store: &mut HistoryStore,
    source: &Exchange,
    edit: &MessageChange,
    pending: &PendingInputs,
    submissions: &Arc<SubmissionStore>,
) -> Result<()> {
    let turn = &edit.turn;
    let message = edit
        .message(source)
        .context("accepted message lost its original owner")?;
    let Some(submission_id) = message.submission_id() else {
        return Ok(());
    };
    let record = submissions.submission(submission_id.as_str())?.record()?;
    let attempt = record.current_steering_attempt();
    let consumed = record
        .input_message_id
        .as_deref()
        .filter(|_| edit.placed() && record.task_receipt.is_none() && attempt.is_some());
    if let Some(input_id) = consumed
        && let Some(id) = edit.moved_input()
    {
        ensure!(input_id == id, "native input moved an unrelated prompt");
    }
    if !edit.restarted.is_empty() {
        confirm_carried_inputs(store, source, edit, pending, &record, submission_id)?;
    }
    if let Some(input_id) = consumed {
        if let Some(prompt) = record.prompt_id() {
            store.stage_steer(
                &source.id,
                DeferredSteerRow::consumed(
                    &turn.scope,
                    prompt,
                    input_id,
                    Some(submission_id),
                    message.opened_at_ms(),
                ),
            );
        }
        pending.remove(input_id);
    }
    Ok(())
}

/// Stage the inputs accepted by a root turn and mark when a restart became active.
///
/// The exchange close transaction writes the turn, steering and compaction rows.
pub(super) fn start_turn_inputs(
    store: &mut HistoryStore,
    exchange: &mut Exchange,
    start: &NativeTurnStart,
    pending_message_ids: &[String],
    submission: Option<&Submission>,
    pending: &PendingInputs,
) -> Result<(bool, bool)> {
    let scope = &start.address.scope;
    let closing_normally = exchange.state() == ExchangeState::Finalizing
        && exchange.finalization_outcome() == Some(ExchangeOutcome::Complete);
    if (exchange.state() != ExchangeState::Running && !closing_normally)
        || scope.exchange_id.as_str() != exchange.id
    {
        return Ok((false, false));
    }
    validate_started_turn(exchange, start)?;
    let record = submission.map(Submission::record).transpose()?;
    let submission_id = submission.map(Submission::receipt_id);
    let (prepared, pending_rows) = prepare_pending_steering(
        exchange,
        scope,
        pending,
        pending_message_ids,
        submission_id,
        start.started_at_ms,
    )?;
    let restarted = match record.as_deref().zip(submission_id) {
        Some((record, submission_id)) => prepare_restarted_inputs(
            exchange,
            scope,
            pending,
            record,
            submission_id,
            start.started_at_ms,
        )?,
        None => RestartedInputs::default(),
    };
    for id in pending_message_ids.iter().chain(&restarted.adopted) {
        pending.remove(id);
    }
    crate::history::turn_start::stage_started_turn(
        store,
        &exchange.id,
        start.started_at_ms,
        restarted.steers.into_iter().chain(pending_rows),
    );
    let confirmed = submission_id
        .filter(|_| restarted.confirmed)
        .is_some_and(|id| !exchange.confirm_restarted_steering(id, scope).is_empty());
    Ok((
        true,
        apply_started_inputs(exchange, restarted.recovered_prompt, prepared) || confirmed,
    ))
}

/// Retain any inputs accepted by a completed invocation.
pub(super) fn complete_turn_inputs(
    store: &mut HistoryStore,
    exchange: &Exchange,
    terminal: &TerminalTurn,
    pending_message_ids: &[String],
    pending: &PendingInputs,
) -> Result<Vec<PreparedInput>> {
    ensure!(
        terminal.turn.address.scope.exchange_id.as_str() == exchange.id,
        "terminal evidence belongs to another exchange"
    );
    let result = terminal.turn.completed.result();
    if !matches!(result.outcome(), TurnOutcome::Completed { .. }) {
        return Ok(Vec::new());
    }
    let (prepared, rows) = prepare_pending_steering(
        exchange,
        &terminal.turn.address.scope,
        pending,
        pending_message_ids,
        None,
        result.completed_at_ms(),
    )?;
    store.stage_steers(&exchange.id, rows);
    for id in pending_message_ids {
        pending.remove(id);
    }
    Ok(prepared)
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

fn confirm_carried_inputs(
    store: &mut HistoryStore,
    exchange: &Exchange,
    edit: &MessageChange,
    pending: &PendingInputs,
    record: &SubmissionRecord,
    submission: &SubmissionId,
) -> Result<()> {
    let now_ms = SystemClock.now_ms();
    for id in &edit.restarted {
        ensure!(
            record
                .request
                .input
                .turn()
                .restarted_steering_ids()
                .any(|value| value == id),
            "native input confirmed someone else's carried steer"
        );
        let row = exchange
            .input_node(id)
            .context("replacement lost its carried steer")?;
        if row.submission_id.is_some() {
            continue;
        }
        if let Some(queued) = pending.get(id) {
            let prompt = adopted_steer_prompt(exchange, &queued)?;
            store.stage_steer(
                &exchange.id,
                DeferredSteerRow::consumed(&edit.turn.scope, prompt, id, Some(submission), now_ms),
            );
        }
        pending.remove(id);
    }
    Ok(())
}

fn prepare_restarted_inputs(
    exchange: &Exchange,
    scope: &InvocationScope,
    pending: &PendingInputs,
    record: &SubmissionRecord,
    submission_id: &SubmissionId,
    started_at_ms: i64,
) -> Result<RestartedInputs> {
    ensure!(
        record.request.thread()? == scope.thread(),
        "replacement start crosses original ownership"
    );
    let mut inputs = RestartedInputs::default();
    for carried in exchange.restarted_steering_inputs(submission_id) {
        let id = &carried.id;
        inputs.confirmed = true;
        if carried.submission_id.is_some() {
            continue;
        }
        let prompt = pending
            .get(id)
            .context("replacement lost its adopted pending steer")?;
        let prompt_id = adopted_steer_prompt(exchange, &prompt)?;
        inputs.steers.push(DeferredSteerRow::consumed(
            scope,
            prompt_id,
            id,
            Some(submission_id),
            started_at_ms,
        ));
        inputs.adopted.push(id.clone());
    }
    if let Some(prompt) = record.prompt_id()
        && record.current_steering_attempt() == Some((scope, InputRoute::Turn))
        && let Some(input_id) = &record.input_message_id
    {
        inputs.recovered_prompt = Some(exchange.prepare_recovered_prompt(
            scope,
            input_id.clone(),
            submission_id.clone(),
            record.request.input.text(),
            started_at_ms,
        )?);
        inputs.steers.push(DeferredSteerRow::consumed(
            scope,
            prompt,
            input_id,
            Some(submission_id),
            started_at_ms,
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

fn adopted_steer_prompt(exchange: &Exchange, queued: &PendingMessage) -> Result<PromptId> {
    ensure!(
        matches!(&queued.source, PendingSource::Steering { exchange_id } if exchange_id == &exchange.id),
        "replacement carries a pending steer from another exchange"
    );
    queued
        .input
        .prompt_id()
        .context("adopted steer has no authored prompt")
}

fn prepare_pending_steering(
    exchange: &Exchange,
    scope: &InvocationScope,
    pending: &PendingInputs,
    accepted_ids: &[String],
    submission: Option<&SubmissionId>,
    at_ms: i64,
) -> Result<(Vec<PreparedInput>, Vec<DeferredSteerRow>)> {
    let mut prepared = Vec::new();
    let mut rows = Vec::new();
    for id in accepted_ids {
        let Some(message) = pending.get(id) else {
            continue;
        };
        if matches!(message.source, PendingSource::Steering { .. }) {
            let prompt_id = message
                .input
                .prompt_id()
                .context("pending steer has no authored prompt")?;
            if !exchange.has_input_node(id) {
                prepared.push(exchange.prepare_pending_steer(
                    scope,
                    id.clone(),
                    &message.input,
                    at_ms,
                )?);
            }
            rows.push(DeferredSteerRow::consumed(
                scope, prompt_id, id, submission, at_ms,
            ));
        }
    }
    Ok((prepared, rows))
}
