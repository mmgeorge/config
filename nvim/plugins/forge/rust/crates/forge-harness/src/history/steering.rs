//! Commit accepted user steering under its original prompt and invocation.

use crate::error::{Context, Result, ensure};
use forge_provider_api::InvocationScope;
use forge_provider_api::SubmissionId;
use rusqlite::Connection;

use crate::{
    history::{
        PromptId, HistoryStore,
        pending_messages::{PendingInputs, PendingSource},
    },
    session::provider::{
        ThreadScope,
        submission::{SubmissionStatus, SubmissionRecord},
    },
    session::{Exchange, PreparedInput, TerminalTurn},
};

use forge_history::{steering, turn::TurnKey};

use super::DeferredSteerRow;

impl HistoryStore {
    /// Commit the accepted input and retire its exact pending send together.
    pub(crate) fn save_accepted_input(
        &mut self,
        exchange: &Exchange,
        scope: &forge_provider_api::InvocationScope,
        receipt: &crate::session::provider::submission::Submission,
        input: &PreparedInput,
        now_ms: i64,
    ) -> Result<()> {
        let prompt = input.prompt(exchange);
        let display_at_ms = input.display_at_ms(exchange, now_ms);
        let thread = scope.thread();
        ensure!(
            scope.exchange_id.as_str() == exchange.id
                && thread.session_id().as_str() == exchange.session_id
                && thread.agent_id().as_str() == exchange.agent_id,
            "accepted input crosses original ownership"
        );
        ensure!(
            prompt.submission_id.as_ref() == Some(receipt.receipt_id()),
            "acceptance belongs to another receipt"
        );
        let record = receipt.record()?;
        let writer = self.writer()?;
        writer
            .commit_borrowed(
                super::writer::WriteScope::Session(exchange.session_id.clone()),
                |transaction| {
                    retain_accepted(
                        transaction,
                        scope,
                        &record,
                        &prompt.id,
                        prompt.consumption.is_consumed(),
                        display_at_ms,
                    )?;
                    transaction.remove_pending(&exchange.session_id, &prompt.id)
                },
            )
            .map_err(crate::HarnessError::from)
    }

    /// Stage turn results in memory without committing to SQLite.
    ///
    /// Turn results, usage, messages, tools, and steering rows are flushed in the
    /// single batched settlement transaction when the exchange settles.
    pub(crate) fn stage_terminal_turn_in_memory(
        &mut self,
        exchange: &Exchange,
        terminal: &TerminalTurn,
        pending_message_ids: &[String],
        pending: Option<&super::pending_messages::PendingInputs>,
    ) -> Result<Vec<crate::session::PreparedInput>> {
        ensure!(
            terminal.turn.address.scope.exchange_id.as_str() == exchange.id,
            "terminal evidence belongs to another exchange"
        );
        let result = terminal.turn.completed.result();
        if !matches!(
            result.outcome(),
            forge_exchange::turn::TurnOutcome::Completed { .. }
        ) {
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
        if !rows.is_empty() {
            self.pending_settlements
                .entry(exchange.id.clone())
                .or_default()
                .steers
                .extend(rows);
        }
        if let Some(pending_inputs) = pending {
            for id in pending_message_ids {
                pending_inputs.remove(id);
            }
        }
        Ok(prepared)
    }
}

/// Retain a positively accepted user steer or a rejected steer sent by its successor turn.
///
/// The caller supplies the exact steering receipt for the accepting invocation.
fn retain_accepted(
    connection: &Connection,
    scope: &InvocationScope,
    record: &SubmissionRecord,
    input_id: &str,
    consumed: bool,
    now_ms: i64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "steering acceptance requires a transaction"
    );
    let thread = scope.thread();
    ensure!(
        record.request.thread()? == thread
            && record
                .input_message_id
                .as_deref()
                .is_none_or(|id| id == input_id)
            && record
                .current_steering_attempt()
                .is_some_and(|(target, _)| target == scope),
        "input receipt crosses original ownership"
    );
    ensure!(
        matches!(record.send_state, SubmissionStatus::Accepted { .. })
            || consumed
                && (matches!(record.send_state, SubmissionStatus::Sending { .. })
                    || record.retired_for_stop()
                        && matches!(record.send_state, SubmissionStatus::Discarded)),
        "steering receipt has no provider acceptance"
    );
    let Some(prompt) = record.prompt_id() else {
        return Ok(());
    };
    retain_row(
        connection,
        scope,
        prompt,
        input_id,
        Some(&record.id),
        consumed,
        now_ms,
    )
}

/// Prepare visible inputs and durable rows for steering accepted by this invocation.
pub(in crate::history) fn prepare_pending_steering(
    exchange: &Exchange,
    scope: &InvocationScope,
    pending: Option<&PendingInputs>,
    accepted_ids: &[String],
    submission: Option<&SubmissionId>,
    at_ms: i64,
) -> Result<(Vec<PreparedInput>, Vec<DeferredSteerRow>)> {
    let Some(pending) = pending else {
        return Ok(Default::default());
    };
    let mut prepared = Vec::new();
    let mut rows = Vec::new();
    for id in accepted_ids {
        let Some(message) = pending.get(id) else {
            continue;
        };
        if matches!(message.source, PendingSource::Steering { .. }) {
            let prompt_id = message.input
                .prompt_id()
                .context("pending steer has no authored prompt")?;
            if !exchange.has_input_node(id) {
                prepared.push(exchange.prepare_pending_steer(scope, id.clone(), &message.input, at_ms)?);
            }
            rows.push(DeferredSteerRow::consumed(
                scope,
                prompt_id,
                id,
                submission,
                at_ms,
            ));
        }
    }
    Ok((prepared, rows))
}

fn retain_row(
    connection: &Connection,
    scope: &InvocationScope,
    prompt: PromptId,
    input_id: &str,
    submission_id: Option<&str>,
    consumed: bool,
    display_at_ms: i64,
) -> Result<()> {
    let thread = scope.thread();
    steering::retain_row(
        connection,
        TurnKey {
            session_id: thread.session_id().as_str(),
            exchange_id: scope.exchange_id.as_str(),
            turn_id: scope.turn_id.as_str(),
        },
        prompt,
        input_id,
        submission_id,
        consumed,
        display_at_ms,
    )
    .map_err(crate::HarnessError::from)
}
