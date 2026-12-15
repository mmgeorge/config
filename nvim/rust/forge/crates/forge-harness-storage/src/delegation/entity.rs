//! Settle child results and queue their prepared provider input together.

use super::{decode_source, source_code};
use crate::ensure;
use crate::{Context, Result};
use forge_provider_api::forge::{AgentResult, ROOT_AGENT_PATH, TurnInput};
use rusqlite::{Connection, OptionalExtension, params};

use crate::pending_messages::{PendingMessage, enqueue};
use forge_exchange::{
    ExchangeOutcome, ExchangeState,
    agent::{AgentSource, AgentTask},
    input::ProviderInput,
};

use crate::{
    exchange::ExchangeOwner,
    identity::row_id,
    state_code::StateCode,
    turn::{self, InterruptionCause, TurnFinish, TurnOwner},
};

/// Settle any owned rows that the child stopped before native collection committed.
pub fn settle_unfinished(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    resident: &forge_exchange::Exchange,
    completed_at_ms: i64,
) -> Result<()> {
    use forge_exchange::turn::{TurnOutcome, TurnState};

    let cause =
        (resident.state() == ExchangeState::Cancelled).then_some(InterruptionCause::Stopped);
    for turn in &resident.turn {
        let TurnState::Finished { outcome } = turn.state() else {
            crate::bail!("closed child retains a live native turn");
        };
        if matches!(outcome, TurnOutcome::Completed { .. }) {
            continue;
        }
        let finished_at = turn
            .completed_at_ms()
            .context("settled child turn has no finish time")?;
        let local = TurnOwner {
            session_id: owner.session_id,
            exchange_id: owner.exchange_id,
            turn_id: turn.provider().scope.turn_id.as_str(),
        };
        let finish = TurnFinish {
            outcome,
            checkpoint_id: turn
                .completed()
                .and_then(|receipt| receipt.result().checkpoint_id().cloned()),
            observed_duration_ms: finished_at
                .checked_sub(turn.started_at_ms())
                .and_then(|duration| u64::try_from(duration).ok()),
            reported_duration_ms: turn.duration_ms(),
            cause: cause.filter(|_| outcome == TurnOutcome::Interrupted),
        };
        turn::record::settle(connection, local, finished_at, None, &finish)?;
    }
    let exchange_id = row_id(owner.exchange_id)?;
    crate::message::entity::interrupt_detached_for_exchange(
        connection,
        exchange_id,
        completed_at_ms,
    )?;
    crate::tool::entity::settle_unfinished_for_exchange(
        connection,
        exchange_id,
        completed_at_ms,
        cause,
    )?;
    Ok(())
}

/// Distinguish a newly prepared child close from a replay of its committed result.
pub enum AssignmentClose {
    /// The caller must close the exchange and publish its optional report after commit.
    Prepared(Option<PendingMessage>),
    /// This exchange already committed the same result.
    Replayed,
}

/// Stage a result from the resident child using the source close transaction.
///
/// Close the original exchange before committing this transaction. A failure
/// rolls back both the close facts and the report.
pub fn prepare_assignment_close(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    agent_id: &str,
    task_path: &str,
    task: &AgentTask,
    finalization_error: Option<&str>,
    parent_stopped: Option<bool>,
) -> Result<AssignmentClose> {
    ensure!(
        task.id == owner.exchange_id
            && task.agent_id == owner.session_id
            && task.agent_id == agent_id,
        "managed result changed its local exchange owner"
    );
    let completed_at_ms = task.completed_at_ms.context("child result is unsettled")?;
    let state = task.state;
    let outcome = ExchangeOutcome::try_from(state)?;
    let Some((recipient, assigning_exchange_id)) = record_evidence(
        connection,
        owner,
        None,
        task.error.as_deref(),
        task.cancelled_by,
    )?
    else {
        let previous = connection.query_row(
            "SELECT state, closed_at_ms, assignment_error, assignment_cancelled_by FROM exchange
             WHERE id = ?1 AND session_id = ?2 AND assignment_operation_id IS NOT NULL",
            params![row_id(owner.exchange_id)?, owner.session_id],
            |row| Ok((row.get::<_, StateCode<ExchangeState>>(0)?.0,
                row.get::<_, Option<i64>>(1)?, row.get::<_, Option<String>>(2)?,
                row.get::<_, Option<String>>(3)?)),
        ).context("child retry has no original assignment")?;
        ensure!(
            previous.0 == state
                && previous.1 == Some(completed_at_ms)
                && previous.2.as_deref() == task.error.as_deref()
                && previous.3.as_deref() == task.cancelled_by.map(source_code),
            "child retry differs from its committed result"
        );
        if state == ExchangeState::Complete {
            ensure!(
                response(connection, owner)? == task.final_response,
                "child retry changed its committed response"
            );
        }
        return Ok(AssignmentClose::Replayed);
    };
    if task.parent_reported {
        return Ok(AssignmentClose::Prepared(None));
    }
    ensure!(
        recipient == task.session_id && assigning_exchange_id == row_id(&task.parent_exchange_id)?,
        "child result changed its assigning exchange"
    );
    let stopped_with_parent = if state != ExchangeState::Cancelled {
        false
    } else if let Some(stopped) = parent_stopped {
        stopped
    } else {
        connection.query_row(
            "SELECT close_cause IS 'stopped' FROM exchange WHERE id = ?1 AND session_id = ?2",
            params![assigning_exchange_id, recipient],
            |row| row.get(0),
        )?
    };
    let report = AgentResult {
        agent: task_path.to_owned(),
        task_id: task.id.clone(),
        status: result_status(outcome).to_owned(),
        response: task
            .final_response
            .clone()
            .filter(|_| state == ExchangeState::Complete),
        error: assignment_diagnostic(
            state,
            task.error.as_deref(),
            task.cancelled_by,
            stopped_with_parent,
            finalization_error,
        ),
    };
    let pending = enqueue_report(
        connection,
        owner.exchange_id,
        recipient,
        assigning_exchange_id,
        report,
    )?;
    Ok(AssignmentClose::Prepared(Some(pending)))
}

/// Retain a detached child result and queue its report after closing its original exchange.
pub fn publish_recovered_assignment(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    outcome: ExchangeOutcome,
    completed_at_ms: i64,
) -> Result<()> {
    let state = outcome.state();
    let assignment = connection
        .query_row(
            "SELECT child.name, work.assignment_error, work.assignment_cancelled_by,
                    parent.close_cause, work.close_diagnostic
             FROM exchange AS work
             JOIN exchange AS parent ON parent.id = work.assigning_exchange_id
             JOIN session AS child ON child.id = work.session_id
             WHERE work.id = ?1 AND work.session_id = ?2",
            params![row_id(owner.exchange_id)?, owner.session_id],
            |row| {
                Ok((
                    row.get::<_, String>(0)?,
                    row.get::<_, Option<String>>(1)?,
                    row.get::<_, Option<String>>(2)?,
                    row.get::<_, Option<String>>(3)?,
                    row.get::<_, Option<String>>(4)?,
                ))
            },
        )
        .optional()?;
    let Some((name, saved_error, saved_cancellation, parent_close_cause, finalization_error)) =
        assignment
    else {
        return Ok(());
    };
    let cancelled_by = saved_cancellation
        .as_deref()
        .map(decode_source)
        .transpose()?
        .or((state == ExchangeState::Cancelled
            && parent_close_cause.as_deref() == Some("stopped"))
        .then_some(AgentSource::User));
    let error = saved_error.or_else(|| match state {
        ExchangeState::Interrupted => Some("Runtime restarted before the child completed".into()),
        ExchangeState::Cancelled => cancelled_by.map(|source| source.cancellation_reason().into()),
        ExchangeState::Failed | ExchangeState::Complete => None,
        ExchangeState::Queued | ExchangeState::Running | ExchangeState::Finalizing => {
            unreachable!()
        }
    });
    let response = if state == ExchangeState::Complete {
        response(connection, owner)?
    } else {
        None
    };
    let (recipient, assigning_exchange_id) = record_evidence(
        connection,
        owner,
        Some(completed_at_ms),
        error.as_deref(),
        cancelled_by,
    )?
    .context("managed recovery has no matching closed exchange")?;
    enqueue_report(
        connection,
        owner.exchange_id,
        recipient,
        assigning_exchange_id,
        AgentResult {
            agent: format!("{ROOT_AGENT_PATH}/{name}"),
            task_id: owner.exchange_id.to_owned(),
            status: result_status(outcome).to_owned(),
            response,
            error: assignment_diagnostic(
                state,
                error.as_deref(),
                cancelled_by,
                parent_close_cause.as_deref() == Some("stopped"),
                finalization_error.as_deref(),
            ),
        },
    )?;
    Ok(())
}

/// Present the same assignment evidence on live close and detached recovery.
fn assignment_diagnostic(
    state: ExchangeState,
    error: Option<&str>,
    cancelled_by: Option<AgentSource>,
    parent_stopped: bool,
    finalization_error: Option<&str>,
) -> Option<String> {
    let reason = cancelled_by.map(AgentSource::cancellation_reason);
    let cancellation = if state == ExchangeState::Cancelled && parent_stopped {
        Some(AgentTask::STOPPED_REQUEST_CANCELLATION)
    } else {
        reason
    };
    let primary = error.filter(|_| state != ExchangeState::Complete && error != reason);
    let mut details = Vec::new();
    for detail in [primary, cancellation, finalization_error]
        .into_iter()
        .flatten()
    {
        if !details.contains(&detail) {
            details.push(detail);
        }
    }
    (!details.is_empty()).then(|| details.join("\n"))
}

/// Get the bounded response selected by the saved child summary.
pub fn response(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<Option<String>> {
    let bounds = connection
        .query_row(
            "SELECT summary.response_stream_id, summary.response_text_end_byte
             FROM exchange_summary AS summary
             JOIN exchange AS work ON work.id = summary.exchange_id
             WHERE work.id = ?1 AND work.session_id = ?2",
            params![row_id(owner.exchange_id)?, owner.session_id],
            |row| {
                Ok((
                    row.get::<_, Option<String>>(0)?,
                    row.get::<_, Option<usize>>(1)?,
                ))
            },
        )
        .optional()?;
    match bounds {
        Some((Some(stream), Some(end))) if end > 0 => {
            let page = crate::content::read_bytes(connection, &stream, 0, end)?;
            ensure!(
                page.content.len() == end,
                "child response range is incomplete"
            );
            Ok(Some(String::from_utf8(page.content)?))
        }
        None | Some((None, None) | (Some(_), Some(0))) => Ok(None),
        Some(_) => crate::bail!("child response has no complete range"),
    }
}

fn record_evidence(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    closed_at_ms: Option<i64>,
    error: Option<&str>,
    cancelled_by: Option<AgentSource>,
) -> Result<Option<(String, i64)>> {
    ensure!(
        !connection.is_autocommit(),
        "managed result requires a write transaction"
    );
    Ok(connection
        .query_row(
            "UPDATE exchange SET assignment_error = COALESCE(?4, assignment_error),
                assignment_cancelled_by = COALESCE(?5, assignment_cancelled_by)
         WHERE id = ?1 AND session_id = ?2 AND closed_at_ms IS ?3
             AND assignment_operation_id IS NOT NULL
         RETURNING assigning_session_id, assigning_exchange_id",
            params![
                row_id(owner.exchange_id)?,
                owner.session_id,
                closed_at_ms,
                error,
                cancelled_by.map(source_code),
            ],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?)
}

fn enqueue_report(
    connection: &Connection,
    exchange_id: &str,
    recipient: String,
    assigning_exchange_id: i64,
    report: AgentResult,
) -> Result<PendingMessage> {
    let turn = TurnInput::child_continuation(vec![report]).context("child result is empty")?;
    let message = PendingMessage::prepare_child_report(
        AgentTask::report_id(exchange_id),
        recipient,
        &ProviderInput::new(turn),
        &assigning_exchange_id.to_string(),
    )?;
    enqueue(connection, &message)?;
    Ok(message)
}

fn result_status(outcome: ExchangeOutcome) -> &'static str {
    match outcome {
        ExchangeOutcome::Complete => "complete",
        ExchangeOutcome::Failed => "failed",
        ExchangeOutcome::Cancelled => "cancelled",
        ExchangeOutcome::Interrupted => "interrupted",
    }
}
