//! Commit accepted user steering under its original prompt and invocation.

use anyhow::{Context, Result, ensure};
use forge_provider_api::{InvocationScope, SubmissionId, forge::TurnKind};
use rusqlite::{Connection, params};

use crate::{
    exchange::{Exchange, PreparedInput},
    provider::{
        ScopeOwner,
        session_execution::AcceptedInputDelivery,
        submission::{SendAttemptState, SubmissionRecord},
    },
    storage::{
        PromptId,
        pending_messages::{PendingInbox, PendingPayload, PendingSource},
    },
};

use super::admission::row_id;

/// Retain a positively accepted user steer or a rejected steer sent by its successor turn.
///
/// The caller supplies the exact steering receipt for the accepting invocation.
pub(in crate::storage) fn retain_accepted(
    connection: &Connection,
    scope: &InvocationScope,
    record: &SubmissionRecord,
    input_id: &str,
    consumption_observed: bool,
    now_ms: i64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "steering acceptance requires a transaction"
    );
    let owner = scope.owner();
    ensure!(
        record.request.owner()? == owner
            && record
                .input_message_id
                .as_deref()
                .is_none_or(|id| id == input_id)
            && record
                .steering_target()
                .is_some_and(|(target, _)| target == scope),
        "input receipt crosses original ownership"
    );
    ensure!(
        matches!(record.delivery, SendAttemptState::Accepted { .. })
            || consumption_observed
                && (matches!(record.delivery, SendAttemptState::Sending { .. })
                    || record.retired_for_stop()
                        && matches!(record.delivery, SendAttemptState::Discarded)),
        "steering receipt has no provider acceptance"
    );
    if !authored_steering(record) {
        return Ok(());
    }
    let prompt = record
        .request
        .input
        .authored_prompt_id()
        .context("an accepted user steer has no original authored prompt")?;
    retain_row(
        connection,
        scope,
        prompt,
        input_id,
        Some(&record.id),
        consumption_observed,
        now_ms,
    )
}

/// Commit the direct steering effects known from an accepted successor start.
///
/// Carried steers were already accepted under their original invocation. The
/// successor confirms their consumption in memory. A deferred steer that is the
/// successor's own prompt gets its first steering row in this transaction.
pub(in crate::storage) fn confirm_resumed_steering_at_start(
    connection: &Connection,
    exchange: &Exchange,
    scope: &InvocationScope,
    record: &SubmissionRecord,
    pending: Option<&PendingInbox>,
    now_ms: i64,
) -> Result<(Option<SubmissionId>, Option<PreparedInput>, Vec<String>)> {
    let owner = scope.owner();
    ensure!(
        scope.exchange_id.as_str() == exchange.id
            && owner.session_id().as_str() == exchange.session_id
            && record.request.owner()? == owner,
        "replacement start crosses original ownership"
    );
    let receipt = SubmissionId::try_from(record.id.as_str())?;
    let carried = exchange
        .restarted_steering_inputs(&receipt)
        .map(|prompt| prompt.id.as_str())
        .collect::<Vec<_>>();
    let accepted = retain_carried_steering(
        connection, exchange, scope, &receipt, pending, &carried, now_ms,
    )?;
    let prepared = if authored_steering(record)
        && record.steering_target() == Some((scope, AcceptedInputDelivery::TurnPrompt))
        && let Some(input_id) = &record.input_message_id
    {
        let prepared = exchange.prepare_recovered_dispatch(
            scope,
            input_id.clone(),
            receipt.clone(),
            record.request.input.text(),
            now_ms,
        )?;
        let prompt = record
            .request
            .input
            .authored_prompt_id()
            .context("a deferred steer has no original authored prompt")?;
        retain_row(
            connection,
            scope,
            prompt,
            input_id,
            Some(&record.id),
            true,
            now_ms,
        )?;
        Some(prepared)
    } else {
        None
    };
    Ok(((!carried.is_empty()).then_some(receipt), prepared, accepted))
}

fn authored_steering(record: &SubmissionRecord) -> bool {
    record.is_user_input()
        && matches!(
            record.request.input.turn().kind(),
            TurnKind::UserMessage { .. } | TurnKind::PlanDiscussion { .. }
        )
}

/// Keep adopted drafts accepted by this successor without duplicating earlier steers.
pub(in crate::storage) fn retain_carried_steering(
    connection: &Connection,
    exchange: &Exchange,
    scope: &InvocationScope,
    receipt: &SubmissionId,
    pending: Option<&PendingInbox>,
    input_ids: &[&str],
    now_ms: i64,
) -> Result<Vec<String>> {
    let mut accepted = Vec::new();
    for id in input_ids {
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
            matches!(source, PendingSource::Steering { exchange_id } if exchange_id == exchange.id),
            "replacement carries a pending steer from another exchange"
        );
        let prompt = input
            .authored_prompt_id()
            .context("adopted steer has no authored prompt")?;
        retain_row(
            connection,
            scope,
            prompt,
            id,
            Some(receipt.as_str()),
            true,
            now_ms,
        )?;
        accepted.push((*id).to_owned());
    }
    Ok(accepted)
}

/// Place positively accepted steering from a pending prelude in its new exchange.
pub(crate) fn prepare_pending_steering(
    exchange: &Exchange,
    scope: &InvocationScope,
    pending: Option<&PendingInbox>,
    accepted_ids: &[String],
    at_ms: i64,
) -> Result<Vec<PreparedInput>> {
    let Some(pending) = pending else {
        return Ok(Vec::new());
    };
    let mut prepared = Vec::new();
    for id in accepted_ids {
        if exchange.has_input_node(id) {
            continue;
        }
        let Some(message) = pending.get(id) else {
            continue;
        };
        let payload = message.decode()?;
        let PendingPayload::Provider(_) = &payload else {
            continue;
        };
        let (input, source) = payload.into_input_and_source()?;
        if matches!(source, PendingSource::Steering { .. }) {
            prepared.push(exchange.prepare_pending_steer(scope, id.clone(), &input, at_ms)?);
        }
    }
    Ok(prepared)
}

/// Write positively accepted pending steering under the invocation that received it.
pub(in crate::storage) fn retain_pending_steering(
    connection: &Connection,
    scope: &InvocationScope,
    submission: Option<&SubmissionId>,
    pending: Option<&PendingInbox>,
    accepted_ids: &[String],
    at_ms: i64,
) -> Result<()> {
    let Some(pending) = pending else {
        return Ok(());
    };
    for id in accepted_ids {
        let Some(message) = pending.get(id) else {
            continue;
        };
        let payload = message.decode()?;
        let PendingPayload::Provider(_) = &payload else {
            continue;
        };
        let (input, source) = payload.into_input_and_source()?;
        if matches!(source, PendingSource::Steering { .. }) {
            let prompt = input
                .authored_prompt_id()
                .context("pending steer has no authored prompt")?;
            retain_row(
                connection,
                scope,
                prompt,
                id,
                submission.map(SubmissionId::as_str),
                true,
                at_ms,
            )?;
        }
    }
    Ok(())
}

fn retain_row(
    connection: &Connection,
    scope: &InvocationScope,
    prompt: PromptId,
    input_id: &str,
    submission_id: Option<&str>,
    consumption_observed: bool,
    display_at_ms: i64,
) -> Result<()> {
    let changed = connection.execute(
        "INSERT INTO steer (session_id, exchange_id, turn_id, prompt_id, input_id, submission_id, display_at_ms)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7)
         ON CONFLICT (exchange_id, input_id) DO UPDATE
             SET display_at_ms = CASE WHEN ?8 THEN excluded.display_at_ms ELSE steer.display_at_ms END,
                 submission_id = COALESCE(steer.submission_id, excluded.submission_id)
         WHERE steer.session_id = excluded.session_id AND steer.turn_id = excluded.turn_id
           AND steer.prompt_id = excluded.prompt_id
           AND (steer.submission_id IS NULL OR excluded.submission_id IS NULL
                OR steer.submission_id = excluded.submission_id)",
        params![
            scope.owner().session_id().as_str(),
            row_id(scope.exchange_id.as_str())?,
            row_id(scope.turn_id.as_str())?,
            prompt.get(),
            input_id,
            submission_id,
            display_at_ms,
            consumption_observed,
        ],
    )?;
    ensure!(
        changed == 1,
        "steering acceptance conflicts with its original occurrence"
    );
    Ok(())
}

#[cfg(test)]
mod tests;
