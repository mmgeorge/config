//! Commit accepted user steering under its original prompt and invocation.

use crate::error::{Context, Result, ensure};
use forge_provider_api::InvocationScope;
use forge_provider_api::SubmissionId;
use rusqlite::Connection;

use crate::{
    history::{
        PromptId,
        pending_messages::{PendingInbox, PendingPayload, PendingSource},
    },
    session::provider::{
        ScopeOwner,
        submission::{SendAttemptState, SubmissionRecord},
    },
    session::{Exchange, PreparedInput},
};

use forge_history::{steering, turn::TurnOwner};

use super::DeferredSteerRow;

/// Retain a positively accepted user steer or a rejected steer sent by its successor turn.
///
/// The caller supplies the exact steering receipt for the accepting invocation.
pub(in crate::history) fn retain_accepted(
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
                .current_steering_attempt()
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
    let Some(prompt) = record.authored_prompt() else {
        return Ok(());
    };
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

/// Prepare visible inputs and durable rows for steering accepted by this invocation.
pub(in crate::history) fn prepare_pending_steering(
    exchange: &Exchange,
    scope: &InvocationScope,
    pending: Option<&PendingInbox>,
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
        let payload = message.decode()?;
        let PendingPayload::Provider(_) = &payload else {
            continue;
        };
        let (input, source) = payload.into_input_and_source()?;
        if matches!(source, PendingSource::Steering { .. }) {
            let prompt_id = input
                .authored_prompt_id()
                .context("pending steer has no authored prompt")?;
            if !exchange.has_input_node(id) {
                prepared.push(exchange.prepare_pending_steer(scope, id.clone(), &input, at_ms)?);
            }
            rows.push(DeferredSteerRow {
                turn_id: scope.turn_id.as_str().to_owned(),
                prompt_id,
                input_id: id.clone(),
                submission_id: submission.map(|id| id.as_str().to_owned()),
                consumption_observed: true,
                display_at_ms: at_ms,
            });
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
    consumption_observed: bool,
    display_at_ms: i64,
) -> Result<()> {
    let owner = scope.owner();
    steering::retain_row(
        connection,
        TurnOwner {
            session_id: owner.session_id().as_str(),
            exchange_id: scope.exchange_id.as_str(),
            turn_id: scope.turn_id.as_str(),
        },
        prompt,
        input_id,
        submission_id,
        consumption_observed,
        display_at_ms,
    )
    .map_err(crate::HarnessError::from)
}
