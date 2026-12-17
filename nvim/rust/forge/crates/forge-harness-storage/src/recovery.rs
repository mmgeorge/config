//! Settle detached execution from the retained exchange, turn and tool rows.
use crate::Result;
use crate::{
    check, compaction,
    exchange::{self, lifecycle::ExchangeCloseIntent},
    identity::{read_id, row_id},
    question,
    state_code::StateCode,
    turn::{self, InterruptionCause, TurnFinish, TurnOwner},
};
use forge_exchange::{ExchangeOutcome, ExchangeState};
use forge_provider_api::turn::TurnOutcome;
use rusqlite::{Connection, OptionalExtension, params};

pub struct DetachedExchange {
    pub id: i64,
    pub session_id: String,
    pub parent_id: Option<i64>,
    pub close_cause: Option<String>,
    pub stopped: bool,
    pub parent_stopped: bool,
    pub has_baseline: bool,
    pub closing_checkpoint_id: Option<String>,
    pub intent: Option<ExchangeCloseIntent>,
}

/// Read retained active timing without adding the interval since the last owner exited.
pub fn detached_elapsed_ms(connection: &Connection, exchange_id: i64) -> Result<u64> {
    Ok(connection.query_row(
        "SELECT max(observed_elapsed_ms, coalesce((
            SELECT sum(observed_duration_ms) FROM turn WHERE exchange_id = ?1
         ), 0)) FROM exchange WHERE id = ?1",
        [exchange_id],
        |row| row.get(0),
    )?)
}

pub fn detached_exchanges(
    connection: &Connection,
    session_id: &str,
) -> Result<Vec<DetachedExchange>> {
    let mut query = connection.prepare_cached(
        "SELECT work.id, work.assigning_exchange_id, work.close_cause,
                coalesce(parent.close_cause = 'stopped', 0), work.close_intent_json,
                work.baseline_checkpoint_id IS NOT NULL, work.closing_checkpoint_id
         FROM exchange AS work LEFT JOIN exchange AS parent ON parent.id = work.assigning_exchange_id
         WHERE work.session_id = ?1 AND work.state IN (?2, ?3) ORDER BY work.id",
    )?;
    let mut rows = query.query(params![
        session_id,
        StateCode(ExchangeState::Queued),
        StateCode(ExchangeState::Running),
    ])?;
    let mut exchanges = Vec::new();
    while let Some(row) = rows.next()? {
        let intent: Option<String> = row.get(4)?;
        exchanges.push(DetachedExchange {
            id: row.get(0)?,
            session_id: session_id.to_owned(),
            parent_id: row.get(1)?,
            close_cause: row.get(2)?,
            stopped: false,
            parent_stopped: row.get(3)?,
            has_baseline: row.get(5)?,
            closing_checkpoint_id: row.get(6)?,
            intent: intent.as_deref().map(serde_json::from_str).transpose()?,
        });
    }
    Ok(exchanges)
}

pub fn settle_owned_rows(
    connection: &Connection,
    objects: &forge_checkpoint::ObjectStore,
    owner: exchange::ExchangeOwner<'_>,
    cause: InterruptionCause,
    occurred_at_ms: i64,
) -> Result<()> {
    use turn::record::Lifecycle;

    let exchange_id = row_id(owner.exchange_id)?;
    let mut query = connection.prepare_cached(
        "SELECT id, requested_at_ms, started_at_ms, observed_duration_ms, reported_duration_ms
         FROM turn WHERE exchange_id = ?1 AND state IN (?2, ?3) ORDER BY id",
    )?;
    let turns = query
        .query_map(
            params![
                exchange_id,
                StateCode(Lifecycle::Requested),
                StateCode(Lifecycle::Running)
            ],
            |row| {
                Ok((
                    read_id(row, 0)?,
                    row.get::<_, i64>(1)?,
                    row.get::<_, Option<i64>>(2)?,
                    row.get::<_, Option<u64>>(3)?,
                    row.get::<_, Option<u64>>(4)?,
                ))
            },
        )?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    for (turn_id, requested_at_ms, started_at_ms, observed_duration_ms, reported_duration_ms) in
        turns
    {
        let finished_at_ms = started_at_ms.unwrap_or(requested_at_ms).saturating_add(
            observed_duration_ms
                .map(i64::try_from)
                .transpose()?
                .unwrap_or(0),
        );
        turn::record::settle(
            connection,
            TurnOwner {
                session_id: owner.session_id,
                exchange_id: owner.exchange_id,
                turn_id: &turn_id,
            },
            finished_at_ms,
            None,
            &TurnFinish {
                outcome: TurnOutcome::Interrupted,
                checkpoint_id: None,
                observed_duration_ms,
                reported_duration_ms,
                cause: Some(cause),
            },
        )?;
    }
    super::message::entity::interrupt_detached_for_exchange(
        connection,
        exchange_id,
        occurred_at_ms,
    )?;
    super::tool::entity::interrupt_detached_for_exchange(
        connection,
        exchange_id,
        occurred_at_ms,
        cause,
    )?;
    check::record::interrupt_detached_for_exchange(
        connection,
        objects,
        owner,
        cause == InterruptionCause::Stopped,
        occurred_at_ms,
    )?;
    question::retire_detached_for_exchange(connection, owner)?;
    compaction::unconfirm_detached_exchange(connection, owner)?;
    Ok(())
}

pub fn interrupt_remaining_background(
    connection: &Connection,
    session_id: &str,
    occurred_at_ms: i64,
) -> Result<()> {
    let mut query = connection.prepare_cached(
        "SELECT id FROM tool_call
         WHERE session_id = ?1 AND background = 1 AND outcome IS NULL",
    )?;
    let ids = query
        .query_map([session_id], |row| row.get(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    for id in ids {
        super::tool::entity::interrupt_detached(
            connection,
            id,
            occurred_at_ms,
            InterruptionCause::OwnerLost,
        )?;
    }
    Ok(())
}

pub fn write_detached_summary(
    connection: &Connection,
    exchange_id: i64,
    outcome: ExchangeOutcome,
) -> Result<()> {
    use super::{
        activity::{TextKind, ToolOutcome},
        exchange_summary::record::CompletedExchangeSummary,
        exchange_summary::record::EditsUnavailableReason,
    };

    let mut summary = CompletedExchangeSummary::new(exchange_id, outcome);
    summary.exchange_elapsed_ms = Some(detached_elapsed_ms(connection, exchange_id)?);
    // Owner loss also loses replay order. Distinguish known writes with no verifiable
    // patch from exchanges with no edit reports, without replaying activity.
    if has_detached_edits(connection, exchange_id)? {
        summary.edit_file_count = Some(0);
        summary.edit_added_line_count = Some(0);
        summary.edit_deleted_line_count = Some(0);
        summary.edit_comparison = Some("incomplete".into());
    }
    connection.query_row(
        "SELECT length(CAST(opening_text AS BLOB)),
            (SELECT access_label FROM turn WHERE exchange_id = ?1 ORDER BY id LIMIT 1),
            baseline_checkpoint_id IS NOT NULL AND closing_checkpoint_id IS NULL
         FROM exchange WHERE id = ?1",
        [exchange_id],
        |row| {
            summary.opening_text_end_byte = row.get(0)?;
            summary.opening_access_label = row.get(1)?;
            if row.get(2)? {
                summary.file_edits_unavailable_reason =
                    Some(EditsUnavailableReason::MissingClosingCheckpoint);
                summary.file_edits_diagnostic =
                    Some("closing workspace checkpoint is missing".into());
            }
            Ok(())
        },
    )?;
    connection.query_row(
        "SELECT sum(input_tokens), sum(cached_input_tokens), sum(output_tokens), sum(credits_used)
         FROM turn WHERE exchange_id = ?1",
        [exchange_id],
        |row| {
            summary.token_input_count = row.get(0)?;
            summary.token_cached_input_count = row.get(1)?;
            summary.token_output_count = row.get(2)?;
            summary.credits_used = row.get(3)?;
            Ok(())
        },
    )?;
    connection.query_row(
        "SELECT count(*), count(CASE WHEN outcome = ?2 THEN 1 END),
                count(CASE WHEN outcome = ?3 THEN 1 END), count(CASE WHEN outcome = ?4 THEN 1 END),
                sum(duration_ms)
         FROM tool_call WHERE exchange_id = ?1",
        params![
            exchange_id,
            StateCode(ToolOutcome::Succeeded),
            StateCode(ToolOutcome::Failed),
            StateCode(ToolOutcome::Denied)
        ],
        |row| {
            summary.tool_count = row.get(0)?;
            summary.tool_success_count = row.get(1)?;
            summary.tool_failure_count = row.get(2)?;
            summary.tool_denial_count = row.get(3)?;
            summary.tool_duration_ms = row.get(4)?;
            Ok(())
        },
    )?;
    connection
        .query_row(
            "SELECT stream_id, text_end_byte, display_at_ms FROM exchange_text
         WHERE exchange_id = ?1 AND kind = ?2 AND state = 1
         ORDER BY display_at_ms DESC, id DESC LIMIT 1",
            params![exchange_id, StateCode(TextKind::EarlierAnswer)],
            |row| {
                summary.response_stream_id = row.get(0)?;
                summary.response_text_end_byte = row.get(1)?;
                summary.response_at_ms = row.get(2)?;
                Ok(())
            },
        )
        .optional()?;

    super::exchange_summary::apply_sections(connection, &mut summary)?;
    summary.write_row(connection)
}

fn has_detached_edits(connection: &Connection, exchange_id: i64) -> Result<bool> {
    use crate::activity::ToolOutcome;
    use forge_exchange::turn::ToolKind;

    Ok(connection.query_row(
        "WITH RECURSIVE family(id, session_id) AS (
             SELECT id, session_id FROM exchange WHERE id = ?1 AND assigning_exchange_id IS NULL
             UNION
             SELECT child.id, child.session_id FROM family
             JOIN exchange AS child ON child.assigning_exchange_id = family.id
                  AND child.assigning_session_id = family.session_id
         )
         SELECT EXISTS (
             SELECT 1 FROM family
             WHERE EXISTS (SELECT 1 FROM tool_call WHERE exchange_id = family.id
                           AND kind = ?2 AND outcome = ?3)
                OR EXISTS (SELECT 1 FROM artifact_reference
                           WHERE owner_kind = 'exchange' AND owner_id = CAST(family.id AS TEXT)
                           AND role = 'host_file_change')
         )",
        params![exchange_id, StateCode(ToolKind::FileChange), StateCode(ToolOutcome::Succeeded)],
        |row| row.get(0),
    )?)
}
