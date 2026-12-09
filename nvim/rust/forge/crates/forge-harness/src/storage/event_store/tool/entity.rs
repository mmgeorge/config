//! Commit exact tool facts under the admitted turn and native item.

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use crate::{exchange::ToolOutputAppend, turn::ToolOutputText};

use super::super::{
    activity::ToolOutcome, content, state_code::StateCode, turn::InterruptionCause,
};
use super::ToolOwner;

/// Write accepted native input under its tool, extending or replacing its selected stream.
pub(super) fn write_input(
    connection: &Connection,
    owner: ToolOwner<'_>,
    prefix: &ToolOutputText,
    append: Option<&str>,
    input: &ToolOutputText,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "tool input requires a write transaction"
    );
    let address = owner.display_owner()?;
    let prefix_bytes = i64::try_from(prefix.len())?;
    let prefix_characters = i64::try_from(prefix.characters())?;
    if let Some(delta) = append {
        ensure!(
            !delta.is_empty()
                && prefix.len().checked_add(delta.len()) == Some(input.len())
                && prefix.characters().checked_add(delta.chars().count())
                    == Some(input.characters()),
            "invalid tool input append extent"
        );
    }
    let stream: String = connection
        .prepare_cached(
            "UPDATE tool_call SET input_stream_id = CASE WHEN ?4 THEN coalesce(input_stream_id, ?5) ELSE ?5 END,
               input_end_byte = ?6, input_character_end = ?7, input_digest = ?8
             WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3
               AND coalesce(input_end_byte, 0) = ?9 AND coalesce(input_character_end, 0) = ?10
               AND coalesce(input_digest, ?12) = ?11 RETURNING input_stream_id",
        )?
        .query_row(
            params![
                address.exchange_id,
                address.turn_id,
                owner.item_id,
                append.is_some(),
                uuid::Uuid::new_v4().to_string(),
                i64::try_from(input.len())?,
                i64::try_from(input.characters())?,
                input.digest(),
                prefix_bytes,
                prefix_characters,
                prefix.digest(),
                ToolOutputText::default().digest(),
            ],
            |row| row.get(0),
        )
        .optional()?
        .context("tool input disagrees with its committed prefix")?;
    if let Some(delta) = append {
        content::append_prepared(connection, &stream, prefix_bytes, prefix_characters, delta)?;
    } else if !input.is_empty() {
        content::append_prepared(connection, &stream, 0, 0, input)?;
    }
    Ok(())
}

/// Commit an accepted output chunk with its new range and digest checkpoint.
pub(super) fn append_output(
    connection: &Connection,
    exchange_id: i64,
    turn_id: i64,
    append: &ToolOutputAppend,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "tool output requires a write transaction"
    );
    ensure!(
        append.offset.checked_add(append.delta.len()) == Some(append.bytes)
            && !append.delta.is_empty(),
        "invalid tool output byte range"
    );
    let preceding_characters = append
        .characters
        .checked_sub(append.delta.chars().count())
        .context("invalid tool output character range")?;
    let preceding_bytes = i64::try_from(append.offset)?;
    let preceding_characters = i64::try_from(preceding_characters)?;
    let item_id = append.call.item_id.as_str();
    let bytes = i64::try_from(append.bytes)?;
    let characters = i64::try_from(append.characters)?;
    let stream: Option<String> = connection
        .prepare_cached(
            "UPDATE tool_call SET output_stream_id = coalesce(output_stream_id, ?4),
               output_end_byte = ?5, output_character_end = ?6, output_digest = ?7,
               output_hash_state = ?8
             WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3
               AND coalesce(output_end_byte, 0) = ?9 AND coalesce(output_character_end, 0) = ?10
               AND coalesce(output_digest, ?12) = ?11
             RETURNING output_stream_id",
        )?
        .query_row(
            params![
                exchange_id,
                turn_id,
                item_id,
                uuid::Uuid::new_v4().to_string(),
                bytes,
                characters,
                append.digest,
                append.hash_state,
                preceding_bytes,
                preceding_characters,
                append.preceding_digest,
                ToolOutputText::default().digest(),
            ],
            |row| row.get(0),
        )
        .optional()?;
    if let Some(stream) = stream {
        return content::append_prepared(
            connection,
            &stream,
            preceding_bytes,
            preceding_characters,
            &append.delta,
        );
    }

    // An acknowledged retry can match the retained extent without opening the stream.
    let replay = connection.execute(
        "UPDATE tool_call SET output_end_byte = output_end_byte
         WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3
           AND output_end_byte = ?4 AND output_character_end = ?5 AND output_digest = ?6
           AND output_hash_state = ?7",
        params![
            exchange_id,
            turn_id,
            item_id,
            bytes,
            characters,
            append.digest,
            append.hash_state,
        ],
    )?;
    ensure!(
        replay == 1,
        "tool append disagrees with its committed prefix"
    );
    Ok(())
}

/// Replace a tool's live output stream at the byte frontier accepted by its owner.
pub(super) fn replace_output(
    connection: &Connection,
    owner: ToolOwner<'_>,
    preceding_bytes: usize,
    preceding_digest: &str,
    output: &ToolOutputText,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "tool output replacement requires a write transaction"
    );
    let address = owner.display_owner()?;
    let stream = uuid::Uuid::new_v4().to_string();
    let changed = connection.execute(
        "UPDATE tool_call SET output_stream_id = ?4, output_end_byte = ?5,
           output_character_end = ?6, output_digest = ?7, output_hash_state = ?8
         WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3
           AND coalesce(output_end_byte, 0) = ?9 AND coalesce(output_digest, ?11) = ?10
           AND (output_stream_id IS NULL OR output_digest <> ?7 OR output_end_byte <> ?5)",
        params![
            address.exchange_id,
            address.turn_id,
            owner.item_id,
            stream,
            i64::try_from(output.len())?,
            i64::try_from(output.characters())?,
            output.digest(),
            output.hash_state(),
            i64::try_from(preceding_bytes)?,
            preceding_digest,
            ToolOutputText::default().digest(),
        ],
    )?;
    if changed == 0 {
        let replay = connection.execute(
            "UPDATE tool_call SET output_end_byte = output_end_byte
             WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3
               AND output_end_byte = ?4 AND output_digest = ?5",
            params![
                address.exchange_id,
                address.turn_id,
                owner.item_id,
                i64::try_from(output.len())?,
                output.digest()
            ],
        )?;
        ensure!(
            replay == 1,
            "tool replacement disagrees with its committed prefix"
        );
        return Ok(());
    }

    if !output.is_empty() {
        content::append_prepared(connection, &stream, 0, 0, output)?;
    }
    Ok(())
}

/// Interrupt one unresolved tool while preserving its stored timing and output range.
pub(in crate::storage::event_store) fn interrupt_detached(
    connection: &Connection,
    tool_call_id: i64,
    occurred_at_ms: i64,
    cause: InterruptionCause,
) -> Result<()> {
    settle_detached(
        connection,
        "id",
        tool_call_id,
        occurred_at_ms,
        Some(cause),
        false,
    )
}

/// Interrupt unresolved tools belonging to an exchange whose owner exited.
pub(in crate::storage::event_store) fn interrupt_detached_for_exchange(
    connection: &Connection,
    exchange_id: i64,
    occurred_at_ms: i64,
    cause: InterruptionCause,
) -> Result<()> {
    settle_unfinished_for_exchange(connection, exchange_id, occurred_at_ms, Some(cause))
}

/// Interrupt still-open tool rows in the exchange being closed by its owner.
pub(in crate::storage::event_store) fn settle_unfinished_for_exchange(
    connection: &Connection,
    exchange_id: i64,
    occurred_at_ms: i64,
    cause: Option<InterruptionCause>,
) -> Result<()> {
    settle_detached(
        connection,
        "exchange_id",
        exchange_id,
        occurred_at_ms,
        cause,
        false,
    )
}

/// Interrupt foreground rows while their owner remains available for background callbacks.
pub(in crate::storage::event_store) fn settle_unfinished_foreground(
    connection: &Connection,
    exchange_id: i64,
    occurred_at_ms: i64,
    cause: Option<InterruptionCause>,
) -> Result<()> {
    settle_detached(
        connection,
        "exchange_id",
        exchange_id,
        occurred_at_ms,
        cause,
        true,
    )
}

fn settle_detached(
    connection: &Connection,
    owner_column: &str,
    owner_id: i64,
    occurred_at_ms: i64,
    cause: Option<InterruptionCause>,
    foreground_only: bool,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "tool settlement requires a write transaction"
    );
    connection
        .prepare_cached(&format!(
            "UPDATE tool_call SET outcome = ?2, interruption_cause = ?3,
               completed_at_ms = max(coalesce(started_at_ms, ?4), ?4), native_outcome_json = ?5,
               completion_output_stream_id = coalesce(completion_output_stream_id, output_stream_id),
               completion_output_end_byte = coalesce(completion_output_end_byte, output_end_byte)
             WHERE {owner_column} = ?1 AND outcome IS NULL AND (NOT ?6 OR background = 0)"
        ))?
        .execute(params![
            owner_id,
            StateCode(ToolOutcome::Interrupted),
            cause.map(interruption_cause),
            occurred_at_ms,
            crate::codec::to_string(&forge_provider_api::ToolOutcome::Interrupted)?,
            foreground_only,
        ])?;
    Ok(())
}

/// Get the durable encoding of the tool interruption cause.
pub(super) fn interruption_cause(cause: InterruptionCause) -> &'static str {
    match cause {
        InterruptionCause::OwnerLost => "owner_lost",
        InterruptionCause::Stopped => "stopped",
    }
}
