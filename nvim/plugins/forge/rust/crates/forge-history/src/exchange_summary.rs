//! Read and update settled exchange measurements inside the owner's snapshot.
use crate::Result;
use crate::identity::row_id;
use rusqlite::{Connection, OptionalExtension, params};

pub mod record;
const TERMINAL: &str = "owner.closed_at_ms IS NOT NULL AND owner.state IN (3, 4, 5, 7)";

/// Test if the addressed session owns a terminal summary.
pub fn has_exchange_summary(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
) -> Result<bool> {
    let sql = format!(
            "SELECT EXISTS (
                SELECT 1 FROM exchange AS owner JOIN exchange_summary AS saved ON saved.exchange_id = owner.id
                WHERE owner.session_id = ?1 AND owner.id = ?2 AND {TERMINAL}
            )",
        );
    let mut statement = connection.prepare_cached(&sql)?;
    Ok(statement.query_row(params![session_id, row_id(exchange_id)?], |row| row.get(0))?)
}

/// Read the persisted section flags from the records that own the detail.
pub fn apply_sections(
    connection: &Connection,
    summary: &mut record::CompletedExchangeSummary,
) -> Result<()> {
    summary.thinking_has_detail = has_thought_detail(
        connection,
        summary.exchange_id,
        summary.response_stream_id.as_deref(),
    )?;

    Ok(())
}

/// Determine whether the exchange has a saved Thought body.
pub fn has_thought_detail(
    connection: &Connection,
    exchange_id: i64,
    selected_response: Option<&str>,
) -> Result<bool> {
    Ok(connection.query_row(
        "WITH root_turns AS (SELECT id FROM turn WHERE exchange_id = ?1 AND agent_id IS NULL)
         SELECT EXISTS(SELECT 1 FROM tool_call WHERE exchange_id = ?1 AND turn_id IN root_turns)
              OR EXISTS(SELECT 1 FROM skill_read WHERE exchange_id = ?1 AND turn_id IN root_turns)
              OR EXISTS(SELECT 1 FROM instruction_read WHERE exchange_id = ?1 AND turn_id IN root_turns)
              OR EXISTS(SELECT 1 FROM exchange_text WHERE exchange_id = ?1 AND kind IS NOT NULL
                        AND turn_id IN root_turns AND text_end_byte > 0 AND stream_id IS NOT ?2)
              OR EXISTS(SELECT 1 FROM steer WHERE exchange_id = ?1 AND turn_id IN root_turns)
              OR EXISTS(SELECT 1 FROM compaction WHERE exchange_id = ?1 AND visible = 1 AND state <> 0
                        AND (turn_id IS NULL OR turn_id IN root_turns))",
        params![exchange_id, selected_response],
        |row| row.get(0),
    )?)
}

/// Load the settled measurements at an exact session and exchange identity.
pub fn saved(
    connection: &Connection,
    session_id: &str,
    id: i64,
) -> Result<Option<record::CompletedExchangeSummary>> {
    let saved = connection
        .query_row(
            "SELECT saved.*, owner.state AS exchange_outcome,
                owner.baseline_checkpoint_id AS file_checkpoint_before_id,
                owner.closing_checkpoint_id AS file_checkpoint_after_id
         FROM exchange_summary AS saved
             JOIN exchange AS owner ON owner.id = saved.exchange_id
             WHERE owner.session_id = ?1 AND owner.id = ?2 AND owner.closed_at_ms IS NOT NULL
               AND owner.state IN (3, 4, 5, 7)",
            params![session_id, id],
            record::CompletedExchangeSummary::read,
        )
        .optional()?;

    Ok(saved)
}
