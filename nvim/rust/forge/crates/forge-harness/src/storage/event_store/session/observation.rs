use anyhow::{Context, Result, ensure};
use forge_provider_api::CheckpointId;
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use super::super::admission::{read_optional_id, row_id};
use super::SessionObservations;

#[derive(Deserialize, Serialize)]
struct ResumeOverride {
    checkpoint: Option<CheckpointId>,
    through_turn_id: i64,
}

/// Load the saved resume point and compaction guard within the caller's snapshot.
pub(in crate::storage::event_store) fn load(
    connection: &Connection,
    id: &str,
    lease_owner: Option<String>,
) -> Result<SessionObservations> {
    let (resume, last_compaction_turn) = connection.query_row(
        "SELECT provider_resume_json, auto_compaction_attempt_turn_id
         FROM session WHERE id = ?1 AND deleted = 0",
        [id],
        |row| Ok((row.get::<_, Option<String>>(0)?, read_optional_id(row, 1)?)),
    )?;
    let resume: Option<ResumeOverride> = resume
        .as_deref()
        .map(serde_json::from_str)
        .transpose()
        .context("decode explicit session resume override")?;
    let through_turn_id = resume.as_ref().map_or(0, |saved| saved.through_turn_id);
    let later: Option<Option<String>> = connection
        .query_row(
            "SELECT turn.provider_boundary_id FROM exchange JOIN turn ON turn.exchange_id = exchange.id
             WHERE exchange.session_id = ?1 AND exchange.history_disposition = 0
               AND exchange.retracted_at_ms IS NULL AND turn.finished_at_ms IS NOT NULL
               AND turn.id > ?2
             ORDER BY turn.id DESC LIMIT 1",
            params![id, through_turn_id],
            |row| row.get(0),
        )
        .optional()?;
    let provider_checkpoint_id =
        later.unwrap_or_else(|| resume.and_then(|saved| saved.checkpoint.map(String::from)));
    Ok(SessionObservations {
        lease_owner,
        provider_checkpoint_id,
        last_compaction_turn,
    })
}

/// Record an explicit native resume point through the current admitted turn frontier.
pub(in crate::storage) fn set_checkpoint(
    connection: &Connection,
    id: &str,
    checkpoint: Option<CheckpointId>,
    now_ms: i64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "resume override requires a transaction"
    );
    let through_turn_id = connection.query_row(
        "SELECT coalesce(max(turn.id), 0) FROM exchange JOIN turn ON turn.exchange_id = exchange.id
         WHERE exchange.session_id = ?1",
        [id],
        |row| row.get(0),
    )?;
    let payload = serde_json::to_string(&ResumeOverride {
        checkpoint,
        through_turn_id,
    })?;
    let changed = connection.execute(
        "UPDATE session SET provider_resume_json = ?2, updated_at_ms = max(updated_at_ms, ?3)
         WHERE id = ?1 AND deleted = 0",
        params![id, payload, now_ms],
    )?;
    ensure!(changed == 1, "session {id} is unavailable");
    Ok(())
}

/// Save or clear the durable once-per-turn automatic compaction guard.
pub(in crate::storage) fn set_compaction_attempt(
    connection: &Connection,
    id: &str,
    turn_id: Option<&str>,
) -> Result<()> {
    let changed = connection.execute(
        "UPDATE session SET auto_compaction_attempt_turn_id = ?2 WHERE id = ?1 AND deleted = 0",
        params![id, turn_id.map(row_id).transpose()?],
    )?;
    ensure!(changed == 1, "session {id} is unavailable");
    Ok(())
}
