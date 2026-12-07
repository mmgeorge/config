use anyhow::{Context, Result, ensure};
use forge_provider_api::CheckpointId;
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize, de::DeserializeOwned};

use crate::session::{ContextUsage, HarnessSession};

use super::super::turn::TurnFinish;
use super::SessionObservations;

#[derive(Deserialize, Serialize)]
struct ResumeCheckpoint {
    checkpoint_id: Option<CheckpointId>,
}

#[derive(Deserialize, Serialize)]
struct AutoCompactionAttempt {
    turn_id: Option<String>,
}

/// Load the latest observations owned by this session in the caller's snapshot.
pub(in crate::storage::event_store) fn load(
    connection: &Connection,
    id: &str,
    lease_owner: Option<String>,
) -> Result<SessionObservations> {
    Ok(SessionObservations {
        lease_owner,
        provider_checkpoint_id: checkpoint(connection, id)?.map(String::from),
        context_usage: context(connection, id)?,
        last_compaction_turn: last_compaction_turn(connection, id)?,
    })
}

/// Persist changed context and compaction observations after owner-authorized updates.
///
/// A missing observation clears the previous value. Turn finishes and explicit checkpoint
/// overrides own the resume checkpoint independently of this update.
pub(in crate::storage::event_store) fn retain(
    connection: &Connection,
    session: &HarnessSession,
) -> Result<()> {
    let id = &session.id;
    if context(connection, id)? != session.context_usage {
        append(
            connection,
            id,
            "session_context_usage",
            session.updated_at_ms,
            &session.context_usage,
        )?;
    }
    if last_compaction_turn(connection, id)? != session.last_compaction_turn {
        append(
            connection,
            id,
            "session_auto_compaction",
            session.updated_at_ms,
            &AutoCompactionAttempt {
                turn_id: session.last_compaction_turn.clone(),
            },
        )?;
    }
    Ok(())
}

/// Record an explicit resume change, such as rollback, in its committing transaction.
pub(in crate::storage) fn set_checkpoint(
    connection: &Connection,
    id: &str,
    checkpoint_id: Option<CheckpointId>,
    now_ms: i64,
) -> Result<()> {
    if checkpoint(connection, id)? != checkpoint_id {
        append(
            connection,
            id,
            "session_resume_checkpoint",
            now_ms,
            &ResumeCheckpoint { checkpoint_id },
        )?;
    }
    Ok(())
}

fn checkpoint(connection: &Connection, id: &str) -> Result<Option<CheckpointId>> {
    let latest: Option<(String, String)> = connection.query_row(
        "SELECT kind, details FROM session_event AS boundary WHERE session_id = ?1
           AND kind IN ('turn_finished', 'session_resume_checkpoint')
           AND NOT EXISTS (
               SELECT 1 FROM session_event AS retraction
               WHERE retraction.exchange_id = boundary.exchange_id AND retraction.kind = 'exchange_retracted'
           )
         ORDER BY event_id DESC LIMIT 1",
        [id],
        |row| Ok((row.get(0)?, row.get(1)?)),
    ).optional()?;
    match latest {
        Some((kind, details)) if kind == "turn_finished" => {
            Ok(serde_json::from_str::<TurnFinish>(&details)
                .context("decode session turn finish")?
                .checkpoint_id)
        }
        Some((_, details)) => Ok(serde_json::from_str::<ResumeCheckpoint>(&details)
            .context("decode explicit resume checkpoint")?
            .checkpoint_id),
        None => Ok(None),
    }
}

fn context(connection: &Connection, id: &str) -> Result<Option<ContextUsage>> {
    Ok(latest::<Option<ContextUsage>>(connection, id, "session_context_usage")?.flatten())
}

fn last_compaction_turn(connection: &Connection, id: &str) -> Result<Option<String>> {
    Ok(
        latest::<AutoCompactionAttempt>(connection, id, "session_auto_compaction")?
            .and_then(|attempt| attempt.turn_id),
    )
}

fn latest<T: DeserializeOwned>(connection: &Connection, id: &str, kind: &str) -> Result<Option<T>> {
    let details: Option<String> = connection
        .query_row(
            "SELECT details FROM session_event WHERE session_id = ?1 AND kind = ?2
           AND kind IN ('session_context_usage', 'session_auto_compaction')
         ORDER BY event_id DESC LIMIT 1",
            params![id, kind],
            |row| row.get(0),
        )
        .optional()?;
    details
        .map(|details| serde_json::from_str(&details).context("decode session observation"))
        .transpose()
}

fn append(
    connection: &Connection,
    id: &str,
    kind: &str,
    now_ms: i64,
    details: &impl Serialize,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "session observations require a transaction"
    );
    let updated = connection.execute(
        "INSERT INTO session_event (session_id, kind, occurred_at_ms, details)
         SELECT id, ?2, ?3, ?4 FROM session WHERE id = ?1 AND deleted = 0",
        params![id, kind, now_ms, serde_json::to_string(details)?],
    )?;
    ensure!(updated == 1, "session {id} is unavailable");
    Ok(())
}
