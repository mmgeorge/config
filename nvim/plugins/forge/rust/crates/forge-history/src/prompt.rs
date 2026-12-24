use std::path::{Path, PathBuf};

use forge_exchange::input::{InputAttachment, PromptDraft};

use crate::ensure;
use crate::{Context, Result};
use rusqlite::{Connection, OptionalExtension, params};

pub use forge_exchange::input::PromptId;

/// Save the original prompt and attachments in the caller's transaction.
pub fn insert(
    transaction: &Connection,
    session_id: &str,
    workspace: &Path,
    draft: &PromptDraft,
) -> Result<PromptId> {
    ensure!(
        !transaction.is_autocommit(),
        "prompt writes require a transaction"
    );
    let paths = draft
        .attachments
        .iter()
        .map(|path| InputAttachment::select(workspace, path))
        .collect::<Result<Vec<_>, _>>()?;
    let id = PromptId::new(transaction.query_row(
        "INSERT INTO prompt (session_id, recall_eligible) VALUES (?1, 1) RETURNING id",
        [session_id],
        |row| row.get(0),
    )?)?;
    let stream = stream_id(id);
    transaction.execute(
        "UPDATE prompt SET authored_stream_id = ?2, authored_text_end_byte = ?3, authored_text = ?4 WHERE id = ?1",
        params![id.get(), stream, i64::try_from(draft.text.len())?, draft.text],
    )?;
    let mut statement = transaction
        .prepare_cached("INSERT INTO attachment (prompt_id, ordinal, path) VALUES (?1, ?2, ?3)")?;
    for (ordinal, selection) in paths.into_iter().enumerate() {
        let path = selection.path();
        statement.execute(params![
            id.get(),
            i64::try_from(ordinal)?,
            path.to_str()
                .context("attachment path is not valid UTF-8")?
        ])?;
    }
    Ok(id)
}

/// Get the most recent prompt in the session, including queued and retried inputs.
pub fn latest_prompt_id(connection: &Connection, session_id: &str) -> Result<Option<PromptId>> {
    let id: Option<i64> = connection.query_row(
        "SELECT MAX(id) FROM prompt WHERE session_id = ?1",
        [session_id],
        |row| row.get(0),
    )?;
    id.map(PromptId::new).transpose().map_err(Into::into)
}

/// Get the prompt that opened the exchange, if any.
pub fn opening_prompt_id(connection: &Connection, exchange_id: &str) -> Result<Option<PromptId>> {
    let id: Option<i64> = connection.query_row(
        "SELECT opening_prompt_id FROM exchange WHERE id = ?1",
        [crate::identity::row_id(exchange_id)?],
        |row| row.get(0),
    )?;
    id.map(PromptId::new).transpose().map_err(Into::into)
}

/// Look up the next retained user submission before the exclusive cursor.
pub fn recall(
    snapshot: &Connection,
    before: Option<i64>,
) -> Result<Option<(PromptId, PromptDraft)>> {
    let id: Option<i64> = if let Some(before) = before {
        snapshot.query_row(
            "SELECT id FROM prompt WHERE recall_eligible = 1 AND id < ?1 ORDER BY id DESC LIMIT 1",
            [before],
            |row| row.get(0),
        ).optional()?
    } else {
        snapshot
            .query_row(
                "SELECT id FROM prompt WHERE recall_eligible = 1 ORDER BY id DESC LIMIT 1",
                [],
                |row| row.get(0),
            )
            .optional()?
    };
    id.map(|id| {
        let id = PromptId::new(id)?;
        Ok((id, read_draft(snapshot, id)?))
    })
    .transpose()
}

fn read_draft(snapshot: &Connection, id: PromptId) -> Result<PromptDraft> {
    let text = snapshot.query_row(
        "SELECT authored_text FROM prompt WHERE id = ?1",
        [id.get()],
        |row| row.get(0),
    )?;
    let mut statement = snapshot
        .prepare_cached("SELECT path FROM attachment WHERE prompt_id = ?1 ORDER BY ordinal")?;
    let attachments = statement
        .query_map([id.get()], |row| row.get::<_, String>(0))?
        .map(|row| {
            Ok(PathBuf::from(InputAttachment::try_from(PathBuf::from(
                row?,
            ))?))
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(PromptDraft { text, attachments })
}

fn stream_id(id: PromptId) -> String {
    format!("prompt:{}", id.get())
}
