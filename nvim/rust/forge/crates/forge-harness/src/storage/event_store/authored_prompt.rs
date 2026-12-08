use std::path::{Path, PathBuf};

use crate::attachment::{InputAttachment, PromptDraft};
use crate::provider::SessionId;
use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};

use super::content;

/// Give an immutable prompt its SQLite identity and global recall order.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) struct PromptId(i64);

impl PromptId {
    /// Validate a stored or addressed prompt ID.
    pub(crate) fn new(value: i64) -> Result<Self> {
        ensure!(value > 0, "prompt ID must be positive");
        Ok(Self(value))
    }

    /// Get the integer used by history references and the recall cursor.
    pub(crate) fn get(self) -> i64 {
        self.0
    }
}

/// Distinguish direct submissions from internal immutable display copies.
#[derive(Clone, Copy)]
pub(crate) enum RecallEligibility {
    Submitted,
    DisplayCopy,
}

/// Save immutable authored text and paths inside the owner's admission transaction.
pub(crate) fn insert(
    transaction: &Connection,
    session_id: &SessionId,
    workspace: &Path,
    draft: &PromptDraft,
    recall: RecallEligibility,
) -> Result<PromptId> {
    ensure!(
        !transaction.is_autocommit(),
        "authored prompt writes require a transaction"
    );
    let paths = draft
        .attachments
        .iter()
        .map(|path| InputAttachment::select(workspace, path))
        .collect::<Result<Vec<_>>>()?;
    let eligible = matches!(recall, RecallEligibility::Submitted);
    let id = PromptId(transaction.query_row(
        "INSERT INTO prompt (session_id, recall_eligible) VALUES (?1, ?2) RETURNING id",
        params![session_id.as_str(), eligible],
        |row| row.get(0),
    )?);
    if !draft.text.is_empty() {
        content::append(transaction, &stream_id(id), 0, &draft.text)?;
    }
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

/// Look up the next retained user submission before the exclusive cursor.
pub(super) fn recall(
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

/// Load retained text and paths without opening the referenced source files.
pub(super) fn load(
    snapshot: &Connection,
    session_id: &SessionId,
    id: PromptId,
) -> Result<Option<PromptDraft>> {
    let exists: bool = snapshot.query_row(
        "SELECT EXISTS(SELECT 1 FROM prompt WHERE session_id = ?1 AND id = ?2)",
        params![session_id.as_str(), id.get()],
        |row| row.get(0),
    )?;
    exists.then(|| read_draft(snapshot, id)).transpose()
}

fn read_draft(snapshot: &Connection, id: PromptId) -> Result<PromptDraft> {
    let text = content::read_characters(snapshot, &stream_id(id), 0, usize::MAX)?.content;
    let mut statement = snapshot
        .prepare_cached("SELECT path FROM attachment WHERE prompt_id = ?1 ORDER BY ordinal")?;
    let attachments = statement
        .query_map([id.get()], |row| row.get::<_, String>(0))?
        .map(|row| InputAttachment::try_from(PathBuf::from(row?)).map(PathBuf::from))
        .collect::<Result<Vec<_>>>()?;
    Ok(PromptDraft { text, attachments })
}

fn stream_id(id: PromptId) -> String {
    format!("prompt:{}", id.get())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn recalls_missing_paths_in_submission_order_without_artifacts() -> Result<()> {
        let workspace = tempfile::tempdir()?;
        let mut connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", true)?;
        connection.execute_batch(include_str!("schema_v109.sql"))?;
        let session_id = SessionId::from("session");
        let transaction = connection.transaction()?;
        transaction.execute(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted,
                                   created_at_ms, updated_at_ms)
             VALUES (?1, ?2, '', 0, 'mock', '{}', 0, 0, 0)",
            params![session_id.as_str(), workspace.path().to_str()],
        )?;
        let present = workspace.path().join("present.txt");
        std::fs::write(&present, "text")?;
        let draft = PromptDraft {
            text: "Review these files".to_owned(),
            attachments: vec![PathBuf::from("missing.txt"), present.clone()],
        };
        let first = insert(
            &transaction,
            &session_id,
            workspace.path(),
            &draft,
            RecallEligibility::Submitted,
        )?;
        let hidden = insert(
            &transaction,
            &session_id,
            workspace.path(),
            &draft,
            RecallEligibility::DisplayCopy,
        )?;
        let latest = insert(
            &transaction,
            &session_id,
            workspace.path(),
            &draft,
            RecallEligibility::Submitted,
        )?;
        transaction.commit()?;

        let expected = PromptDraft {
            text: draft.text,
            attachments: vec![workspace.path().join("missing.txt"), present.clone()],
        };
        assert_eq!(recall(&connection, None)?, Some((latest, expected.clone())));
        assert_eq!(
            recall(&connection, Some(latest.get()))?,
            Some((first, expected.clone()))
        );
        assert_eq!(recall(&connection, Some(first.get()))?, None);
        assert_eq!(load(&connection, &session_id, hidden)?, Some(expected));
        let artifact_count: i64 =
            connection.query_row("SELECT count(*) FROM artifact", [], |row| row.get(0))?;
        assert_eq!(artifact_count, 0);
        connection.execute("DELETE FROM prompt WHERE id = ?1", [first.get()])?;
        let remaining_paths: i64 = connection.query_row(
            "SELECT count(*) FROM attachment WHERE prompt_id = ?1",
            [first.get()],
            |row| row.get(0),
        )?;
        assert_eq!(remaining_paths, 0);
        assert!(present.is_file());
        Ok(())
    }

    #[test]
    fn recall_walks_past_one_hundred_submissions_across_sessions() -> Result<()> {
        let workspace = tempfile::tempdir()?;
        let mut connection = Connection::open_in_memory()?;
        connection.execute_batch(include_str!("schema_v109.sql"))?;
        let transaction = connection.transaction()?;
        let first = SessionId::from("first");
        let other = SessionId::from("other");
        for session_id in [&first, &other] {
            transaction.execute(
                "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted,
                                       created_at_ms, updated_at_ms)
                 VALUES (?1, ?2, '', 0, 'mock', '{}', 0, 0, 0)",
                params![session_id.as_str(), workspace.path().to_str()],
            )?;
        }
        let submission_count = 103;
        for number in 0..submission_count {
            let session_id = if number % 2 == 0 { &first } else { &other };
            insert(
                &transaction,
                session_id,
                workspace.path(),
                &PromptDraft {
                    text: number.to_string(),
                    attachments: Vec::new(),
                },
                RecallEligibility::Submitted,
            )?;
        }
        transaction.commit()?;

        let mut cursor = None;
        for number in (0..submission_count).rev() {
            let (id, remembered) = recall(&connection, cursor)?.context("missing history entry")?;
            assert_eq!(remembered.text, number.to_string());
            cursor = Some(id.get());
        }
        assert_eq!(recall(&connection, cursor)?, None);
        Ok(())
    }
}
