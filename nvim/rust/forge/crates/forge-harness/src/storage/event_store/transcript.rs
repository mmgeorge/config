use crate::error::Result;
use forge_harness_storage::transcript::{self, Role};
use rusqlite::Connection;
impl crate::storage::SqliteStore {
    /// Read opening prompts and selected responses from this session's saved summaries.
    pub(crate) fn indexed_session_name_lines(&self, session_id: &str) -> Result<Vec<String>> {
        self.read_snapshot(|| session_name_lines(&self.connection, session_id))
    }

    /// Read opening prompts and committed responses from this session's visible exchanges.
    pub(crate) fn indexed_recap_lines(&self, session_id: &str) -> Result<Vec<String>> {
        self.read_snapshot(|| recap_lines(&self.connection, session_id))
    }
}

fn session_name_lines(connection: &Connection, session_id: &str) -> Result<Vec<String>> {
    let mut lines = Vec::new();
    transcript::session_name_lines(connection, session_id, |role, bytes| {
        append_text(&mut lines, role, bytes).map_err(forge_harness_storage::StorageError::from)
    })?;
    Ok(lines)
}

fn recap_lines(connection: &Connection, session_id: &str) -> Result<Vec<String>> {
    let mut lines = Vec::new();
    transcript::recap_lines(connection, session_id, |role, bytes| {
        append_text(&mut lines, role, bytes).map_err(forge_harness_storage::StorageError::from)
    })?;
    Ok(lines)
}

fn append_text(lines: &mut Vec<String>, role: Role, bytes: Option<Vec<u8>>) -> Result<()> {
    if let Some(bytes) = bytes {
        let text = String::from_utf8(bytes)?;
        let role = match role {
            Role::User => "User",
            Role::Assistant => "Assistant",
        };
        if !text.trim().is_empty() {
            lines.push(format!("{role}: {text}"));
        }
    }
    Ok(())
}
