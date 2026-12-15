use crate::error::{Result, ensure};
use forge_harness_storage::transcript::{self, Role};
use rusqlite::Connection;

impl crate::storage::SqliteStore {
    /// Format the full visible conversation for naming. Fail if it has no usable text.
    pub(crate) fn session_name_outline(&self, session_id: &str) -> Result<String> {
        self.read_snapshot(|| {
            let mut lines = Vec::new();
            transcript::session_name_lines(&self.connection, session_id, |role, text| {
                append_text(&mut lines, role, text);
            })?;
            ensure!(!lines.is_empty(), "There is no conversation to name yet");
            Ok(lines.join("\n\n"))
        })
    }

    /// Name a new session from its opening alone, even if a reply has already arrived.
    pub(crate) fn opening_name_outline(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<String> {
        let prompt = transcript::opening_prompt(&self.connection, session_id, exchange_id)?;
        Ok(opening_outline(&prompt))
    }

    /// Read opening prompts and committed responses from this session's visible exchanges.
    pub(crate) fn indexed_recap_lines(&self, session_id: &str) -> Result<Vec<String>> {
        self.read_snapshot(|| recap_lines(&self.connection, session_id))
    }
}

fn recap_lines(connection: &Connection, session_id: &str) -> Result<Vec<String>> {
    let mut lines = Vec::new();
    transcript::recap_lines(connection, session_id, |role, bytes| {
        if let Some(bytes) = bytes {
            append_text(&mut lines, role, &String::from_utf8(bytes)?);
        }
        Ok(())
    })?;
    Ok(lines)
}

/// Label nonempty messages consistently for both generated names and recaps.
fn append_text(lines: &mut Vec<String>, role: Role, text: &str) {
    if !text.trim().is_empty() {
        lines.push(match role {
            Role::User => opening_outline(text),
            Role::Assistant => format!("Assistant: {text}"),
        });
    }
}

/// Label a user prompt in the same format for initial and later requests.
fn opening_outline(prompt: &str) -> String {
    format!("User: {prompt}")
}
