mod compaction;
mod entities;
mod fork;
mod messages;
mod notices;
mod pending;
mod preferences;
mod prompts;
mod schema;
mod snapshots;
mod transcript;

use anyhow::Result;
use rusqlite::Connection;

/// Create a disposable history store with the same foreign keys as a writable owner.
fn database(sessions: &[&str]) -> Result<Connection> {
    let connection = forge_harness_storage::database::in_memory()?;
    for session in sessions {
        connection.execute(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES (?1, '.', ?1, 0, 'codex', '{}', 0, 0, 0)",
            [session],
        )?;
    }
    Ok(connection)
}
