mod compaction;
mod entities;
mod fork;
mod messages;
mod notices;
mod pending;
mod preferences;
mod prompts;
mod schema;
mod transcript;

use anyhow::Result;
use rusqlite::Connection;

/// Create a disposable history store with the same foreign keys as a writable owner.
#[expect(
    clippy::disallowed_methods,
    reason = "each case owns an isolated in-memory history"
)]
fn database(sessions: &[&str]) -> Result<Connection> {
    let mut connection = Connection::open_in_memory()?;
    connection.pragma_update(None, "foreign_keys", true)?;
    forge_harness_storage::schema::initialize_current(&mut connection)?;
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
