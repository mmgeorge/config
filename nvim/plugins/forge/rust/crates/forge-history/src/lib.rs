//! Versioned Harness history, state leases and persistent preferences.

pub mod activity;
pub mod artifact;
pub mod check;
pub mod checkpoint;
pub mod compaction;
pub mod config_file;
pub mod content;
pub mod context_growth;
pub mod database;
pub mod error;
pub mod exchange;
pub mod exchange_summary;
pub(crate) mod file_paths;
pub mod fork;
pub mod fork_history;
pub mod fork_lineage;
pub mod history_file;
pub mod identity;
pub mod inspection;
pub mod layout;
pub mod message;
pub mod model_jumplist;
pub mod model_pin;
pub mod notice;
pub mod objects;
pub mod performance;
pub mod plan;
pub mod preferences;
pub mod prompt;
pub mod question;
pub mod reader;
pub mod retention;
pub mod schema;
pub mod session;
pub mod state;
pub mod state_code;
pub mod steering;
pub mod task;
pub mod terminal;
pub mod thread;
pub mod timeline;
pub mod tool;
pub mod transcript;
pub mod turn;
pub mod usage;

pub use error::{Context, Result, StorageError};

/// Recognize database and storage failures even when a higher-level error wraps
/// the cause.
pub fn is_storage_error(cause: &(dyn std::error::Error + 'static)) -> bool {
  cause.is::<rusqlite::Error>()
    || cause.is::<StorageError>()
    || cause.is::<database::DatabaseError>()
}

#[cfg(test)]
mod tests {
  use {crate::Result, rusqlite::Connection};

  /// Isolate SQLite codec checks and schema fixtures from the history writer.
  pub(super) fn empty_database() -> Result<Connection> {
    #[expect(
      clippy::disallowed_methods,
      reason = "the fixture owns an in-memory database with no shared history or writer"
    )]
    let connection = Connection::open_in_memory()?;
    Ok(connection)
  }

  /// Create independent history with the production schema and foreign keys.
  pub(super) fn history_database() -> Result<Connection> {
    let mut connection = empty_database()?;
    connection.pragma_update(None, "foreign_keys", "ON")?;
    crate::schema::initialize(&mut connection)?;
    Ok(connection)
  }

  pub(super) fn seed_session(connection: &Connection, id: &str) -> Result<()> {
    connection.execute(
      "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES (?1, 'D:/work', ?1, 0, 'codex', '{}', 0, 0, 0)",
      [id],
    )?;
    Ok(())
  }
}
