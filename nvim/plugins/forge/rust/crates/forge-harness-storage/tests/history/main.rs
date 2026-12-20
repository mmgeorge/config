mod compaction;
mod entities;
mod fork;
mod messages;
mod notices;
mod pending;
mod preferences;
mod prompts;
mod provenance;
mod schema;
mod snapshots;
mod transcript;

use forge_harness_storage::Result;
use rusqlite::{
    Connection,
    hooks::{AuthAction, AuthContext, Authorization},
};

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

/// Fail a write if it tries to rediscover state that its owner already holds.
fn deny_selects(connection: &Connection) -> Result<()> {
    connection.authorizer(Some(|request: AuthContext<'_>| match request.action {
        AuthAction::Select => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
    Ok(())
}

fn allow_reads(connection: &Connection) -> Result<()> {
    connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    Ok(())
}

/// A saved projection must use its entity rows even when event history is unavailable.
fn deny_event_reads(connection: &Connection) -> Result<()> {
    connection.authorizer(Some(|request: AuthContext<'_>| match request.action {
        AuthAction::Read {
            table_name: "session_event",
            ..
        } => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
    Ok(())
}
