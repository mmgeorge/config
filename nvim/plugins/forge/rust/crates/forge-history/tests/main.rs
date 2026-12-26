mod checks;
mod compaction;
mod exchanges;
mod fork;
mod messages;
mod notices;
mod pending;
mod preferences;
mod prompts;
mod provenance;
mod receipts;
mod schema;
mod snapshots;
mod steering;
mod tools;
mod transcript;
mod turns;
mod usage;

use forge_history::{Result, turn::TurnKey};
use forge_provider_api::{InvocationScope, TurnAddress, TurnId};
use forge_thread_identity::ThreadIdentity;
use rusqlite::{
    Connection,
    hooks::{AuthAction, AuthContext, Authorization},
};

/// Create a disposable history store with the production foreign keys.
fn database(sessions: &[&str]) -> Result<Connection> {
    #[expect(
        clippy::disallowed_methods,
        reason = "the fixture owns an in-memory database with no shared history or writer"
    )]
    let mut connection = Connection::open_in_memory()?;
    connection.pragma_update(None, "foreign_keys", "ON")?;
    forge_history::schema::initialize_current(&mut connection)?;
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

/// Fail a write if it tries to read state already supplied by the caller.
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

/// Reject access to the event log while testing indexed reads.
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

/// Build the native address for an admitted fixture turn.
fn fixture_address(turn: TurnKey<'_>) -> Result<TurnAddress> {
    let thread_id = ThreadIdentity::root(turn.session_id).thread_id();
    let turn_id = TurnId::new(turn.turn_id)?;
    Ok(TurnAddress {
        scope: InvocationScope {
            thread_id: thread_id.clone(),
            exchange_id: turn.exchange_id.into(),
            turn_id: turn_id.clone(),
        },
        thread_id,
        turn_id,
    })
}
