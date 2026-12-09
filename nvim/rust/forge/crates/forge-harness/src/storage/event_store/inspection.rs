use std::path::Path;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, params};

use crate::exchange::Exchange;

use super::{
    admission::{read_id, row_id},
    exchange::hydrate,
    tool,
};

/// Visit saved exchanges owned by the selected local session.
pub(in crate::storage) fn exchanges(
    connection: &Connection,
    root: &Path,
    session: &str,
    mut visit: impl FnMut(&Exchange) -> Result<()>,
) -> Result<()> {
    let mut statement = connection.prepare_cached(
        "SELECT id FROM exchange WHERE session_id = ?1 AND retracted_at_ms IS NULL
         ORDER BY opened_at_ms, id",
    )?;
    for id in statement.query_map([session], |row| read_id(row, 0))? {
        let exchange = hydrate::load(connection, &id?, Some(root), true)?
            .context("visible saved exchange is missing")?;
        visit(&exchange)?;
    }
    Ok(())
}

/// Read an addressed exchange if it belongs to the selected local session.
pub(in crate::storage) fn exchange(
    connection: &Connection,
    root: &Path,
    session: &str,
    exchange: &str,
) -> Result<Option<Exchange>> {
    if !owned(connection, session, exchange)? {
        return Ok(None);
    }
    hydrate::load(connection, exchange, Some(root), true)
}

/// Visit only the UTF-8 output ranges of the addressed locally owned tool.
pub(in crate::storage) fn output(
    connection: &Connection,
    session: &str,
    exchange: &str,
    turn: &str,
    tool: &str,
    visit: impl FnMut(&str) -> Result<()>,
) -> Result<()> {
    ensure!(
        owned(connection, session, exchange)?,
        "exchange does not belong to the selected session"
    );
    tool::runtime::visit_output(connection, exchange, turn, tool, visit)
}

fn owned(connection: &Connection, session: &str, exchange: &str) -> Result<bool> {
    let Ok(exchange_id) = row_id(exchange) else {
        return Ok(false);
    };
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM exchange
         WHERE id = ?1 AND session_id = ?2 AND retracted_at_ms IS NULL)",
        params![exchange_id, session],
        |row| row.get(0),
    )?)
}

#[cfg(test)]
mod tests {
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    use super::*;

    #[test]
    fn saved_inspection_uses_local_entities_without_event_reads() -> Result<()> {
        let directory = tempfile::tempdir()?;
        #[expect(
            clippy::disallowed_methods,
            reason = "initialize disposable history fixture"
        )]
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
        connection.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider,
                                  settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '.', '', 0, 'codex', '{}', 0, 0, 0);
             INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                                  settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('fork', '.', '', 5, 'source', 'codex', '{}', 0, 0, 0);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms,
                                   observed_elapsed_ms, opening_kind)
             VALUES (1, 'source', 3, 1, 9, 6, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms,
                               finished_at_ms, provider_boundary_id, completion_reason)
             VALUES (1, 1, 'codex', 2, 2, 3, 9, 'native-boundary', '\"normal\"');
             INSERT INTO fork (session_id, state, source_turn_id) VALUES ('fork', 0, 1);",
        )?;
        connection.authorizer(Some(|access: AuthContext<'_>| {
            if matches!(
                access.action,
                AuthAction::Read {
                    table_name: "session_event",
                    ..
                }
            ) {
                Authorization::Deny
            } else {
                Authorization::Allow
            }
        }))?;

        let saved = exchange(&connection, directory.path(), "source", "1")?
            .context("source exchange is missing")?;
        assert_eq!(saved.native_checkpoint(), Some("native-boundary"));
        assert_eq!(saved.duration_ms(), 6);
        assert_eq!(saved.completed_at_ms(), Some(9));
        assert!(exchange(&connection, directory.path(), "fork", "1")?.is_none());
        exchanges(&connection, directory.path(), "fork", |_| {
            anyhow::bail!("fork must not enumerate its source exchange")
        })?;
        Ok(())
    }
}
