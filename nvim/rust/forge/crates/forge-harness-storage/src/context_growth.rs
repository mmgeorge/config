//! Persist the per-turn context measurements a resident exchange collected.

use anyhow::{Result, ensure};
use rusqlite::{Connection, params};

use super::identity::row_id;
use forge_exchange::Exchange;

/// Save each measured turn's context in the exchange's close transaction.
///
/// The writes address turn rows by key and read nothing, so the resident close keeps
/// issuing no SQL selects. Turns that reported no context keep their empty columns.
pub fn write_resident(connection: &Connection, exchange: &Exchange) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "context measurements require the close transaction"
    );
    let exchange_id = row_id(&exchange.id)?;
    let mut statement = connection.prepare_cached(
        "UPDATE turn SET context_before = ?3, context_after = ?4, context_compacted = ?5
         WHERE id = ?1 AND exchange_id = ?2",
    )?;
    for (turn_id, context) in exchange.metrics.context.turns() {
        let changed = statement.execute(params![
            row_id(turn_id)?,
            exchange_id,
            context.before.map(i64::try_from).transpose()?,
            context.after.map(i64::try_from).transpose()?,
            context.compacted.map(i64::try_from).transpose()?,
        ])?;
        ensure!(changed == 1, "context measurement lost its admitted turn");
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_exchange::metrics::context::TurnContext;

    #[test]
    fn resident_measurements_reach_their_turn_rows() -> Result<()> {
        #[expect(
            clippy::disallowed_methods,
            reason = "exercise turn writes using a disposable schema"
        )]
        let mut connection = Connection::open_in_memory()?;
        connection.execute_batch(include_str!("schema.sql"))?;
        connection.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '.', 'Source', 0, 'mock', '{}', 0, 1, 1);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'source', 1, 1, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms)
             VALUES (1, 1, 'mock', 1, 2, 2), (2, 1, 'mock', 1, 4, 4);",
        )?;
        let mut exchange = forge_exchange::test_support::running_exchange("source");
        exchange.id = "1".into();
        exchange.metrics.context.apply(
            "2",
            TurnContext {
                before: Some(100),
                after: Some(40),
                compacted: Some(90),
            },
        );
        let transaction = connection.transaction()?;
        write_resident(&transaction, &exchange)?;
        let saved: Vec<(Option<i64>, Option<i64>, Option<i64>)> = transaction
            .prepare(
                "SELECT context_before, context_after, context_compacted FROM turn ORDER BY id",
            )?
            .query_map([], |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)))?
            .collect::<rusqlite::Result<_>>()?;
        assert_eq!(saved, [(None, None, None), (Some(100), Some(40), Some(90))]);
        Ok(())
    }
}
