//! Load instruction reads under their original turn.
use super::ExchangeKey;
use crate::Result;
use crate::identity::{read_id, row_id};
use forge_exchange::ExchangeNode;
use forge_provider_api::InstructionRead;
use rusqlite::Connection;
use serde::Serialize;
use std::collections::BTreeMap;

/// Latest observed read of a source visible to the inspected conversation.
#[derive(Clone, Debug, Serialize)]
pub struct ContextRead {
    /// Display name recorded by the original read.
    pub(crate) label: String,
    /// Full source path recorded by the original read.
    pub(crate) path: String,
    /// Exchange ordinal in the originating transcript.
    pub(crate) exchange_ordinal: u64,
    /// Native turn identity, or the local turn identity when no native identity was retained.
    pub(crate) turn_id: String,
}

pub(crate) struct SourceRow {
    pub(crate) id: i64,
    pub(crate) turn_id: i64,
    pub(crate) display_at_ms: i64,
    read: InstructionRead,
}

/// Inspect the latest committed read of each path in a session's visible history.
///
/// Use a caller-owned read snapshot to keep lineage, openings, and reads consistent.
pub fn context_reads(connection: &Connection, session_id: &str) -> Result<Vec<ContextRead>> {
    let mut statement = connection.prepare_cached(
        "SELECT id FROM exchange
             WHERE session_id = ?1 AND history_disposition = 0 AND retracted_at_ms IS NULL
             ORDER BY opened_at_ms, id",
    )?;
    let mut latest = BTreeMap::<_, ((i64, i64), ContextRead)>::new();
    for id in statement.query_map([session_id], |row| read_id(row, 0))? {
        let exchange_id = id?;
        let exchange_ordinal = exchange_id.parse()?;
        let exchange_key = ExchangeKey {
            session_id,
            exchange_id: &exchange_id,
        };
        for row in visible_rows(connection, exchange_key)? {
            let position = (row.display_at_ms, row.id);
            if latest
                .get(&row.read.path)
                .is_some_and(|(saved, _)| *saved > position)
            {
                continue;
            }
            let turn_id = connection.query_row(
                "SELECT COALESCE(native_turn_id, CAST(id AS TEXT)) FROM turn WHERE id = ?1",
                [row.turn_id],
                |row| row.get(0),
            )?;
            latest.insert(
                row.read.path.clone(),
                (
                    position,
                    ContextRead {
                        label: row.read.file_name,
                        path: row.read.path,
                        exchange_ordinal,
                        turn_id,
                    },
                ),
            );
        }
    }
    Ok(latest.into_values().map(|(_, read)| read).collect())
}

/// Read the instruction rows owned by this exchange.
pub(crate) fn visible_rows(
    connection: &Connection,
    exchange_key: ExchangeKey<'_>,
) -> Result<Vec<SourceRow>> {
    let exchange_id = row_id(exchange_key.exchange_id)?;
    let mut statement = connection.prepare_cached(
        "SELECT id, turn_id, display_at_ms, path, file_name
         FROM instruction_read WHERE exchange_id = ?1
         ORDER BY display_at_ms, id",
    )?;
    let rows = statement.query_map([exchange_id], |row| {
        Ok(SourceRow {
            id: row.get(0)?,
            turn_id: row.get(1)?,
            display_at_ms: row.get(2)?,
            read: InstructionRead {
                path: row.get(3)?,
                file_name: row.get(4)?,
            },
        })
    })?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

impl SourceRow {
    /// Place the read under the presentation identity of its original turn.
    pub(crate) fn into_node(self, turn_id: &str) -> ExchangeNode {
        ExchangeNode::instruction_read(turn_id, self.read)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn context_inspection_reads_only_local_visible_history() -> Result<()> {
        let connection = crate::tests::history_database()?;
        crate::tests::seed_session(&connection, "source")?;
        crate::tests::seed_session(&connection, "fork")?;
        connection.execute_batch(
            "SAVEPOINT fixture_exchange;
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind,
                                   history_disposition, retracted_at_ms, workspace_path)
             VALUES (1, 'source', 1, 0, 0, 0, NULL, '/workspace'),
                    (2, 'source', 1, 1, 0, 1, NULL, '/workspace'),
                    (3, 'source', 1, 2, 0, 0, 3, '/workspace');
             INSERT INTO exchange_summary (exchange_id) VALUES (1), (2), (3);
             RELEASE fixture_exchange;
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, native_turn_id)
             VALUES (1, 1, 'codex', 1, 1, 'native-first'),
                    (2, 2, 'codex', 1, 2, NULL), (3, 3, 'codex', 1, 3, NULL);
             INSERT INTO instruction_read (exchange_id, turn_id, display_at_ms, path, file_name)
             VALUES (1, 1, 2, '/workspace/instructions.md', 'Instructions'),
                    (2, 2, 3, '/workspace/undone.md', 'Undone'),
                    (3, 3, 4, '/workspace/retracted.md', 'Retracted');
             UPDATE session SET parent_id = 'source', session_type = 5 WHERE id = 'fork';
             UPDATE session SET source_turn_id = 1 WHERE id = 'fork';",
        )?;

        assert!(context_reads(&connection, "fork")?.is_empty());
        let reads = context_reads(&connection, "source")?;
        let [instruction] = reads.as_slice() else {
            crate::bail!("expected one visible instruction");
        };
        assert_eq!(instruction.label, "Instructions");
        assert_eq!(instruction.turn_id, "native-first");
        Ok(())
    }
}
