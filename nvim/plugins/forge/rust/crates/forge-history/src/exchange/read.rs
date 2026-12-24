//! Load instruction and skill reads under their original turn.
use super::ExchangeKey;
use crate::Result;
use crate::identity::{read_id, row_id};
use forge_exchange::{ExchangeNode, SkillRead};
use forge_provider_api::InstructionRead;
use rusqlite::Connection;
use serde::Serialize;
use std::collections::BTreeMap;

/// Latest observed read of a source visible to the inspected conversation.
#[derive(Clone, Debug, Serialize)]
pub struct ContextRead {
    /// Type of source read.
    pub kind: ContextReadKind,
    /// Display name recorded by the original read.
    pub label: String,
    /// Full source path recorded by the original read.
    pub path: String,
    /// Exchange ordinal in the originating transcript.
    pub exchange_ordinal: u64,
    /// Native turn identity, or the local turn identity when no native identity was retained.
    pub turn_id: String,
}

/// Distinguish skill bodies from instruction sources in the retained transcript.
#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ContextReadKind {
    /// An instruction file the provider reported reading.
    Instruction,
    /// A selected skill body Forge observed being read.
    Skill,
}

pub struct SourceRow {
    pub id: i64,
    pub turn_id: i64,
    pub display_at_ms: i64,
    read: SavedSource,
}

enum SavedSource {
    Instruction(InstructionRead),
    Skill(SkillRead),
}

/// Inspect the latest committed read of each source kind and path in a session's visible history.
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
            let (kind, label, path) = row.context_source();
            let key = (kind, path.clone());
            let position = (row.display_at_ms, row.id);
            if latest.get(&key).is_some_and(|(saved, _)| *saved > position) {
                continue;
            }
            let turn_id = connection.query_row(
                "SELECT COALESCE(native_turn_id, CAST(id AS TEXT)) FROM turn WHERE id = ?1",
                [row.turn_id],
                |row| row.get(0),
            )?;
            latest.insert(
                key,
                (
                    position,
                    ContextRead {
                        kind,
                        label,
                        path,
                        exchange_ordinal,
                        turn_id,
                    },
                ),
            );
        }
    }
    Ok(latest.into_values().map(|(_, read)| read).collect())
}

/// Read the instruction and selected-skill rows owned by this exchange.
pub fn visible_rows(connection: &Connection, exchange_key: ExchangeKey<'_>) -> Result<Vec<SourceRow>> {
    let exchange_id = row_id(exchange_key.exchange_id)?;
    let mut statement = connection.prepare_cached(
        "SELECT read.id, read.turn_id, read.display_at_ms, read.path, read.file_name AS label,
                NULL AS resource_id, NULL AS tool_id
         FROM instruction_read AS read WHERE read.exchange_id = ?1
         UNION ALL
         SELECT read.id, read.turn_id, read.display_at_ms, read.path, read.name, read.resource_id, tool.item_id
         FROM skill_read AS read JOIN tool_call AS tool ON tool.id = read.tool_call_id
         WHERE read.exchange_id = ?1
         ORDER BY display_at_ms, resource_id, id",
    )?;
    let rows = statement.query_map([exchange_id], |row| {
        let path = row.get(3)?;
        let label = row.get(4)?;
        let read = match row.get::<_, Option<String>>(5)? {
            Some(resource_id) => SavedSource::Skill(SkillRead {
                resource_id,
                name: label,
                path,
                tool_id: row.get(6)?,
            }),
            None => SavedSource::Instruction(InstructionRead {
                path,
                file_name: label,
            }),
        };
        Ok(SourceRow {
            id: row.get(0)?,
            turn_id: row.get(1)?,
            display_at_ms: row.get(2)?,
            read,
        })
    })?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

impl SourceRow {
    /// Order skills after instruction rows when display timestamps tie.
    pub fn is_skill(&self) -> bool {
        matches!(&self.read, SavedSource::Skill(_))
    }

    fn context_source(&self) -> (ContextReadKind, String, String) {
        match &self.read {
            SavedSource::Instruction(read) => (
                ContextReadKind::Instruction,
                read.file_name.clone(),
                read.path.clone(),
            ),
            SavedSource::Skill(read) => {
                (ContextReadKind::Skill, read.name.clone(), read.path.clone())
            }
        }
    }

    /// Place the read under the presentation identity of its original turn.
    pub fn into_node(self, turn_id: &str) -> ExchangeNode {
        match self.read {
            SavedSource::Instruction(read) => ExchangeNode::instruction_read(turn_id, read),
            SavedSource::Skill(read) => ExchangeNode::skill_read(turn_id, read),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn context_inspection_reads_only_local_visible_history() -> Result<()> {
        let connection = crate::database::in_memory()?;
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
             INSERT INTO tool_call (id, session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title)
             VALUES (1, 'source', 1, 1, 'native-tool', 2, 2, 'Read the skill');
             INSERT INTO skill_read (exchange_id, turn_id, display_at_ms, tool_call_id, resource_id, name, path)
             VALUES (1, 1, 3, 1, 'skill', 'Skill', '/workspace/skill.md');
             UPDATE session SET parent_id = 'source', session_type = 5 WHERE id = 'fork';
             UPDATE session SET source_turn_id = 1 WHERE id = 'fork';"
        )?;

        assert!(context_reads(&connection, "fork")?.is_empty());
        let reads = context_reads(&connection, "source")?;
        let [instruction, skill] = reads.as_slice() else {
            crate::bail!("expected one visible instruction and one visible skill");
        };
        assert_eq!(instruction.kind, ContextReadKind::Instruction);
        assert_eq!(instruction.label, "Instructions");
        assert_eq!(instruction.turn_id, "native-first");
        assert_eq!(skill.kind, ContextReadKind::Skill);
        assert_eq!(skill.path, "/workspace/skill.md");
        Ok(())
    }
}
