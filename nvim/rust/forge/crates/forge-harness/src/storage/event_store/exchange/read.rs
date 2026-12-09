use std::collections::BTreeMap;

use anyhow::{Context, Result, ensure};
use forge_provider_api::InstructionRead;
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    exchange::{Exchange, ExchangeNode},
    provider::TurnAddress,
    session::{ContextRead, ContextReadKind},
    skill::SkillRead,
    storage::{CommittedReadRows, ReadEvidence, RetainedRead, SqliteStore},
};

use super::super::{
    admission::{read_id, row_id},
    turn::{TurnOwner, addressed_owner, presentation_id},
};
use super::ExchangeOwner;

pub(in crate::storage::event_store) struct SourceRow {
    pub(in crate::storage::event_store) id: i64,
    pub(in crate::storage::event_store) turn_id: i64,
    pub(in crate::storage::event_store) display_at_ms: i64,
    read: SavedSource,
}

enum SavedSource {
    Instruction(InstructionRead),
    Skill(SkillRead),
}

impl SqliteStore {
    /// Read the opening text of one evicted exchange owned by this session.
    pub(crate) fn exchange_opening_prompt(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<Option<String>> {
        self.read_snapshot(|| {
            Ok(super::read_opening(&self.connection, exchange_id)?
                .filter(|opening| opening.session_id == session_id)
                .map(|opening| opening.prompt))
        })
    }

    /// Inspect the latest committed read of each source kind and path in a session's visible history.
    ///
    /// Use a caller-owned read snapshot to keep lineage, openings, and reads consistent.
    pub(crate) fn context_reads(
        &self,
        session_id: &str,
    ) -> Result<Vec<crate::session::ContextRead>> {
        let connection = &self.connection;
        let mut statement = connection.prepare_cached(
            "SELECT id FROM exchange
             WHERE session_id = ?1 AND history_disposition = 0 AND retracted_at_ms IS NULL
             ORDER BY opened_at_ms, id",
        )?;
        let mut latest = BTreeMap::<_, ((i64, i64), ContextRead)>::new();
        for id in statement.query_map([session_id], |row| read_id(row, 0))? {
            let exchange_id = id?;
            let exchange_ordinal = exchange_id.parse()?;
            let owner = ExchangeOwner {
                session_id,
                exchange_id: &exchange_id,
            };
            for row in visible_rows(connection, owner)? {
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

    /// Append late reads to their addressed turn even after it leaves the current timeline.
    pub(in crate::storage) fn save_event_retained_read_rows(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        evidence: ReadEvidence<'_>,
        settled_only: bool,
        now_ms: i64,
    ) -> Result<RetainedRead> {
        let turn = addressed_owner(session_id, address)?;
        let owner = ExchangeOwner {
            session_id,
            exchange_id: turn.exchange_id,
        };
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if turn.native_started_at(&transaction)?.is_none() {
            return Ok(RetainedRead::Unchanged);
        }
        let turn_settled = turn.retained_finish(&transaction)?.is_some();
        if settled_only && !turn_settled {
            return Ok(RetainedRead::Unresolved);
        }
        let turn_id = presentation_id(&transaction, turn)?;
        let candidates = match evidence {
            ReadEvidence::Instruction(read) => {
                ensure!(
                    super::super::turn::record::native_completed_at(&transaction, turn)?.is_none(),
                    "completed turn rejects instruction reads"
                );
                vec![ExchangeNode::instruction_read(&turn_id, read.clone())]
            }
            ReadEvidence::Skills(reads) => reads
                .iter()
                .cloned()
                .map(|read| ExchangeNode::skill_read(&turn_id, read))
                .collect(),
        };
        let mut rows = Vec::new();
        for node in candidates {
            if append(&transaction, turn, &node, now_ms, None)? {
                rows.push(node);
            }
        }
        if rows.is_empty() {
            return Ok(RetainedRead::Unchanged);
        }
        transaction.commit()?;
        Ok(RetainedRead::Committed(CommittedReadRows {
            exchange_id: owner.exchange_id.to_owned(),
            turn_id,
            turn_settled,
            rows,
        }))
    }

    /// Retain addressed read rows and elapsed time in their original source order.
    pub(in crate::storage) fn save_event_read_rows<'source>(
        &mut self,
        exchange: &Exchange,
        address: &TurnAddress,
        occurred_at_ms: i64,
        rows: impl Iterator<Item = &'source ExchangeNode>,
    ) -> Result<bool> {
        let turn = addressed_owner(&exchange.session_id, address)?;
        ensure!(
            turn.exchange_id == exchange.id,
            "read append crosses its original exchange"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        for node in rows {
            let retained_tool_id = if let ExchangeNode::SkillRead { read, .. } = node {
                let call = crate::turn::ToolAddress {
                    turn: address.clone(),
                    item_id: forge_provider_api::ItemId::new(&read.tool_id)?,
                };
                Some(
                    exchange
                        .tool_history_record(&call)
                        .and_then(|(_, _, execution)| execution.saved_tool_id())
                        .context("skill read has no committed resident tool owner")?,
                )
            } else {
                None
            };
            append(&transaction, turn, node, occurred_at_ms, retained_tool_id)?;
        }
        transaction.commit()?;
        Ok(true)
    }
}

fn append(
    connection: &Connection,
    turn: TurnOwner<'_>,
    node: &ExchangeNode,
    timestamp: i64,
    retained_tool_id: Option<i64>,
) -> Result<bool> {
    let exchange_id = row_id(turn.exchange_id)?;
    let turn_id = row_id(turn.turn_id)?;
    let changed = match node {
        ExchangeNode::InstructionRead { read, .. } => connection.execute(
            "INSERT INTO instruction_read (exchange_id, turn_id, display_at_ms, path, file_name)
             VALUES (?1, ?2, ?3, ?4, ?5) ON CONFLICT (turn_id, path) DO NOTHING",
            params![exchange_id, turn_id, timestamp, read.path, read.file_name],
        )?,
        ExchangeNode::SkillRead { read, .. } => {
            let tool_call_id = match retained_tool_id {
                Some(id) => id,
                None => connection
                    .query_row(
                        "SELECT id FROM tool_call WHERE turn_id = ?1 AND item_id = ?2",
                        params![turn_id, read.tool_id],
                        |row| row.get::<_, i64>(0),
                    )
                    .optional()?
                    .context("skill read has no retained tool owner")?,
            };
            connection.execute(
                "INSERT INTO skill_read (exchange_id, turn_id, display_at_ms, tool_call_id, resource_id, name, path)
                 VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7) ON CONFLICT (turn_id, resource_id) DO NOTHING",
                params![exchange_id, turn_id, timestamp, tool_call_id, read.resource_id, read.name, read.path],
            )?
        }
        _ => anyhow::bail!("read append contains another source kind"),
    };
    Ok(changed == 1)
}

/// Read the instruction and selected-skill rows owned by this exchange.
pub(in crate::storage::event_store) fn visible_rows(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
) -> Result<Vec<SourceRow>> {
    let exchange_id = row_id(owner.exchange_id)?;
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
    pub(in crate::storage::event_store) fn is_skill(&self) -> bool {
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
    pub(in crate::storage::event_store) fn into_node(self, turn_id: &str) -> ExchangeNode {
        match self.read {
            SavedSource::Instruction(read) => ExchangeNode::instruction_read(turn_id, read),
            SavedSource::Skill(read) => ExchangeNode::skill_read(turn_id, read),
        }
    }
}

#[cfg(test)]
mod tests {
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    use super::*;
    use crate::{
        session::SessionStore,
        storage::test::{event_history, session},
    };

    #[test]
    fn context_inspection_reads_only_local_visible_history() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = event_history(root.path())?;
        store.save_session(&session("source", "/workspace"))?;
        store.save_session(&session("fork", "/workspace"))?;
        store.connection.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind,
                                   history_disposition, retracted_at_ms)
             VALUES (1, 'source', 1, 0, 0, 0, NULL),
                    (2, 'source', 1, 1, 0, 1, NULL),
                    (3, 'source', 1, 2, 0, 0, 3);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, native_turn_id)
             VALUES (1, 1, 'codex', 1, 1, 'native-first'),
                    (2, 2, 'codex', 1, 2, NULL), (3, 3, 'codex', 1, 3, NULL);
             INSERT INTO instruction_read (exchange_id, turn_id, display_at_ms, path, file_name)
             VALUES (2, 2, 3, '/workspace/undone.md', 'Undone'),
                    (3, 3, 4, '/workspace/retracted.md', 'Retracted');
             INSERT INTO tool_call (id, session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title)
             VALUES (1, 'source', 1, 1, 'native-tool', 2, 2, 'Read the skill');
             UPDATE session SET parent_id = 'source', session_type = 5 WHERE id = 'fork';
             INSERT INTO fork (session_id, state, source_turn_id) VALUES ('fork', 0, 1);"
        )?;

        store.connection.flush_prepared_statement_cache();
        store
            .connection
            .authorizer(Some(|request: AuthContext<'_>| match request.action {
                AuthAction::Select => Authorization::Deny,
                _ => Authorization::Allow,
            }))?;
        let transaction = store.connection.transaction()?;
        let turn = TurnOwner {
            session_id: "source",
            exchange_id: "1",
            turn_id: "1",
        };
        let instruction = ExchangeNode::instruction_read(
            "1:turn:1",
            InstructionRead {
                path: "/workspace/instructions.md".into(),
                file_name: "Instructions".into(),
            },
        );
        let skill = ExchangeNode::skill_read(
            "1:turn:1",
            SkillRead {
                resource_id: "skill".into(),
                name: "Skill".into(),
                path: "/workspace/skill.md".into(),
                tool_id: "native-tool".into(),
            },
        );
        assert!(append(&transaction, turn, &instruction, 2, None)?);
        assert!(append(&transaction, turn, &skill, 3, Some(1))?);
        assert!(!append(&transaction, turn, &skill, 4, Some(1))?);
        transaction.commit()?;
        store
            .connection
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;

        assert!(store.context_reads("fork")?.is_empty());
        let reads = store.context_reads("source")?;
        let [instruction, skill] = reads.as_slice() else {
            anyhow::bail!("expected one visible instruction and one visible skill");
        };
        assert_eq!(instruction.kind, ContextReadKind::Instruction);
        assert_eq!(instruction.label, "Instructions");
        assert_eq!(instruction.turn_id, "native-first");
        assert_eq!(skill.kind, ContextReadKind::Skill);
        assert_eq!(skill.path, "/workspace/skill.md");
        Ok(())
    }
}
