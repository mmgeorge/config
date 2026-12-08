use std::collections::BTreeMap;

use anyhow::{Context, Result, ensure};
use forge_provider_api::InstructionRead;
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    exchange::{Exchange, ExchangeNode, ExchangeState, ToolClock},
    provider::TurnAddress,
    session::{ContextRead, ContextReadKind},
    skill::SkillRead,
    storage::{CommittedReadRows, ReadEvidence, RetainedRead, SqliteStore},
};

use super::super::{
    activity::{self, write as display_write},
    admission::{read_id, row_id},
    lineage,
    transcript::SourcePosition,
    turn::{TurnOwner, addressed_owner, presentation_id},
};
use super::{ExchangeOwner, runtime, source};

pub(in crate::storage::event_store) struct SourceRow {
    pub(in crate::storage::event_store) position: i64,
    local_turn_id: String,
    item_id: String,
    kind: String,
    details: String,
}

impl SqliteStore {
    /// Inspect the latest committed read of each source kind and path in a session's visible history.
    ///
    /// Use a caller-owned read snapshot to keep lineage, openings, and reads consistent.
    pub(crate) fn context_reads(
        &self,
        session_id: &str,
    ) -> Result<Vec<crate::session::ContextRead>> {
        let connection = &self.connection;
        let ranges = lineage::visible_ranges(connection, session_id)?;
        let mut openings = connection.prepare_cached(
            "SELECT opened.exchange_id, json_extract(opened.details, '$.ordinal')
             FROM session_event AS opened
             WHERE opened.session_id = ?1 AND opened.kind = 'exchange_opened'
               AND opened.event_id <= ?2
               AND NOT EXISTS (
                   SELECT 1 FROM session_event AS retired
                   WHERE retired.exchange_id = opened.exchange_id AND retired.event_id <= ?2
                     AND retired.kind IN ('exchange_rolled_back', 'exchange_retracted')
               )",
        )?;
        let mut native_turn = connection.prepare_cached(
            "SELECT json_extract(details, '$.native_turn_id') FROM session_event
             WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
               AND kind = 'turn_resolved' AND event_id <= ?4",
        )?;
        let mut latest = BTreeMap::<_, (i64, ContextRead)>::new();
        for range in ranges {
            let cutoff = range.through_event_id;
            let rows = openings.query_map(params![range.session_id, cutoff], |row| {
                Ok((read_id(row, 0)?, row.get::<_, i64>(1)?))
            })?;
            for opening in rows {
                let (exchange_id, exchange_ordinal) = opening?;
                let exchange_ordinal = u64::try_from(exchange_ordinal)?;
                let owner = ExchangeOwner {
                    session_id: &range.session_id,
                    exchange_id: &exchange_id,
                };
                for row in visible_rows(connection, owner, cutoff)? {
                    let (kind, label, path) = row.context_source()?;
                    let key = (kind, path.clone());
                    if latest
                        .get(&key)
                        .is_some_and(|(position, _)| *position > row.position)
                    {
                        continue;
                    }
                    let turn_id = native_turn
                        .query_row(
                            params![
                                owner.session_id,
                                owner.exchange_id,
                                row.local_turn_id,
                                cutoff
                            ],
                            |row| row.get(0),
                        )
                        .optional()?
                        .unwrap_or(row.local_turn_id);
                    latest.insert(
                        key,
                        (
                            row.position,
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
        let instruction = matches!(&evidence, ReadEvidence::Instruction(_));
        let candidates = match evidence {
            ReadEvidence::Instruction(read) => {
                ensure!(
                    turn.collection(&transaction)?.is_none(),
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
        let predecessor = source::tail_node_id(&transaction, owner)?;
        let mut rows = Vec::new();
        for node in candidates {
            let exists = transaction.query_row(
                "SELECT EXISTS(SELECT 1 FROM session_event WHERE exchange_id = ?1 AND item_id = ?2
                   AND kind IN ('instruction_read', 'skill_read'))",
                params![owner.exchange_id, node.id()],
                |row| row.get::<_, bool>(0),
            )?;
            if !exists {
                append(&transaction, turn, &node, now_ms)?;
                rows.push(node);
            }
        }
        if instruction && rows.is_empty() {
            return Ok(RetainedRead::Unchanged);
        }
        let mut observation = runtime::clock_observation(&transaction, owner, i64::MAX)?
            .context("read owner has no durable clock")?;
        let completed_at_ms = transaction.query_row(
            "SELECT occurred_at_ms FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
               AND kind = 'exchange_closed' ORDER BY event_id DESC LIMIT 1",
            params![owner.session_id, owner.exchange_id],
            |row| row.get(0),
        ).optional()?;
        let clock = ToolClock {
            clock: observation.clock,
            running: owner.state(&transaction)? == ExchangeState::Running,
            completed_at_ms,
        };
        let elapsed_ms = clock.elapsed(now_ms);
        observation.occupancy.observe_elapsed(elapsed_ms);
        runtime::retain_clock_observation(&transaction, owner, now_ms, &observation)?;
        if !rows.is_empty() {
            super::super::exchange_summary::refresh_closed(&transaction, owner)?;
        }
        transaction.commit()?;
        Ok(RetainedRead::Committed(CommittedReadRows {
            exchange_id: owner.exchange_id.to_owned(),
            turn_id,
            turn_settled,
            clock,
            predecessor,
            rows,
            elapsed_ms,
        }))
    }

    /// Retain addressed read rows and elapsed time in their original source order.
    pub(in crate::storage) fn save_event_read_rows<'source>(
        &mut self,
        exchange: &Exchange,
        address: &TurnAddress,
        predecessor: Option<&ExchangeNode>,
        rows: impl Iterator<Item = &'source ExchangeNode>,
    ) -> Result<bool> {
        self.verify_committed_exchange(exchange)?;
        let turn = addressed_owner(&exchange.session_id, address)?;
        ensure!(
            turn.exchange_id == exchange.id,
            "read append crosses its original exchange"
        );
        let owner = ExchangeOwner {
            session_id: turn.session_id,
            exchange_id: turn.exchange_id,
        };
        let occurred_at_ms = crate::provider::retry::now_ms();
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        ensure!(
            turn.native_started_at(&transaction)?.is_some(),
            "read append has no original native start"
        );
        source::verify_tail(&transaction, owner, predecessor)
            .context("read append disagrees with the durable source tail")?;
        let mut clock = runtime::clock_observation(&transaction, owner, i64::MAX)?
            .context("read append has no durable exchange clock")?;
        for node in rows {
            append(&transaction, turn, node, occurred_at_ms)?;
        }
        clock
            .occupancy
            .observe_elapsed(exchange.metrics.observed_elapsed_ms);
        runtime::retain_clock_observation(&transaction, owner, occurred_at_ms, &clock)?;
        super::super::exchange_summary::refresh_closed(&transaction, owner)?;
        transaction.commit()?;
        Ok(true)
    }
}

fn append(
    connection: &Connection,
    turn: TurnOwner<'_>,
    node: &ExchangeNode,
    now_ms: i64,
) -> Result<()> {
    let (kind, details) = match node {
        ExchangeNode::InstructionRead { read, .. } => {
            ("instruction_read", crate::codec::to_string(read)?)
        }
        ExchangeNode::SkillRead { read, .. } => ("skill_read", crate::codec::to_string(read)?),
        _ => anyhow::bail!("read append contains another source kind"),
    };
    let event_id = connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7) RETURNING event_id",
        params![turn.session_id, turn.exchange_id, turn.turn_id, node.id(), kind, now_ms, details],
        |row| row.get(0),
    )?;
    let owner = display_write::TurnOwner {
        exchange_id: row_id(turn.exchange_id)?,
        turn_id: row_id(turn.turn_id)?,
    };
    let introduction = display_write::Introduction {
        position: SourcePosition::at(event_id),
        display_at_ms: now_ms,
    };
    match node {
        ExchangeNode::InstructionRead { read, .. } => {
            display_write::instruction(connection, owner, introduction, &read.path)?;
        }
        ExchangeNode::SkillRead { read, .. } => {
            let tool_call_id = activity::tool(connection, owner.turn_id, &read.tool_id)?
                .context("skill read has no associated tool in its turn")?
                .id;
            display_write::skill(
                connection,
                owner,
                introduction,
                &activity::SkillRead {
                    tool_call_id,
                    resource_id: read.resource_id.clone(),
                    name: read.name.clone(),
                    path: read.path.clone(),
                },
            )?;
        }
        _ => unreachable!("read kind was checked before writing its event"),
    }
    Ok(())
}

/// Read metadata for visible read introductions without resolving the instruction files.
pub(in crate::storage::event_store) fn visible_rows(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<Vec<SourceRow>> {
    let mut statement = connection.prepare_cached(
        "SELECT event_id, turn_id, item_id, kind, details FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND event_id <= ?3
           AND kind IN ('instruction_read', 'skill_read') ORDER BY event_id",
    )?;
    let rows = statement.query_map(
        params![owner.session_id, owner.exchange_id, cutoff],
        |row| {
            Ok(SourceRow {
                position: row.get(0)?,
                local_turn_id: read_id(row, 1)?,
                item_id: row.get(2)?,
                kind: row.get(3)?,
                details: row.get(4)?,
            })
        },
    )?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

impl SourceRow {
    fn context_source(&self) -> Result<(ContextReadKind, String, String)> {
        match self.kind.as_str() {
            "instruction_read" => {
                let read: InstructionRead = crate::codec::from_str(&self.details)?;
                Ok((ContextReadKind::Instruction, read.file_name, read.path))
            }
            "skill_read" => {
                let read: SkillRead = crate::codec::from_str(&self.details)?;
                Ok((ContextReadKind::Skill, read.name, read.path))
            }
            _ => anyhow::bail!("unexpected read introduction kind {}", self.kind),
        }
    }

    pub(in crate::storage::event_store) fn restore(self, exchange: &mut Exchange) -> Result<()> {
        let turn_id = exchange
            .turn
            .iter()
            .rev()
            .find(|turn| turn.provider().scope.turn_id.as_str() == self.local_turn_id)
            .map(|turn| turn.id())
            .context("read introduction has no restored turn")?;
        let node = match self.kind.as_str() {
            "instruction_read" => {
                ExchangeNode::instruction_read(turn_id, crate::codec::from_str(&self.details)?)
            }
            "skill_read" => {
                ExchangeNode::skill_read(turn_id, crate::codec::from_str(&self.details)?)
            }
            _ => anyhow::bail!("unexpected read introduction kind {}", self.kind),
        };
        ensure!(
            node.id() == self.item_id,
            "read introduction changed its source identity"
        );
        exchange.append_content_node(node);
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use forge_provider_api::{
        InspectableArguments, ItemId, ToolDescriptor, TurnId, turn::TurnOutcome,
    };

    use crate::{
        exchange::{ExchangeOutcome, HistoryDisposition},
        session::SessionStore,
        storage::test::{event_history, session},
    };

    use super::super::super::{
        tool::{ToolOpening, ToolOwner},
        turn::{TurnFinish, TurnTiming},
    };
    use super::super::{Opening, OpeningInput, OpeningText};
    use super::*;

    #[test]
    fn context_inspection_reads_only_visible_history() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = event_history(root.path())?;
        store.save_session(&session("source", "/workspace"))?;
        store.save_session(&session("fork", "/workspace"))?;
        let transaction = store.connection.transaction()?;
        let path = "/workspace/shared.md";
        let earlier = open_turn(&transaction, "1", "earlier", 1)?;
        instruction(&transaction, earlier, path, "earlier")?;
        let selected = open_turn(&transaction, "2", "selected", 2)?;
        instruction(&transaction, selected, path, "at cutoff")?;
        let tool_item = ItemId::new("skill-tool")?;
        ToolOwner {
            turn: selected,
            item_id: "2:turn:1:tool:skill-tool",
        }
        .open(
            &transaction,
            4,
            &ToolOpening {
                native_item_id: tool_item.clone(),
                kind: crate::turn::ToolKind::ToolCall,
                descriptor: ToolDescriptor {
                    name: "read".into(),
                    title: "Read the shared skill".into(),
                    arguments: InspectableArguments::new(serde_json::Value::Null),
                    semantics: Default::default(),
                },
                runtime: None,
            },
        )?;
        append(
            &transaction,
            selected,
            &ExchangeNode::skill_read(
                "2:turn:1",
                SkillRead {
                    resource_id: "shared".into(),
                    name: "Shared skill".into(),
                    path: path.into(),
                    tool_id: tool_item.as_str().into(),
                },
            ),
            4,
        )?;
        let finish = TurnFinish {
            outcome: TurnOutcome::Interrupted,
            checkpoint_id: None,
            observed_duration_ms: None,
            reported_duration_ms: None,
            cause: None,
        };
        selected.finish(&transaction, 5, &finish)?;
        transaction.execute(
            "UPDATE session SET parent_id = 'source', session_type = 5 WHERE id = 'fork'",
            [],
        )?;
        transaction.execute(
            "INSERT INTO fork (session_id, state, source_turn_id) VALUES ('fork', 0, 2)",
            [],
        )?;
        let later = open_turn(&transaction, "3", "later", 3)?;
        instruction(&transaction, later, path, "after cutoff")?;
        let rolled_back = open_turn(&transaction, "4", "rolled-back", 4)?;
        instruction(
            &transaction,
            rolled_back,
            "/workspace/rolled-back.md",
            "rolled back",
        )?;
        let owner = ExchangeOwner {
            session_id: "source",
            exchange_id: "4",
        };
        rolled_back.finish(&transaction, 5, &finish)?;
        owner.close(
            &transaction,
            5,
            ExchangeOutcome::Interrupted,
            None,
            Default::default(),
        )?;
        owner.record_rollback(&transaction, 6, HistoryDisposition::RolledBack)?;
        let retracted = open_turn(&transaction, "5", "retracted", 5)?;
        instruction(
            &transaction,
            retracted,
            "/workspace/retracted.md",
            "retracted",
        )?;
        transaction.execute(
            "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms)
             VALUES ('source', 5, 'exchange_retracted', 5)",
            [],
        )?;
        transaction.commit()?;

        for (session, label, exchange_ordinal, turn_id) in [
            ("source", "after cutoff", 3, "later"),
            ("fork", "at cutoff", 2, "selected"),
        ] {
            let reads = store.context_reads(session)?;
            let [instruction, skill] = reads.as_slice() else {
                panic!("expected one read per kind from {session}, got {reads:?}");
            };
            assert_eq!(instruction.kind, ContextReadKind::Instruction);
            assert_eq!(instruction.path, path);
            assert_eq!(instruction.label, label);
            assert_eq!(instruction.exchange_ordinal, exchange_ordinal);
            assert_eq!(instruction.turn_id, turn_id);
            assert_eq!(skill.kind, ContextReadKind::Skill);
            assert_eq!(skill.path, path);
            assert_eq!(skill.label, "Shared skill");
            assert_eq!(skill.exchange_ordinal, 2);
            assert_eq!(skill.turn_id, "selected");
        }
        Ok(())
    }

    fn open_turn<'owner>(
        connection: &Connection,
        exchange_id: &'owner str,
        local_turn_id: &'owner str,
        ordinal: u64,
    ) -> Result<TurnOwner<'owner>> {
        let owner = ExchangeOwner {
            session_id: "source",
            exchange_id,
        };
        owner.open_with_prompt(
            connection,
            1,
            &Opening {
                ordinal,
                state: ExchangeState::Running,
                prompt_id: None,
                approval_mode: None,
                access_label: None,
                input: OpeningInput::UserText,
            },
            Some(OpeningText::Dispatched("Read the source")),
        )?;
        let turn = TurnOwner {
            session_id: owner.session_id,
            exchange_id,
            turn_id: exchange_id,
        };
        turn.request(connection, 2)?;
        turn.resolve(connection, 3, &TurnId::new(local_turn_id)?)?;
        turn.observe_timing(
            connection,
            3,
            TurnTiming {
                native_started_at_ms: Some(3),
                observed_duration_ms: None,
                access_label: None,
            },
        )?;
        Ok(turn)
    }

    fn instruction(
        connection: &Connection,
        turn: TurnOwner<'_>,
        path: &str,
        label: &str,
    ) -> Result<()> {
        append(
            connection,
            turn,
            &ExchangeNode::instruction_read(
                &presentation_id(connection, turn)?,
                InstructionRead {
                    path: path.into(),
                    file_name: label.into(),
                },
            ),
            4,
        )
    }
}
