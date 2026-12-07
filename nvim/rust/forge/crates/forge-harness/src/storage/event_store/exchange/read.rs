use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    exchange::{Exchange, ExchangeNode, ExchangeState, ToolClock},
    provider::TurnAddress,
    storage::{CommittedReadRows, ReadEvidence, RetainedRead, SqliteStore},
};

use super::super::turn::{TurnOwner, addressed_owner, presentation_id};
use super::{ExchangeOwner, runtime, source};

pub(in crate::storage::event_store) struct SourceRow {
    pub(in crate::storage::event_store) position: i64,
    local_turn_id: String,
    item_id: String,
    kind: String,
    details: String,
}

impl SqliteStore {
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
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7)",
        params![turn.session_id, turn.exchange_id, turn.turn_id, node.id(), kind, now_ms, details],
    )?;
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
                local_turn_id: row.get(1)?,
                item_id: row.get(2)?,
                kind: row.get(3)?,
                details: row.get(4)?,
            })
        },
    )?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

impl SourceRow {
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
