use std::collections::BTreeSet;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde_json::Value;

use super::SqliteStore;
use crate::exchange::{CommittedBackgroundTool, Exchange, ToolClock};

pub(super) use timing::{encode_clock_with_cancellation, release_non_tool_blocker, resume_clock};
mod timing;

const INDEXED_DELEGATED_EXCHANGES: &str = "
    FROM session AS child
    JOIN exchange AS work ON work.session_id = child.id
    JOIN delegation AS assignment ON assignment.child_exchange_id = work.id
    JOIN exchange AS parent ON parent.id = assignment.parent_exchange_id
    JOIN session AS parent_session ON parent_session.id = parent.session_id
    JOIN session_event AS opened
      ON opened.session_id = child.id AND opened.exchange_id = work.id AND opened.kind = 'exchange_opened'
    WHERE json_extract(child.purpose, '$.kind') = 'managed_child'
      AND json_extract(child.purpose, '$.root_session_id') = ?1
      AND (parent_session.id = ?1 OR (json_extract(parent_session.purpose, '$.kind') = 'managed_child'
          AND json_extract(parent_session.purpose, '$.root_session_id') = ?1))
      AND NOT EXISTS (SELECT 1 FROM session_event AS retracted
          WHERE retracted.exchange_id = work.id AND retracted.kind = 'exchange_retracted')";

/// Resolve a late append before falling through to exchange-level events.
pub(crate) enum SettledToolAppend {
    Unresolved,
    Ignored,
    Appended {
        exchange_id: String,
        output: crate::exchange::ToolOutputAppend,
    },
}

pub(crate) enum SettledToolUpdate {
    Unresolved,
    Ignored,
    Updated {
        exchange_id: String,
        record: Box<CommittedBackgroundTool>,
    },
}

/// Resolve an authoritative replacement against the original background stream.
pub(crate) enum SettledToolReplacement {
    Unresolved,
    Ignored,
    Replaced {
        exchange_id: String,
        output: crate::turn::ToolOutputText,
    },
}

enum SettledStreamOwner {
    Unresolved,
    Ignored,
    Running {
        stream: SettledToolStream,
        digest: String,
    },
}

struct StoredBackgroundTool {
    projection: String,
    execution: String,
    digest: Option<String>,
    background_running: bool,
    active: bool,
    clock: Option<String>,
    timing: Option<String>,
}

/// Bounded stream state retained only while a certified background tool is active.
pub(super) struct SettledToolStream {
    exchange_id: String,
    turn_id: String,
    bytes: usize,
    characters: usize,
    hash_state: Vec<u8>,
}

/// Holds one character-bounded page from the currently recorded output.
pub(crate) struct ToolOutputPage {
    /// Recorded text, without ANSI conversion or repeated tool execution.
    pub(crate) output: String,
    /// Next character offset when more recorded text remains.
    pub(crate) next_offset: Option<usize>,
    /// Number of currently recorded Unicode scalar values.
    pub(crate) total_chars: usize,
}

pub(super) fn initialize(connection: &Connection) -> Result<()> {
    connection.execute_batch(
        "CREATE TABLE IF NOT EXISTS tool_output_owner (
        exchange_id TEXT NOT NULL REFERENCES exchange_record(id) ON DELETE CASCADE,
        turn_id TEXT NOT NULL, tool_id TEXT NOT NULL,
        background_running INTEGER NOT NULL CHECK(background_running IN (0,1)),
        projection TEXT NOT NULL,
        execution TEXT NOT NULL,
        timing_active INTEGER NOT NULL CHECK(timing_active IN (0,1)),
        PRIMARY KEY(exchange_id,turn_id,tool_id)
    );
        CREATE TABLE IF NOT EXISTS tool_output_chunk (
        exchange_id TEXT NOT NULL REFERENCES exchange_record(id) ON DELETE CASCADE,
        turn_id TEXT NOT NULL, tool_id TEXT NOT NULL, byte_offset INTEGER NOT NULL,
        output TEXT NOT NULL, PRIMARY KEY(exchange_id,turn_id,tool_id,byte_offset)
    );",
    )?;
    initialize_positions(connection)?;
    timing::initialize(connection)?;
    Ok(())
}

pub(super) fn visit_tool_records(
    object: &mut serde_json::Map<String, Value>,
    mut visit: impl FnMut(&str, &str, &mut Value) -> Result<()>,
) -> Result<()> {
    for turn in object
        .get_mut("turn")
        .and_then(Value::as_array_mut)
        .into_iter()
        .flatten()
    {
        let turn_id = turn["id"]
            .as_str()
            .context("stored turn has no identity")?
            .to_owned();
        for (tool_id, tool) in turn
            .get_mut("tool")
            .and_then(|store| store.get_mut("item"))
            .and_then(Value::as_object_mut)
            .into_iter()
            .flatten()
        {
            visit(&turn_id, tool_id, tool)?;
        }
    }
    for entry in object
        .get_mut("entry")
        .and_then(Value::as_array_mut)
        .into_iter()
        .flatten()
    {
        if entry["kind"] != "commentary" {
            continue;
        }
        for group in entry["commentary"]["tool"]
            .as_array_mut()
            .into_iter()
            .flatten()
        {
            let turn_id = group["turn_id"]
                .as_str()
                .context("stored tool group has no turn")?
                .to_owned();
            for (tool_id, tool) in group["store"]["item"].as_object_mut().into_iter().flatten() {
                visit(&turn_id, tool_id, tool)?;
            }
        }
    }
    Ok(())
}

pub(super) fn initialize_positions(connection: &Connection) -> Result<()> {
    connection.execute_batch("CREATE TABLE IF NOT EXISTS tool_output_summary (
        exchange_id TEXT NOT NULL,turn_id TEXT NOT NULL,tool_id TEXT NOT NULL,
        bytes INTEGER NOT NULL,characters INTEGER NOT NULL,digest TEXT NOT NULL,hash_state BLOB NOT NULL,
        PRIMARY KEY(exchange_id,turn_id,tool_id),
        FOREIGN KEY(exchange_id,turn_id,tool_id) REFERENCES tool_output_owner(exchange_id,turn_id,tool_id) ON DELETE CASCADE);
        CREATE TABLE IF NOT EXISTS tool_output_position (
        exchange_id TEXT NOT NULL,turn_id TEXT NOT NULL,tool_id TEXT NOT NULL,
        byte_offset INTEGER NOT NULL,char_offset INTEGER NOT NULL,char_count INTEGER NOT NULL,
        PRIMARY KEY(exchange_id,turn_id,tool_id,byte_offset),
        FOREIGN KEY(exchange_id,turn_id,tool_id) REFERENCES tool_output_owner(exchange_id,turn_id,tool_id) ON DELETE CASCADE);
        CREATE INDEX IF NOT EXISTS tool_output_character_order ON tool_output_position(exchange_id,turn_id,tool_id,char_offset);")?;
    Ok(())
}

/// Carry one shown tool-output append to the writer thread.
struct ToolOutputAppend {
    exchange_id: String,
    turn_id: String,
    tool_id: String,
    delta: String,
    /// Bytes of output that precede the delta.
    offset: usize,
    /// Summary of the whole output after the delta.
    bytes: usize,
    characters: usize,
    digest: String,
    hash_state: Vec<u8>,
    late: bool,
}

impl ToolOutputAppend {
    /// Append the delta only where it continues the saved output.
    fn save(&self, connection: &Connection) -> Result<()> {
        let (persisted, characters, digest): (i64, i64, String) = connection
            .query_row(
                "SELECT bytes,characters,digest FROM tool_output_summary WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3",
                params![self.exchange_id, self.turn_id, self.tool_id],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
            )
            .context("tool output append has no saved output to extend")?;
        let persisted = usize::try_from(persisted).context("invalid stored byte count")?;
        let characters = usize::try_from(characters).context("invalid stored character count")?;
        ensure!(
            self.offset.checked_add(self.delta.len()) == Some(self.bytes),
            "invalid tool append byte count"
        );
        if persisted > self.offset {
            ensure!(
                persisted >= self.bytes
                    && (persisted != self.bytes || digest == self.digest)
                    && self.matches_committed_range(connection)?,
                "tool output append conflicts with a committed byte range"
            );
            return Ok(());
        }
        ensure!(
            persisted == self.offset,
            "tool output append does not follow the committed byte offset"
        );
        if self.late {
            let eligible: bool = connection.query_row(
                "SELECT coalesce((SELECT background_running FROM tool_output_owner
                  JOIN exchange_turn_address USING (exchange_id,turn_id)
                  WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3 AND settled=1),0)",
                params![self.exchange_id, self.turn_id, self.tool_id],
                |row| row.get(0),
            )?;
            ensure!(eligible, "completed turn rejects tool events");
        }
        ensure!(
            characters.checked_add(self.delta.chars().count()) == Some(self.characters),
            "invalid tool append character count"
        );
        append_chunks(
            connection,
            &self.exchange_id,
            &self.turn_id,
            &self.tool_id,
            &self.delta,
            self.offset,
            characters,
        )?;
        connection.execute(
            "UPDATE tool_output_summary SET bytes=?4,characters=?5,digest=?6,hash_state=?7 WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3",
            params![
                self.exchange_id,
                self.turn_id,
                self.tool_id,
                i64::try_from(self.bytes)?,
                i64::try_from(self.characters)?,
                self.digest,
                self.hash_state
            ],
        )?;
        Ok(())
    }

    fn matches_committed_range(&self, connection: &Connection) -> Result<bool> {
        let mut lookup = connection.prepare_cached(
            "SELECT byte_offset,output FROM tool_output_chunk
             WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3 AND byte_offset>=?4 AND byte_offset<?5 ORDER BY byte_offset",
        )?;
        let mut rows = lookup.query(params![
            self.exchange_id,
            self.turn_id,
            self.tool_id,
            i64::try_from(self.offset)?,
            i64::try_from(self.bytes)?
        ])?;
        let mut offset = self.offset;
        let mut remainder = self.delta.as_str();
        while let Some(row) = rows.next()? {
            if row.get::<_, i64>(0)? != i64::try_from(offset)? {
                return Ok(false);
            }
            let text: String = row.get(1)?;
            let Some(suffix) = remainder.strip_prefix(&text) else {
                return Ok(false);
            };
            offset += text.len();
            remainder = suffix;
        }
        Ok(remainder.is_empty())
    }
}

fn append_chunks(
    connection: &Connection,
    exchange: &str,
    turn: &str,
    tool: &str,
    text: &str,
    mut bytes: usize,
    mut characters: usize,
) -> Result<()> {
    let mut remaining = text;
    while !remaining.is_empty() {
        let mut end = remaining.len().min(16384);
        while !remaining.is_char_boundary(end) {
            end -= 1;
        }
        let chunk = &remaining[..end];
        let count = chunk.chars().count();
        connection.execute(
            "INSERT INTO tool_output_chunk VALUES(?1,?2,?3,?4,?5)",
            params![exchange, turn, tool, bytes as i64, chunk],
        )?;
        connection.execute(
            "INSERT INTO tool_output_position VALUES(?1,?2,?3,?4,?5,?6)",
            params![
                exchange,
                turn,
                tool,
                bytes as i64,
                characters as i64,
                count as i64
            ],
        )?;
        bytes += end;
        characters += count;
        remaining = &remaining[end..];
    }
    Ok(())
}

fn save_summary(
    connection: &Connection,
    exchange: &str,
    turn: &str,
    tool: &str,
    output: &crate::turn::ToolOutputText,
) -> Result<()> {
    connection.execute("INSERT INTO tool_output_summary VALUES(?1,?2,?3,?4,?5,?6,?7) ON CONFLICT(exchange_id,turn_id,tool_id) DO UPDATE SET bytes=excluded.bytes,characters=excluded.characters,digest=excluded.digest,hash_state=excluded.hash_state",params![exchange,turn,tool,output.len() as i64,output.characters() as i64,output.digest(),output.hash_state()])?;
    Ok(())
}

fn replace(
    connection: &Connection,
    exchange: &str,
    turn: &str,
    tool: &str,
    output: &crate::turn::ToolOutputText,
) -> Result<()> {
    connection.execute(
        "DELETE FROM tool_output_chunk WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3",
        params![exchange, turn, tool],
    )?;
    connection.execute(
        "DELETE FROM tool_output_position WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3",
        params![exchange, turn, tool],
    )?;
    append_chunks(connection, exchange, turn, tool, output, 0, 0)?;
    save_summary(connection, exchange, turn, tool, output)?;
    Ok(())
}

pub(super) fn encode(exchange: &Exchange) -> Result<String> {
    super::encode(&exchange.history_metadata())
}

pub(super) fn synchronize(connection: &Connection, exchange: &Exchange) -> Result<()> {
    let mut statement = connection.prepare("SELECT o.turn_id,o.tool_id,s.digest FROM tool_output_owner o LEFT JOIN tool_output_summary s USING(exchange_id,turn_id,tool_id) WHERE o.exchange_id=?1")?;
    let mut previous = statement
        .query_map([&exchange.id], |row| {
            Ok((
                (row.get::<_, String>(0)?, row.get::<_, String>(1)?),
                row.get::<_, Option<String>>(2)?,
            ))
        })?
        .collect::<rusqlite::Result<std::collections::HashMap<_, _>>>()?;
    for (turn_id, tool, execution) in exchange.tool_history_records() {
        let stored = previous.remove(&(turn_id.to_owned(), tool.id.clone()));
        save_owner(
            connection,
            &exchange.id,
            turn_id,
            tool,
            execution,
            tool_active(exchange, turn_id, &tool.id),
        )?;
        if stored.flatten().as_deref() != Some(tool.output.digest()) {
            replace(connection, &exchange.id, turn_id, &tool.id, &tool.output)?;
        }
    }
    for ((turn, tool), _) in previous {
        connection.execute(
            "DELETE FROM tool_output_chunk WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3",
            params![exchange.id, turn, tool],
        )?;
        connection.execute(
            "DELETE FROM tool_output_owner WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3",
            params![exchange.id, turn, tool],
        )?;
    }
    timing::save(connection, exchange)
}

/// Persist recovery's tool lifecycle changes while retaining their committed output.
pub(super) fn recover_tool_owners(connection: &Connection, exchange: &Exchange) -> Result<()> {
    for (turn_id, tool, execution) in exchange.tool_history_records() {
        save_owner(
            connection,
            &exchange.id,
            turn_id,
            tool,
            execution,
            tool_active(exchange, turn_id, &tool.id),
        )?;
    }
    timing::save(connection, exchange)
}

fn check_tool_metadata_predecessor(
    connection: &Connection,
    exchange_id: &str,
    turn_id: &str,
    tool_id: &str,
    change: &crate::turn::ToolMetadataChange,
) -> Result<()> {
    let (projection, execution): (String, String) = connection.query_row(
        "SELECT projection,execution FROM tool_output_owner
         WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3",
        params![exchange_id, turn_id, tool_id],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    ensure!(
        change.matches(&super::decode(&projection)?, &super::decode(&execution)?),
        "tool metadata disagrees with its committed predecessor"
    );
    Ok(())
}

fn tool_active(exchange: &Exchange, turn_id: &str, tool_id: &str) -> bool {
    let blocker = crate::exchange::ExchangeMetrics::tool_blocker_id(turn_id, tool_id);
    exchange.metrics.tool_is_active(&blocker)
}

/// Create a tool's durable execution and output stream at admission.
pub(super) fn insert_admitted(
    connection: &Connection,
    exchange: &Exchange,
    turn: &str,
    tool: &crate::turn::ToolCall,
    execution: &crate::turn::ToolExecution,
) -> Result<()> {
    ensure!(tool.output.len() == 0, "admitted tool already has output");
    save_owner(
        connection,
        &exchange.id,
        turn,
        tool,
        execution,
        tool_active(exchange, turn, &tool.id),
    )?;
    save_summary(connection, &exchange.id, turn, &tool.id, &tool.output)?;
    timing::save(connection, exchange)
}

fn save_owner(
    connection: &Connection,
    exchange_id: &str,
    turn_id: &str,
    tool: &crate::turn::ToolCall,
    execution: &crate::turn::ToolExecution,
    timing_active: bool,
) -> Result<()> {
    connection.execute(
        "INSERT INTO tool_output_owner VALUES(?1,?2,?3,?4,?5,?6,?7)
         ON CONFLICT(exchange_id,turn_id,tool_id) DO UPDATE SET
             background_running=excluded.background_running,projection=excluded.projection,
             execution=excluded.execution,timing_active=excluded.timing_active
         WHERE background_running<>excluded.background_running OR projection<>excluded.projection
            OR execution<>excluded.execution OR timing_active<>excluded.timing_active",
        params![
            exchange_id,
            turn_id,
            tool.id,
            execution.is_running_background(tool),
            super::encode(&tool.history_metadata())?,
            super::encode(execution)?,
            timing_active
        ],
    )?;
    Ok(())
}

/// Commit only changed tool lifecycles and released occupancy from a validated turn.
pub(super) fn settle_turn_tools(
    connection: &Connection,
    exchange_id: &str,
    turn: &crate::turn::TurnCompletion,
    tool_finishes: &[crate::turn::ToolTurnFinish],
    tool_blockers: &[String],
    elapsed_ms: u64,
) -> Result<()> {
    use crate::turn::{ToolCall, ToolExecution};

    let turn_id = &turn.turn_id;
    for finish in tool_finishes {
        ensure!(
            finish.call.turn == turn.address,
            "terminal tool changed its turn owner"
        );
        let (projection, record, active): (String, String, bool) = connection
            .query_row(
                "SELECT projection,execution,timing_active FROM tool_output_owner
             WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3",
                params![exchange_id, turn_id, finish.call.item_id.as_str()],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
            )
            .context("terminal tool has no durable owner")?;
        let mut tool: ToolCall = super::decode(&projection)?;
        let mut execution: ToolExecution = super::decode(&record)?;
        ensure!(
            finish.can_apply(&tool, &execution),
            "stored terminal tool changed predecessor"
        );
        finish.apply(&mut tool, &mut execution);
        save_owner(connection, exchange_id, turn_id, &tool, &execution, active)?;
    }
    for id in tool_blockers {
        let updated = connection.execute(
            "UPDATE tool_output_owner SET timing_active=0
             WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3 AND timing_active=1",
            params![exchange_id, turn_id, id],
        )?;
        ensure!(updated == 1, "terminal tool has no active durable blocker");
    }
    let timing: String = connection
        .query_row(
            "SELECT payload FROM exchange_tool_timing WHERE exchange_id=?1",
            [exchange_id],
            |row| row.get(0),
        )
        .context("terminal turn has no durable exchange timing")?;
    timing::release_tools(
        connection,
        exchange_id,
        &timing,
        tool_blockers.len(),
        elapsed_ms,
    )
}

/// Prepare the lifecycles and blockers affected by a late terminal receipt without loading output.
pub(super) fn prepare_settled_turn_tools(
    connection: &Connection,
    exchange_id: &str,
    turn: &crate::turn::TurnCompletion,
    clock: &ToolClock,
) -> Result<(Vec<crate::turn::ToolTurnFinish>, Vec<String>)> {
    use crate::turn::{ToolCall, ToolExecution, ToolTurnFinish, TurnOutcome};

    let result = turn.completed.result();
    let keeps_background = matches!(result.outcome(), TurnOutcome::Completed { .. });
    let instant = clock.instant(result.completed_at_ms());
    let mut statement = connection.prepare_cached(
        "SELECT tool_id,projection,execution,timing_active,background_running
         FROM tool_output_owner WHERE exchange_id=?1 AND turn_id=?2
           AND (timing_active OR (json_extract(projection,'$.state')='running'
                                  AND NOT (background_running AND ?3)))",
    )?;
    let mut rows = statement.query(params![exchange_id, turn.turn_id, keeps_background])?;
    let mut finishes = Vec::new();
    let mut blockers = Vec::new();
    while let Some(row) = rows.next()? {
        let id: String = row.get(0)?;
        let tool: ToolCall = super::decode(row.get_ref(1)?.as_str()?)?;
        let execution: ToolExecution = super::decode(row.get_ref(2)?.as_str()?)?;
        ensure!(
            tool.id == id
                && execution.address == turn.address
                && execution.item_id.as_str() == id
                && execution.is_running_background(&tool) == row.get::<_, bool>(4)?,
            "settled terminal tool disagrees with its original owner"
        );
        if let Some(finish) = ToolTurnFinish::prepare(&tool, &execution, result.outcome(), instant)
        {
            finishes.push(finish);
        }
        if row.get::<_, bool>(3)? {
            blockers.push(id);
        }
    }
    Ok((finishes, blockers))
}

/// Close occupancy while retaining each background tool's execution and output owner.
pub(super) fn settle_exchange_activity(
    connection: &Connection,
    exchange: &Exchange,
    settlement: &crate::exchange::CheckpointSettlement<'_>,
) -> Result<()> {
    timing::verify_settlement_predecessor(connection, exchange, settlement)?;
    let mut statement = connection.prepare_cached(
        "UPDATE tool_output_owner SET timing_active=0
         WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3
           AND timing_active=1 AND background_running=1",
    )?;
    for (turn, item) in &settlement.active_tool {
        let updated = statement.execute(params![exchange.id, turn, item.as_str()])?;
        ensure!(
            updated == 1,
            "checkpoint tool changed its durable occupancy"
        );
    }
    timing::save(connection, exchange)
}

/// Resolve tool references while the caller's SQLite snapshot remains open.
pub(super) fn hydrate_metadata(connection: &Connection, value: &mut Value) -> Result<()> {
    if value["tool_output_format"] != 3 {
        return Ok(());
    }
    let exchange = value["id"]
        .as_str()
        .context("stored exchange has no identity")?
        .to_owned();
    let mut lookup = connection.prepare_cached(
        "SELECT projection,execution,timing_active FROM tool_output_owner WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3",
    )?;
    let mut activity = BTreeSet::new();
    for entry in value
        .get_mut("entry")
        .and_then(Value::as_array_mut)
        .into_iter()
        .flatten()
    {
        if entry["kind"] != "commentary" {
            continue;
        }
        for group in entry["commentary"]["tool"]
            .as_array_mut()
            .context("stored commentary has no tool groups")?
        {
            let turn = group["turn_id"]
                .as_str()
                .context("tool group has no turn")?;
            let mut item = serde_json::Map::new();
            let mut execution = serde_json::Map::new();
            for id in group["store"]["order"]
                .as_array()
                .context("tool group has no order")?
            {
                let id = id
                    .as_str()
                    .context("tool group has an invalid item identity")?;
                let (tool_payload, native_payload, active): (String, String, bool) = lookup
                    .query_row(params![exchange, turn, id], |row| {
                        Ok((row.get(0)?, row.get(1)?, row.get(2)?))
                    })
                    .with_context(|| format!("tool group references missing tool {id}"))?;
                item.insert(id.to_owned(), super::decode(&tool_payload)?);
                execution.insert(id.to_owned(), super::decode(&native_payload)?);
                if active {
                    activity.insert(crate::exchange::ExchangeMetrics::tool_blocker_id(turn, id));
                }
            }
            group["store"]["item"] = Value::Object(item);
            group["store"]["execution"] = Value::Object(execution);
        }
    }
    timing::hydrate(connection, &exchange, value, activity)
}

fn read(connection: &Connection, exchange: &str, turn: &str, tool: &str) -> Result<String> {
    let mut statement = connection.prepare("SELECT byte_offset,output FROM tool_output_chunk WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3 ORDER BY byte_offset")?;
    let mut output = String::new();
    for row in statement.query_map(params![exchange, turn, tool], |row| {
        Ok((row.get::<_, i64>(0)?, row.get::<_, String>(1)?))
    })? {
        let (offset, chunk) = row?;
        ensure!(
            offset >= 0 && offset as usize == output.len(),
            "stored tool output has a discontinuous byte offset"
        );
        output.push_str(&chunk);
    }
    Ok(output)
}

impl SqliteStore {
    /// Commit authoritative output after its accepted prefix without rewriting other tools.
    pub(crate) fn save_tool_output_replacement(
        &mut self,
        exchange: &Exchange,
        replacement: &crate::exchange::ToolOutputReplacement,
    ) -> Result<()> {
        self.save_tool_replacement(exchange, replacement, None)
    }

    /// Commit authoritative tool output and its first checklist attribution together.
    pub(crate) fn save_checklist_tool_replacement(
        &mut self,
        exchange: &Exchange,
        replacement: &crate::exchange::ToolOutputReplacement,
        attribution: &crate::exchange::ChecklistAttribution,
    ) -> Result<()> {
        ensure!(
            replacement.call == attribution.call,
            "checklist attribution changed tool owner"
        );
        self.save_tool_replacement(exchange, replacement, Some(attribution))
    }

    fn save_tool_replacement(
        &mut self,
        exchange: &Exchange,
        replacement: &crate::exchange::ToolOutputReplacement,
        checklist: Option<&crate::exchange::ChecklistAttribution>,
    ) -> Result<()> {
        ensure!(
            exchange.output_store.is_none(),
            "tool output replacement requires canonical bytes"
        );
        if self.uses_event_history() {
            self.settle_write_behind();
            if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
                return Err(failure.into());
            }
            return self.event_save_tool_replacement(exchange, replacement, checklist);
        }
        let (turn_id, tool, _) = exchange
            .tool_history_record(&replacement.call)
            .context("accepted output replacement has no canonical tool")?;
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let address = &replacement.call.turn;
        let (bytes, digest): (i64, String) = transaction.query_row(
            "SELECT summary.bytes,summary.digest
             FROM exchange_turn_address AS owner
             JOIN tool_output_owner AS tool USING(exchange_id,turn_id)
             JOIN tool_output_summary AS summary USING(exchange_id,turn_id,tool_id)
             WHERE owner.exchange_id=?1 AND owner.turn_id=?2 AND tool.tool_id=?3
               AND owner.session_id=?4 AND owner.agent_id=?5
               AND owner.invocation_thread=?6 AND owner.invocation_exchange=?7 AND owner.invocation_turn=?8
               AND owner.native_thread=?9 AND owner.native_turn=?10
               AND (NOT owner.settled OR tool.background_running)",
            params![exchange.id, turn_id, tool.id, exchange.session_id, exchange.agent_id,
                address.scope.thread_id.as_str(), address.scope.exchange_id.as_str(),
                address.scope.turn_id.as_str(), address.thread_id.as_str(), address.turn_id.as_str()],
            |row| Ok((row.get(0)?, row.get(1)?)),
        ).context("tool output replacement has no durable eligible owner")?;
        let bytes = usize::try_from(bytes).context("invalid stored tool byte count")?;
        if bytes != tool.output.len() || digest != tool.output.digest() {
            ensure!(
                bytes == replacement.preceding_bytes && digest == replacement.preceding_digest,
                "tool output replacement conflicts with its committed prefix"
            );
            replace(&transaction, &exchange.id, turn_id, &tool.id, &tool.output)?;
        }
        super::history_order::advance_observed_elapsed(
            &transaction,
            &exchange.id,
            exchange.metrics.observed_elapsed_ms,
        )?;
        if let Some(attribution) = checklist {
            super::history_checklist::write_attribution(&transaction, exchange, attribution)?;
        }
        transaction.commit()?;
        self.late_tool_output.get_mut().remove(&replacement.call);
        Ok(())
    }

    /// Persist a pause of an already committed exchange without rewriting its history.
    pub(crate) fn save_paused_exchange_clock(
        &mut self,
        exchange: &Exchange,
        now_ms: i64,
    ) -> Result<()> {
        ensure!(
            exchange.execution_started_at_ms().is_none(),
            "exchange clock is still running"
        );
        if self.uses_event_history() {
            return self.save_event_exchange_clock(exchange, now_ms);
        }
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let changes = self.connection.execute(
            "UPDATE exchange_tool_timing SET clock=?2 WHERE exchange_id=?1
              AND EXISTS(SELECT 1 FROM exchange_record WHERE id=?1 AND session_id=?3 AND agent_id=?4)",
            params![
                exchange.id,
                timing::encode_clock(exchange)?,
                exchange.session_id,
                exchange.agent_id,
            ],
        )?;
        ensure!(changes == 1, "paused exchange clock has no durable owner");
        Ok(())
    }

    /// Commit only answer wait membership and its clock and occupancy changes.
    pub(crate) fn save_question_waits(
        &mut self,
        exchange: &Exchange,
        previous_clock: crate::exchange::ExchangeClock,
        previous_questions: &[String],
        previous_blockers: usize,
    ) -> Result<()> {
        if self.uses_event_history() {
            return self.save_event_question_waits(
                exchange,
                previous_clock,
                previous_questions,
                previous_blockers,
            );
        }
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        timing::verify_wait_predecessor(
            &transaction,
            exchange,
            previous_clock,
            previous_blockers,
            None,
        )?;
        let params = params![exchange.id, exchange.session_id, exchange.agent_id];
        let members: String = transaction
            .query_row(
                "SELECT json_extract(payload,'$.metrics.blocker') FROM exchange_record
             WHERE id=?1 AND session_id=?2 AND agent_id=?3",
                params,
                |row| row.get(0),
            )
            .context("question wait has no durable owner")?;
        let mut blockers: BTreeSet<String> = super::decode(&members)?;
        let prefix = crate::exchange::UserWait::Answer.prefix();
        ensure!(
            blockers
                .iter()
                .filter_map(|id| id.strip_prefix(prefix))
                .eq(previous_questions.iter().map(String::as_str)),
            "durable question wait membership changed"
        );
        blockers.retain(|id| !id.starts_with(prefix));
        blockers.extend(
            exchange
                .metrics
                .awaited_questions()
                .map(|question| crate::exchange::UserWait::Answer.blocker(question)),
        );
        let updated = transaction.execute(
            "UPDATE exchange_record SET payload=json_set(payload,'$.metrics.blocker',json(?4))
             WHERE id=?1 AND session_id=?2 AND agent_id=?3",
            params![
                exchange.id,
                exchange.session_id,
                exchange.agent_id,
                super::encode(&blockers)?
            ],
        )?;
        ensure!(updated == 1, "question wait lost its durable owner");
        timing::save(&transaction, exchange)?;
        transaction.commit()?;
        Ok(())
    }

    /// Commit an approval receipt and its wait membership with the same timing record.
    pub(crate) fn save_approval_observation(
        &mut self,
        exchange: &Exchange,
        event: &crate::provider::PermissionApprovalEvent,
        previous: &crate::exchange::ApprovalObservationEdit,
    ) -> Result<()> {
        if self.uses_event_history() {
            return self.save_event_approval_wait(exchange, event, previous);
        }
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        timing::verify_wait_predecessor(
            &transaction,
            exchange,
            previous.clock,
            previous.wait.blocker_count,
            Some((
                previous.wait.blocked_duration_ms,
                previous.wait.blocked_started_ms,
            )),
        )?;
        let prior_event = previous
            .terminal_count
            .checked_sub(1)
            .and_then(|index| exchange.approval_resolution.get(index))
            .map(super::encode)
            .transpose()?;
        let members: String = transaction
            .query_row(
                "SELECT json_extract(payload,'$.metrics.blocker') FROM exchange_record
             WHERE id=?1 AND session_id=?2 AND agent_id=?3 AND ordinal=?4
               AND json_extract(payload,'$.state')=json_extract(?5,'$')
               AND json_type(payload,'$.approval_resolution')='array'
               AND json_array_length(payload,'$.approval_resolution')=?6
               AND json_extract(payload,'$.approval_resolution[#-1]') IS json_extract(?7,'$')",
                params![
                    exchange.id,
                    exchange.session_id,
                    exchange.agent_id,
                    i64::try_from(exchange.ordinal)?,
                    super::encode(&exchange.state())?,
                    i64::try_from(previous.terminal_count)?,
                    prior_event
                ],
                |row| row.get(0),
            )
            .context("approval wait lost its durable exchange predecessor")?;
        let mut blockers: BTreeSet<String> = super::decode(&members)?;
        let blocker = crate::exchange::UserWait::Approval.blocker(event.request_id().as_str());
        ensure!(
            blockers.contains(&blocker) == previous.wait.waiting,
            "durable approval wait membership changed"
        );
        let terminal = if event.is_requested() {
            blockers.insert(blocker);
            None
        } else {
            blockers.remove(&blocker);
            Some(super::encode(event)?)
        };
        let updated = transaction.execute(
            "UPDATE exchange_record SET payload=json_set(
                CASE WHEN ?3 IS NULL THEN payload
                     ELSE json_insert(payload,'$.approval_resolution[#]',json(?3)) END,
                '$.metrics.blocker',json(?2))
             WHERE id=?1",
            params![exchange.id, super::encode(&blockers)?, terminal],
        )?;
        ensure!(updated == 1, "approval wait lost its durable exchange");
        timing::save(&transaction, exchange)?;
        transaction.commit()?;
        Ok(())
    }

    /// Commit the parent exchange's child-wait membership and occupancy.
    pub(crate) fn save_agent_wait(
        &mut self,
        exchange: &Exchange,
        previous: crate::exchange::WaitBlockerState,
    ) -> Result<()> {
        if self.uses_event_history() {
            return self.save_event_agent_wait(exchange, previous);
        }
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        timing::verify_wait_predecessor(
            &transaction,
            exchange,
            exchange.clock,
            previous.blocker_count,
            Some((previous.blocked_duration_ms, previous.blocked_started_ms)),
        )?;
        let members: String = transaction
            .query_row(
                "SELECT json_extract(payload,'$.metrics.blocker') FROM exchange_record
             WHERE id=?1 AND session_id=?2 AND agent_id=?3 AND ordinal=?4
                AND json_extract(payload,'$.state')=json_extract(?5,'$')",
                params![
                    exchange.id,
                    exchange.session_id,
                    exchange.agent_id,
                    i64::try_from(exchange.ordinal)?,
                    super::encode(&exchange.state())?
                ],
                |row| row.get(0),
            )
            .context("child wait has no durable parent exchange")?;
        let mut blockers: BTreeSet<String> = super::decode(&members)?;
        ensure!(
            blockers.contains("agent_wait") == previous.waiting,
            "durable child wait membership changed"
        );
        if exchange.metrics.waiting_for_agent() {
            blockers.insert("agent_wait".to_owned());
        } else {
            blockers.remove("agent_wait");
        }
        let updated = transaction.execute(
            "UPDATE exchange_record SET payload=json_set(payload,'$.metrics.blocker',json(?2))
             WHERE id=?1",
            params![exchange.id, super::encode(&blockers)?],
        )?;
        ensure!(updated == 1, "child wait lost its durable parent exchange");
        timing::save(&transaction, exchange)?;
        transaction.commit()?;
        Ok(())
    }

    /// Change the collection label at its durable predecessor without rewriting turn history.
    pub(crate) fn save_exchange_collection(
        &mut self,
        exchange: &Exchange,
        next: Option<crate::exchange::ExchangeCollection>,
        now_ms: i64,
    ) -> Result<()> {
        if self.uses_event_history() {
            return self.save_event_exchange_collection(exchange, next, now_ms);
        }
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let changes = self.connection.execute(
            "UPDATE exchange_tool_timing
             SET clock=json_set(clock,'$.collection',json(?5))
             WHERE exchange_id=?1
               AND json_extract(clock,'$.collection') IS json_extract(?4,'$')
               AND EXISTS(SELECT 1 FROM exchange_record WHERE id=?1 AND session_id=?2 AND agent_id=?3)",
            params![
                exchange.id, exchange.session_id, exchange.agent_id,
                super::encode(&exchange.collection)?, super::encode(&next)?,
            ],
        )?;
        ensure!(
            changes == 1,
            "durable exchange collection changed before acknowledgement"
        );
        Ok(())
    }

    /// Commit one existing tool and its occupancy without rewriting the exchange header.
    pub(crate) fn save_tool_lifecycle(
        &mut self,
        exchange: &Exchange,
        update: &crate::exchange::ToolLifecycleUpdate,
    ) -> Result<()> {
        ensure!(
            update.updates_existing_tool(),
            "tool lifecycle requires an existing tool owner"
        );
        self.save_existing_tool(exchange, &update.call, None, None)
    }

    /// Commit metadata for an existing tool and attach its first checklist attribution.
    pub(crate) fn save_checklist_tool_metadata(
        &mut self,
        exchange: &Exchange,
        attribution: &crate::exchange::ChecklistAttribution,
    ) -> Result<()> {
        self.save_existing_tool(exchange, &attribution.call, Some(attribution), None)
    }

    /// Commit the addressed metadata fields without resynchronizing exchange history.
    pub(crate) fn save_tool_metadata(
        &mut self,
        exchange: &Exchange,
        update: &crate::exchange::ToolMetadataUpdate,
        checklist: Option<&crate::exchange::ChecklistAttribution>,
    ) -> Result<()> {
        ensure!(
            checklist.is_none_or(|attribution| attribution.call == update.call),
            "checklist metadata crosses tool ownership"
        );
        self.save_existing_tool(exchange, &update.call, checklist, Some(&update.change))
    }

    fn save_existing_tool(
        &mut self,
        exchange: &Exchange,
        call: &crate::turn::ToolAddress,
        checklist: Option<&crate::exchange::ChecklistAttribution>,
        metadata: Option<&crate::turn::ToolMetadataChange>,
    ) -> Result<()> {
        ensure!(
            exchange.output_store.is_none(),
            "tool lifecycle requires canonical output"
        );
        if self.uses_event_history() {
            self.settle_write_behind();
            if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
                return Err(failure.into());
            }
            return self.event_save_existing_tool(exchange, call, metadata, checklist);
        }
        let (turn_id, tool, execution) = exchange
            .tool_history_record(call)
            .context("accepted tool lifecycle has no canonical tool")?;
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let address = &call.turn;
        let digest: String = transaction.query_row(
            "SELECT summary.digest
             FROM exchange_turn_address AS owner
             JOIN tool_output_summary AS summary USING(exchange_id,turn_id)
             WHERE exchange_id=?1 AND turn_id=?2 AND summary.tool_id=?3
               AND owner.session_id=?4 AND owner.agent_id=?5
               AND owner.invocation_thread=?6 AND owner.invocation_exchange=?7 AND owner.invocation_turn=?8
               AND owner.native_thread=?9 AND owner.native_turn=?10",
            params![exchange.id, turn_id, tool.id, exchange.session_id, exchange.agent_id,
                address.scope.thread_id.as_str(), address.scope.exchange_id.as_str(),
                address.scope.turn_id.as_str(), address.thread_id.as_str(), address.turn_id.as_str()],
            |row| row.get(0),
        ).context("tool lifecycle has no durable owner")?;
        if let Some(change) = metadata {
            ensure!(
                digest == tool.output.digest(),
                "tool metadata changed its committed output prefix"
            );
            if !matches!(
                change,
                crate::turn::ToolMetadataChange::InputAppended { .. }
            ) {
                check_tool_metadata_predecessor(
                    &transaction,
                    &exchange.id,
                    turn_id,
                    &tool.id,
                    change,
                )?;
            }
        }
        if checklist.is_some() {
            let previous: Option<String> = transaction.query_row(
                "SELECT json_extract(projection,'$.checklist_item_id') FROM tool_output_owner
                 WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3",
                params![exchange.id, turn_id, tool.id],
                |row| row.get(0),
            )?;
            ensure!(
                previous.is_none(),
                "tool checklist attribution changed its committed predecessor"
            );
        }
        if let Some(crate::turn::ToolMetadataChange::InputAppended { bytes }) = metadata {
            let delta = execution
                .input
                .get(*bytes..)
                .context("tool input no longer has the accepted prefix")?;
            let updated = transaction.execute(
                "UPDATE tool_output_owner SET execution=json_set(execution,'$.input',json_extract(execution,'$.input') || ?4)
                 WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3
                   AND length(CAST(json_extract(execution,'$.input') AS BLOB))=?5",
                params![exchange.id, turn_id, tool.id, delta, i64::try_from(*bytes)?],
            )?;
            ensure!(
                updated == 1,
                "tool metadata disagrees with its committed predecessor"
            );
        } else {
            save_owner(
                &transaction,
                &exchange.id,
                turn_id,
                tool,
                execution,
                tool_active(exchange, turn_id, &tool.id),
            )?;
        }
        if digest != tool.output.digest() {
            ensure!(
                execution.has_output_snapshot(),
                "tool lifecycle changed its committed output prefix"
            );
            replace(&transaction, &exchange.id, turn_id, &tool.id, &tool.output)?;
        }
        if metadata.is_some() {
            super::history_order::advance_observed_elapsed(
                &transaction,
                &exchange.id,
                exchange.metrics.observed_elapsed_ms,
            )?;
        } else {
            timing::save(&transaction, exchange)?;
        }
        if let Some(attribution) = checklist {
            super::history_checklist::write_attribution(&transaction, exchange, attribution)?;
        }
        transaction.commit()?;
        self.late_tool_output.get_mut().remove(call);
        Ok(())
    }

    /// Forget cached stream state before a structural write changes its original owner.
    pub(super) fn retire_late_tool_streams(&mut self, exchange_id: &str) {
        self.late_tool_output
            .get_mut()
            .retain(|_, stream| stream.exchange_id != exchange_id);
    }

    /// Commit one historical tool's metadata or completion through its original owner.
    pub(crate) fn update_settled_tool(
        &mut self,
        session_id: &str,
        call: crate::turn::ToolAddress,
        event: &forge_provider_api::ItemEvent,
        now_ms: i64,
    ) -> Result<SettledToolUpdate> {
        if self.uses_event_history() {
            self.settle_write_behind();
            if let Some(failure) = self.write_behind_failure(session_id) {
                return Err(failure.into());
            }
            return self.event_update_settled_tool(session_id, call, event, now_ms);
        }
        use crate::provider::ScopeOwner;
        let address = &call.turn;
        let owner = address.scope.owner();
        ensure!(
            owner.session_id().as_str() == session_id,
            "tool update crosses original session"
        );
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let resolved = transaction.query_row(
            "SELECT origin.exchange_id,origin.turn_id,origin.settled,
                    tool.projection,tool.execution,summary.digest,tool.timing_active,
                    timing.clock,timing.payload,tool.background_running
             FROM exchange_turn_address AS origin
             LEFT JOIN tool_output_owner AS tool ON tool.exchange_id=origin.exchange_id AND tool.turn_id=origin.turn_id AND tool.tool_id=?8
             LEFT JOIN tool_output_summary AS summary ON summary.exchange_id=tool.exchange_id AND summary.turn_id=tool.turn_id AND summary.tool_id=tool.tool_id
             LEFT JOIN exchange_tool_timing AS timing ON timing.exchange_id=origin.exchange_id
             WHERE origin.session_id=?1 AND origin.agent_id=?2 AND origin.invocation_thread=?3
               AND origin.invocation_exchange=?4 AND origin.invocation_turn=?5 AND origin.native_thread=?6 AND origin.native_turn=?7",
            params![session_id, owner.agent_id().as_str(), address.scope.thread_id.as_str(),
                address.scope.exchange_id.as_str(), address.scope.turn_id.as_str(),
                address.thread_id.as_str(), address.turn_id.as_str(), call.item_id.as_str()],
            |row| {
                let tool = match row.get::<_, Option<String>>(3)? {
                    Some(projection) => Some(StoredBackgroundTool {
                        projection,
                        execution: row.get(4)?,
                        digest: row.get(5)?,
                        active: row.get(6)?,
                        clock: row.get(7)?,
                        timing: row.get(8)?,
                        background_running: row.get(9)?,
                    }),
                    None => None,
                };
                Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?, row.get::<_, bool>(2)?, tool))
            },
        ).optional()?;
        let Some((exchange_id, turn_id, settled, stored)) = resolved else {
            return Ok(SettledToolUpdate::Ignored);
        };
        if !settled {
            return Ok(SettledToolUpdate::Unresolved);
        }
        let Some(stored) = stored else {
            ensure!(
                matches!(event, forge_provider_api::ItemEvent::Completed(_)),
                "completed turn rejects tool events"
            );
            return Ok(SettledToolUpdate::Ignored);
        };
        let clock: ToolClock =
            super::decode(stored.clock.as_deref().context("tool owner has no clock")?)?;
        let digest = stored.digest.context("tool owner has no output summary")?;
        let mut tool: crate::turn::ToolCall = super::decode(&stored.projection)?;
        let mut execution: crate::turn::ToolExecution = super::decode(&stored.execution)?;
        ensure!(
            stored.background_running == execution.is_running_background(&tool),
            "stored background tool lifetime disagrees with its execution"
        );
        if !execution.record_settled(&mut tool, &call, event, clock.instant(now_ms))? {
            return Ok(SettledToolUpdate::Ignored);
        }
        let running = execution.is_running_background(&tool);
        save_owner(
            &transaction,
            &exchange_id,
            &turn_id,
            &tool,
            &execution,
            running,
        )?;
        if execution.has_output_snapshot() && digest != tool.output.digest() {
            replace(&transaction, &exchange_id, &turn_id, &tool.id, &tool.output)?;
        }
        let timing = stored
            .timing
            .as_deref()
            .context("tool owner has no timing")?;
        let elapsed_ms = if running {
            let elapsed_ms = clock.elapsed(now_ms);
            timing::activate_background_tool(
                &transaction,
                &exchange_id,
                timing,
                stored.active,
                elapsed_ms,
            )?;
            elapsed_ms
        } else {
            timing::complete(
                &transaction,
                &exchange_id,
                timing,
                &clock,
                stored.active,
                now_ms,
            )?
        };
        transaction.commit()?;
        if !running {
            self.late_tool_output.get_mut().remove(&call);
        }
        Ok(SettledToolUpdate::Updated {
            exchange_id,
            record: Box::new(CommittedBackgroundTool {
                call,
                tool,
                execution,
                elapsed_ms,
            }),
        })
    }

    /// Apply output to its original certified background item without loading an exchange.
    pub(crate) fn append_settled_tool_output(
        &self,
        session_id: &str,
        call: crate::turn::ToolAddress,
        delta: &str,
    ) -> Result<SettledToolAppend> {
        if self.uses_event_history() {
            return self.event_append_settled_tool(session_id, call, delta);
        }
        use crate::provider::ScopeOwner;
        let address = &call.turn;
        let owner = address.scope.owner();
        ensure!(
            owner.session_id().as_str() == session_id,
            "tool output crosses original session"
        );
        let mut streams = self.late_tool_output.borrow_mut();
        if !streams.contains_key(&call) {
            match settled_stream_owner(&self.connection, session_id, &call)? {
                SettledStreamOwner::Unresolved => return Ok(SettledToolAppend::Unresolved),
                SettledStreamOwner::Ignored => return Ok(SettledToolAppend::Ignored),
                SettledStreamOwner::Running { stream, .. } => {
                    streams.insert(call.clone(), stream);
                }
            }
        }
        if delta.is_empty() {
            return Ok(SettledToolAppend::Ignored);
        }
        let stream = streams.get_mut(&call).expect("resolved tool output");
        let (hash_state, digest) =
            crate::turn::ToolOutputText::extend_digest(&stream.hash_state, delta)?;
        let offset = stream.bytes;
        let bytes = offset
            .checked_add(delta.len())
            .context("tool output byte count overflow")?;
        let characters = stream
            .characters
            .checked_add(delta.chars().count())
            .context("tool output character count overflow")?;
        let append = ToolOutputAppend {
            exchange_id: stream.exchange_id.clone(),
            turn_id: stream.turn_id.clone(),
            tool_id: call.item_id.as_str().to_owned(),
            offset,
            bytes,
            characters,
            delta: delta.to_owned(),
            hash_state: hash_state.clone(),
            digest: digest.clone(),
            late: true,
        };
        let ticket = self.connection.writer(&self.data_root)?.enqueue(
            super::writer::WriteScope::Session(session_id.to_owned()),
            move |transaction| append.save(transaction),
        )?;
        self.connection.retain(ticket);
        stream.bytes = bytes;
        stream.characters = characters;
        stream.hash_state = hash_state.clone();
        Ok(SettledToolAppend::Appended {
            exchange_id: stream.exchange_id.clone(),
            output: crate::exchange::ToolOutputAppend {
                call,
                turn_id: stream.turn_id.clone(),
                offset,
                bytes,
                characters,
                delta: delta.to_owned(),
                digest,
                hash_state,
            },
        })
    }

    /// Replace a certified historical stream after its queued append prefix has committed.
    pub(crate) fn replace_settled_tool_output(
        &mut self,
        session_id: &str,
        call: &crate::turn::ToolAddress,
        text: &str,
    ) -> Result<SettledToolReplacement> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
            return Err(failure.into());
        }
        if self.uses_event_history() {
            return self.event_replace_settled_tool(session_id, call, text);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let (stream, digest) = match settled_stream_owner(&transaction, session_id, call)? {
            SettledStreamOwner::Unresolved => return Ok(SettledToolReplacement::Unresolved),
            SettledStreamOwner::Ignored => return Ok(SettledToolReplacement::Ignored),
            SettledStreamOwner::Running { stream, digest } => (stream, digest),
        };
        let output = crate::turn::ToolOutputText::from(text);
        if stream.bytes == output.len() && digest == output.digest() {
            return Ok(SettledToolReplacement::Ignored);
        }
        replace(
            &transaction,
            &stream.exchange_id,
            &stream.turn_id,
            call.item_id.as_str(),
            &output,
        )?;
        transaction.commit()?;
        self.late_tool_output.get_mut().remove(call);
        Ok(SettledToolReplacement::Replaced {
            exchange_id: stream.exchange_id,
            output,
        })
    }

    pub(crate) fn list_session_agent_exchange_metadata(
        &self,
        session: &str,
        agents: &[crate::agent::Agent],
    ) -> Result<Vec<Exchange>> {
        if agents.is_empty() {
            return Ok(Vec::new());
        }
        if self.uses_event_history() {
            return self.read_snapshot(|| {
                let requested = agents
                    .iter()
                    .filter(|agent| agent.session_id == session && !agent.is_primary())
                    .map(|agent| agent.id.as_str())
                    .collect::<Vec<_>>();
                let mut statement = self.connection.prepare_cached(&format!(
                    "SELECT work.id {INDEXED_DELEGATED_EXCHANGES}
                     AND child.deleted = 0 AND child.id IN (SELECT value FROM json_each(?2))
                     ORDER BY child.id, opened.event_id",
                ))?;
                let ids = statement
                    .query_map(
                        params![session, serde_json::to_string(&requested)?],
                        |row| row.get::<_, String>(0),
                    )?
                    .collect::<rusqlite::Result<Vec<_>>>()?;
                ids.into_iter()
                    .map(|id| {
                        self.load_event_exchange_metadata(&id)?
                            .context("managed assignment lost its exchange metadata")
                    })
                    .collect()
            });
        }
        let mut exchange = self.list_exchange_without_tool_output(
            "SELECT payload FROM exchange_record WHERE session_id=?1 AND agent_id IN (SELECT value FROM json_each(?2)) ORDER BY agent_id,ordinal",
            params![session,serde_json::to_string(&agents.iter().map(|agent|agent.id.as_str()).collect::<Vec<_>>())?],
        )?;
        for item in &mut exchange {
            item.output_store = Some(self.data_root.clone());
        }
        Ok(exchange)
    }
    /// Loads display metadata while leaving every tool-output chunk in SQLite.
    pub(crate) fn list_exchange_metadata(&self, session: &str) -> Result<Vec<Exchange>> {
        if self.uses_event_history() {
            return self.list_event_exchanges(session);
        }
        let mut exchange = self.list_exchange_without_tool_output(
            "SELECT payload FROM exchange_record WHERE session_id=?1 AND agent_id=?2 ORDER BY ordinal",
            params![session, crate::session::HarnessSession::primary_agent_id(session)],
        )?;
        for item in &mut exchange {
            item.output_store = Some(self.data_root.clone());
        }
        Ok(exchange)
    }

    /// Reads one byte window and its committed source length without loading other output.
    pub(crate) fn tool_output_bytes(
        &self,
        exchange: &str,
        turn: &str,
        tool: &str,
        offset: u64,
        limit: u64,
    ) -> Result<(Vec<u8>, u64)> {
        if self.uses_event_history() {
            return self.event_tool_output_bytes(exchange, turn, tool, offset, limit);
        }
        self.read_snapshot(|| {
            let total: i64 = self.connection.query_row(
                "SELECT coalesce((SELECT byte_offset+length(cast(output AS BLOB)) FROM tool_output_chunk WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3 ORDER BY byte_offset DESC LIMIT 1),0)",
                params![exchange,turn,tool], |row| row.get(0),
            )?;
            ensure!(total >= 0, "stored tool output has a negative length");
            let total = total as u64;
            if offset >= total { return Ok((Vec::new(), total)); }
            let mut statement = self.connection.prepare(
                "SELECT byte_offset,substr(cast(output AS BLOB),max(0,?4-byte_offset)+1,min(length(cast(output AS BLOB)),?5-byte_offset)-max(0,?4-byte_offset)) FROM tool_output_chunk WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3 AND byte_offset >= (SELECT byte_offset FROM tool_output_chunk WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3 AND byte_offset<=?4 ORDER BY byte_offset DESC LIMIT 1) AND byte_offset<?5 ORDER BY byte_offset")?;
            let mut output = Vec::new();
            let end = offset.saturating_add(limit).min(total);
            for row in statement.query_map(params![exchange,turn,tool,offset as i64,end as i64], |row| Ok((row.get::<_,i64>(0)?,row.get::<_,Vec<u8>>(1)?)))? {
                let (start, bytes) = row?;
                ensure!(start >= 0 && (start as u64).max(offset) == offset + output.len() as u64, "stored tool output has a discontinuous byte offset");
                output.extend(bytes);
            }
            ensure!(output.len() as u64 == end.saturating_sub(offset), "stored tool output ended before its committed length");
            Ok((output,total))
        })
    }

    /// Reads timeline metadata without hydrating any stored tool output.
    pub(crate) fn load_exchange_metadata(&self, id: &str) -> Result<Option<Exchange>> {
        if self.uses_event_history() {
            return self.load_event_exchange_metadata(id);
        }
        Ok(self
            .list_exchange_without_tool_output(
                "SELECT payload FROM exchange_record WHERE id=?1",
                [id],
            )?
            .pop())
    }

    /// Read one delegated exchange for attribution while leaving tool output deferred.
    pub(crate) fn load_delegated_exchange_metadata(
        &self,
        session_id: &str,
        agent_id: &str,
        exchange_id: &str,
    ) -> Result<Option<Exchange>> {
        if self.uses_event_history() {
            return self.read_snapshot(|| {
                let owned: bool = self
                    .connection
                    .prepare_cached(&format!(
                        "SELECT EXISTS(SELECT 1 {INDEXED_DELEGATED_EXCHANGES}
                     AND child.id = ?2 AND work.id = ?3)",
                    ))?
                    .query_row(params![session_id, agent_id, exchange_id], |row| row.get(0))?;
                if !owned {
                    return Ok(None);
                }
                self.load_event_exchange_metadata(exchange_id)
            });
        }
        Ok(self
            .list_exchange_without_tool_output(
                "SELECT payload FROM exchange_record WHERE id=?1 AND session_id=?2 AND agent_id=?3",
                params![exchange_id, session_id, agent_id],
            )?
            .pop())
    }

    /// Find a root exchange by its opening input without loading tool output or unrelated exchanges.
    pub(crate) fn load_input_exchange(
        &self,
        session: &str,
        input: &str,
    ) -> Result<Option<Exchange>> {
        if self.uses_event_history() {
            return self.load_event_input_exchange(session, input);
        }
        Ok(self
            .list_exchange_without_tool_output(
                "SELECT payload FROM exchange_record WHERE session_id=?1 AND agent_id=?2 \
             AND json_extract(payload,'$.input_message_id')=?3 \
             AND coalesce(json_extract(payload,'$.disposition'),'current')='current' \
             ORDER BY ordinal DESC LIMIT 1",
                params![
                    session,
                    crate::session::HarnessSession::primary_agent_id(session),
                    input
                ],
            )?
            .pop())
    }

    /// Seeks a character page through indexed chunk offsets on one committed snapshot.
    pub(crate) fn tool_output_page(
        &self,
        exchange: &str,
        turn: &str,
        tool: &str,
        offset: usize,
        limit: usize,
    ) -> Result<ToolOutputPage> {
        ensure!(limit > 0, "output page must contain at least one character");
        if self.uses_event_history() {
            return self.event_tool_output_page(exchange, turn, tool, offset, limit);
        }
        self.read_snapshot(|| {
            let total: i64 = self.connection.query_row("SELECT coalesce((SELECT characters FROM tool_output_summary WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3),0)",params![exchange,turn,tool],|row|row.get(0))?;
            let total_chars = usize::try_from(total).context("invalid stored character count")?;
            ensure!(offset <= total_chars,"output offset exceeds currently recorded text");
            let next = offset.saturating_add(limit).min(total_chars);
            let mut output = String::new();
            if next > offset {
                let mut statement = self.connection.prepare("SELECT p.char_offset,p.char_count,c.output FROM tool_output_position p JOIN tool_output_chunk c USING(exchange_id,turn_id,tool_id,byte_offset) WHERE p.exchange_id=?1 AND p.turn_id=?2 AND p.tool_id=?3 AND p.char_offset >= (SELECT char_offset FROM tool_output_position WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3 AND char_offset<=?4 ORDER BY char_offset DESC LIMIT 1) AND p.char_offset<?5 ORDER BY p.char_offset")?;
                let mut observed = offset;
                for row in statement.query_map(params![exchange,turn,tool,offset as i64,next as i64],|row|Ok((row.get::<_,i64>(0)?,row.get::<_,i64>(1)?,row.get::<_,String>(2)?)))? {
                    let (start,count,text) = row?;
                    let start = usize::try_from(start).context("invalid stored character offset")?;
                    let count = usize::try_from(count).context("invalid stored character count")?;
                    ensure!(start.max(offset)==observed,"stored tool output has a discontinuous character offset");
                    let selected: String = text.chars().skip(offset.saturating_sub(start)).take(next-start.max(offset)).collect();
                    ensure!(text.chars().count()==count,"stored tool output has an invalid character count");
                    observed += selected.chars().count();
                    output.push_str(&selected);
                }
                ensure!(observed==next,"stored tool output ended before its committed character count");
            }
            Ok(ToolOutputPage { output, next_offset:(next<total_chars).then_some(next), total_chars })
        })
    }

    /// Queue one tool-output append whose text is already shown. The writer thread checks
    /// that the append follows the saved byte offset, so the saved output stays a prefix.
    pub(crate) fn save_tool_output_delta_behind(
        &self,
        exchange: &Exchange,
        output: &crate::exchange::ToolOutputAppend,
    ) -> Result<()> {
        if self.uses_event_history() {
            let session_id = exchange.session_id.clone();
            let output = crate::exchange::ToolOutputAppend {
                call: output.call.clone(),
                turn_id: output.turn_id.clone(),
                offset: output.offset,
                bytes: output.bytes,
                characters: output.characters,
                delta: output.delta.clone(),
                digest: output.digest.clone(),
                hash_state: output.hash_state.clone(),
            };
            let now = crate::provider::retry::now_ms();
            let ticket = self.connection.writer(&self.data_root)?.enqueue(
                super::writer::WriteScope::Session(session_id.clone()),
                move |transaction| Self::event_append_tool(transaction, &session_id, &output, now),
            )?;
            self.connection.retain(ticket);
            return Ok(());
        }
        // The ordered start save creates the output owner and its empty summary.
        let append = Self::tool_output_append(exchange, output);
        let ticket = self.connection.writer(&self.data_root)?.enqueue(
            super::writer::WriteScope::Session(exchange.session_id.clone()),
            move |transaction| append.save(transaction),
        )?;
        self.connection.retain(ticket);
        Ok(())
    }

    /// Commit the first checklist attribution and the tool append that established it.
    pub(crate) fn save_checklist_tool_append(
        &mut self,
        exchange: &Exchange,
        output: &crate::exchange::ToolOutputAppend,
        attribution: &crate::exchange::ChecklistAttribution,
    ) -> Result<()> {
        ensure!(
            output.call == attribution.call,
            "checklist attribution changed tool owner"
        );
        let append = Self::tool_output_append(exchange, output);
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        if self.uses_event_history() {
            return self.event_append_checklist_tool(exchange, output, attribution);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        append.save(&transaction)?;
        super::history_checklist::write_attribution(&transaction, exchange, attribution)?;
        super::history_order::advance_observed_elapsed(
            &transaction,
            &exchange.id,
            exchange.metrics.observed_elapsed_ms,
        )?;
        transaction.commit()?;
        Ok(())
    }

    fn tool_output_append(
        exchange: &Exchange,
        output: &crate::exchange::ToolOutputAppend,
    ) -> ToolOutputAppend {
        ToolOutputAppend {
            exchange_id: exchange.id.clone(),
            turn_id: output.turn_id.clone(),
            tool_id: output.call.item_id.as_str().to_owned(),
            delta: output.delta.clone(),
            offset: output.offset,
            bytes: output.bytes,
            characters: output.characters,
            digest: output.digest.clone(),
            hash_state: output.hash_state.clone(),
            late: false,
        }
    }

    pub(super) fn list_exchange_payload<P: rusqlite::Params>(
        &self,
        query: &str,
        params: P,
    ) -> Result<Vec<Exchange>> {
        self.read_exchange_payloads(query, params, |value| {
            let exchange_id = value["id"]
                .as_str()
                .context("stored exchange has no identity")?
                .to_owned();
            visit_tool_records(
                value
                    .as_object_mut()
                    .context("stored exchange is not an object")?,
                |turn, tool_id, tool| {
                    tool["output"] =
                        Value::String(read(&self.connection, &exchange_id, turn, tool_id)?);
                    Ok(())
                },
            )?;
            Ok(())
        })
    }

    pub(super) fn list_exchange_without_tool_output<P: rusqlite::Params>(
        &self,
        query: &str,
        params: P,
    ) -> Result<Vec<Exchange>> {
        self.read_exchange_payloads(query, params, |_| Ok(()))
    }

    fn read_exchange_payloads<P: rusqlite::Params>(
        &self,
        query: &str,
        params: P,
        mut load_output: impl FnMut(&mut Value) -> Result<()>,
    ) -> Result<Vec<Exchange>> {
        self.read_snapshot(|| {
            let payloads: Vec<Value> = self.list_payload(query, params)?;
            payloads
                .into_iter()
                .map(|mut value| {
                    super::history_message::hydrate(&self.connection, &mut value)?;
                    hydrate_metadata(&self.connection, &mut value)?;
                    load_output(&mut value)?;
                    super::history_usage::restore(&self.connection, value)
                })
                .collect()
        })
    }
}

fn settled_stream_owner(
    connection: &Connection,
    session_id: &str,
    call: &crate::turn::ToolAddress,
) -> Result<SettledStreamOwner> {
    use crate::provider::ScopeOwner;
    let address = &call.turn;
    let scope = &address.scope;
    let owner = scope.owner();
    ensure!(
        owner.session_id().as_str() == session_id,
        "tool output crosses original session"
    );
    let resolved = connection.query_row(
        "SELECT origin.exchange_id,origin.turn_id,origin.settled,tool.background_running,
                summary.bytes,summary.characters,summary.hash_state,summary.digest
         FROM exchange_turn_address AS origin
         LEFT JOIN tool_output_owner AS tool ON tool.exchange_id=origin.exchange_id AND tool.turn_id=origin.turn_id AND tool.tool_id=?8
         LEFT JOIN tool_output_summary AS summary ON summary.exchange_id=tool.exchange_id AND summary.turn_id=tool.turn_id AND summary.tool_id=tool.tool_id
         WHERE origin.session_id=?1 AND origin.agent_id=?2 AND origin.invocation_thread=?3
           AND origin.invocation_exchange=?4 AND origin.invocation_turn=?5 AND origin.native_thread=?6 AND origin.native_turn=?7",
        params![session_id, owner.agent_id().as_str(), scope.thread_id.as_str(), scope.exchange_id.as_str(),
            scope.turn_id.as_str(), address.thread_id.as_str(), address.turn_id.as_str(), call.item_id.as_str()],
        |row| Ok((row.get::<_,String>(0)?, row.get::<_,String>(1)?, row.get::<_,bool>(2)?,
            row.get::<_,Option<bool>>(3)?, row.get::<_,Option<i64>>(4)?,
            row.get::<_,Option<i64>>(5)?, row.get::<_,Option<Vec<u8>>>(6)?, row.get::<_,Option<String>>(7)?)),
    ).optional()?;
    let Some((exchange_id, turn_id, settled, background, bytes, characters, hash_state, digest)) =
        resolved
    else {
        return Ok(SettledStreamOwner::Ignored);
    };
    if !settled {
        return Ok(SettledStreamOwner::Unresolved);
    }
    let Some(background) = background else {
        return Ok(SettledStreamOwner::Ignored);
    };
    ensure!(background, "completed turn rejects tool events");
    Ok(SettledStreamOwner::Running {
        stream: SettledToolStream {
            exchange_id,
            turn_id,
            bytes: usize::try_from(bytes.context("tool output summary is missing bytes")?)?,
            characters: usize::try_from(
                characters.context("tool output summary is missing characters")?,
            )?,
            hash_state: hash_state.context("tool output summary is missing its hash checkpoint")?,
        },
        digest: digest.context("tool output summary is missing its digest")?,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use forge_provider_api::{
        AgentMessageStart, InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart,
        MessageClassification, MessageItemEvent, ProviderEvent, TextUpdate, ToolCompletion,
        ToolDescriptor, ToolItemEvent, ToolOutcome, TurnEvent, turn::TurnStarted,
    };

    /// Give each fixture a real owned turn before the operation under test.
    fn open_fixture_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
    ) -> Result<crate::provider::TurnAddress> {
        let address = crate::turn::test_support::address(exchange, "turn");
        if store.uses_event_history() {
            store.save_event_exchange_opening(exchange)?;
            start_indexed_fixture_turn(store, exchange, &address)?;
        } else {
            exchange.start_turn(address.clone(), 30)?;
        }
        Ok(address)
    }

    fn start_indexed_fixture_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &crate::provider::TurnAddress,
    ) -> Result<()> {
        super::super::test::seed_event_turn_request(store, &address.scope, 20)?;
        let event = ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(30)),
        };
        let start = exchange
            .observe_provider_evidence(&address.scope.clone().into(), &event, 30, Vec::new())?
            .turn_start
            .context("fixture native turn start")?;
        assert!(store.save_native_turn_start(exchange, &start)?);
        Ok(())
    }

    fn open_indexed_managed_fixture_exchange(
        store: &mut SqliteStore,
        id: &str,
    ) -> Result<Exchange> {
        use crate::agent::{Agent, AgentSelection, AgentTask};
        use crate::exchange::ExchangeState;

        let root = store
            .load_session("session")?
            .context("managed fixture parent")?;
        let mut agent = Agent::pending(&root.id, "worker", "Produce output", 1);
        agent.selection = Some(AgentSelection {
            builtin: None,
            forked: false,
            profile: "worker".into(),
            instructions: "Produce output".into(),
            provider: forge_providers::registry::nonselectable_id().context("fixture provider")?,
            model: "mock".into(),
            reasoning_effort: "low".into(),
            context_window: None,
            service_tier: Default::default(),
            access: root.access,
            approval_mode: root.approval_mode,
        });
        let parent = Exchange::agent_admission(&root.id, 1, "Start worker".into(), 1);
        store.save_event_exchange_opening(&parent)?;
        let task = AgentTask {
            id: id.into(),
            session_id: root.id,
            agent_id: agent.id.clone(),
            operation_id: format!("assign-{id}"),
            ordinal: 1,
            source: agent.source,
            parent_exchange_id: parent.id.clone(),
            message: "Produce output".into(),
            state: ExchangeState::Queued,
            final_response: None,
            error: None,
            parent_reported: false,
            cancelled_by: None,
            created_at_ms: 1,
            last_activity_at_ms: None,
            completed_at_ms: None,
        };
        store.admit_agent_task(&agent, &task, &parent, None)?;
        store.start_agent_inbox_task(&agent, &task.id, &[])?;
        store
            .load_exchange(id)?
            .context("indexed managed fixture exchange")
    }

    /// Commit the same native tool admission and activity observations as the foreground.
    fn open_indexed_fixture_tool(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &crate::provider::TurnAddress,
        item: &ItemId,
        title: &str,
        at: i64,
    ) -> Result<()> {
        let event = |event| ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item.clone(),
            event,
        };
        let scope = address.scope.clone().into();
        let opened = exchange
            .observe_provider_evidence(
                &scope,
                &event(ItemEvent::Started(ItemStart::CommandExecution(
                    ToolDescriptor {
                        name: "exec".into(),
                        title: title.into(),
                        semantics: Default::default(),
                        arguments: InspectableArguments::new(Value::Null),
                    },
                ))),
                at,
                Vec::new(),
            )?
            .tool_lifecycle
            .context("fixture tool opening")?;
        assert!(store.save_addressed_item_admission(exchange, None, Some(&opened))?);
        let started = exchange
            .observe_provider_evidence(
                &scope,
                &event(ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                }),
                at,
                Vec::new(),
            )?
            .tool_lifecycle
            .context("fixture tool activity")?;
        store.save_tool_lifecycle(exchange, &started)
    }

    #[test]
    fn historical_background_metadata_restores_the_tool_occupancy() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        let indexed = store.uses_event_history();
        let mut exchange = if indexed {
            open_indexed_managed_fixture_exchange(&mut store, "managed")?
        } else {
            let mut exchange = super::super::test::running_exchange("managed");
            let agent =
                crate::agent::Agent::pending(&exchange.session_id, "worker", "Produce output", 30);
            exchange.agent_id.clone_from(&agent.id);
            store.save_agent_run(&agent)?;
            exchange
        };
        let address = crate::turn::test_support::address(&exchange, "managed-turn");
        let scope = address.scope.clone().into();
        let item_id = ItemId::new("background")?;
        let outcome = crate::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        };
        if indexed {
            start_indexed_fixture_turn(&mut store, &mut exchange, &address)?;
            open_indexed_fixture_tool(
                &mut store,
                &mut exchange,
                &address,
                &item_id,
                "Produce output",
                31,
            )?;
            let backgrounded = exchange
                .observe_provider_evidence(
                    &scope,
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: item_id.clone(),
                        event: ItemEvent::Tool {
                            event: ToolItemEvent::Backgrounded,
                        },
                    },
                    31,
                    Vec::new(),
                )?
                .tool_lifecycle
                .context("fixture backgrounded tool")?;
            store.save_tool_lifecycle(&exchange, &backgrounded)?;
            let completed = crate::provider::test_support::completed_turn(
                address.scope.clone(),
                forge_provider_api::TurnResult::new(
                    outcome,
                    36,
                    None,
                    Vec::new(),
                    Vec::new(),
                    None,
                )?,
            )?;
            let terminal = exchange
                .prepare_terminal_turn(&address, &completed, 36)?
                .context("fixture finished turn")?;
            store.save_terminal_turn(&exchange, &terminal)?;
            exchange.apply_terminal_turn(&terminal);
        } else {
            exchange.start_turn(address.clone(), 30)?;
            crate::turn::test_support::tool(
                &mut exchange,
                &address,
                item_id.as_str(),
                ItemStart::CommandExecution(ToolDescriptor {
                    name: "exec".into(),
                    title: "Produce output".into(),
                    semantics: Default::default(),
                    arguments: InspectableArguments::new(Value::Null),
                }),
                [
                    ItemEvent::Tool {
                        event: ToolItemEvent::ExecutionStarted,
                    },
                    ItemEvent::Tool {
                        event: ToolItemEvent::Backgrounded,
                    },
                ],
                31,
            )?;
            let completed = crate::turn::test_support::completed_event(&address, outcome, 36);
            let crate::provider::events::HarnessEvent::Native { event, .. } = completed else {
                unreachable!("fixture carries a native completion");
            };
            assert!(exchange.observe_provider_event(&scope, &event, 36)?);
            store.save_exchange(&exchange)?;
        }
        assert_eq!(exchange.metrics.activity_counts(), (0, 0));
        let before_update = store
            .load_exchange(&exchange.id)?
            .context("managed exchange before background update")?;
        let before_update_counts = before_update.metrics.activity_counts();

        let update = ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item_id.clone(),
            event: ItemEvent::Tool {
                event: ToolItemEvent::TitleChanged("Writing output".into()),
            },
        };
        let ProviderEvent::Item {
            event: metadata, ..
        } = &update
        else {
            unreachable!("tool metadata is an item event");
        };
        let call = crate::turn::ToolAddress {
            turn: address,
            item_id,
        };
        for now in [42, 50] {
            assert!(exchange.observe_provider_event(&scope, &update, now)?);
            assert!(matches!(
                store.update_settled_tool(&exchange.session_id, call.clone(), metadata, now)?,
                SettledToolUpdate::Updated { .. }
            ));
            let loaded = store
                .load_exchange(&exchange.id)?
                .context("managed exchange")?;
            assert_eq!(loaded.metrics.activity_counts(), (1, 1));
            assert_eq!(
                crate::codec::to_value(&loaded)?,
                crate::codec::to_value(&exchange)?
            );
        }
        let completion = ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
            outcome: ToolOutcome::Succeeded,
            descriptor: None,
            output: None,
            changes: Default::default(),
        }));
        assert!(exchange.observe_provider_event(
            &scope,
            &ProviderEvent::Item {
                thread_id: call.turn.thread_id.clone(),
                turn_id: call.turn.turn_id.clone(),
                item_id: call.item_id.clone(),
                event: completion.clone(),
            },
            60
        )?);
        assert!(matches!(
            store.update_settled_tool(&exchange.session_id, call, &completion, 60)?,
            SettledToolUpdate::Updated { .. }
        ));
        let completed = store
            .load_exchange(&exchange.id)?
            .context("managed exchange after background completion")?;
        assert_eq!(completed.metrics.activity_counts(), (0, 0));
        assert_eq!(
            crate::codec::to_value(&completed)?,
            crate::codec::to_value(&exchange)?
        );
        assert_eq!(
            before_update_counts,
            (0, 0),
            "reopening before a late update restored settled occupancy"
        );
        Ok(())
    }

    #[test]
    fn active_tool_output_replacement_commits_after_the_ordered_prefix() -> Result<()> {
        for managed in [false, true] {
            let root = tempfile::tempdir()?;
            let mut store = SqliteStore::open(root.path())?;
            store.save_session(&super::super::test::session("session", "D:/work"))?;
            let indexed = store.uses_event_history();
            let mut exchange = if indexed && managed {
                open_indexed_managed_fixture_exchange(&mut store, "active")?
            } else {
                super::super::test::running_exchange("active")
            };
            let item = ItemId::new("tool")?;
            let address = if indexed {
                let address = if managed {
                    let address = crate::turn::test_support::address(&exchange, "turn");
                    start_indexed_fixture_turn(&mut store, &mut exchange, &address)?;
                    address
                } else {
                    open_fixture_turn(&mut store, &mut exchange)?
                };
                open_indexed_fixture_tool(
                    &mut store,
                    &mut exchange,
                    &address,
                    &item,
                    "write output",
                    31,
                )?;
                address
            } else {
                let agent = if managed {
                    crate::agent::Agent::pending(&exchange.session_id, "writer", "Write output", 30)
                } else {
                    crate::agent::Agent::primary(&exchange.session_id, 30)
                };
                exchange.agent_id.clone_from(&agent.id);
                store.save_agent_run(&agent)?;
                let address = open_fixture_turn(&mut store, &mut exchange)?;
                crate::turn::test_support::tool(
                    &mut exchange,
                    &address,
                    item.as_str(),
                    ItemStart::CommandExecution(ToolDescriptor {
                        name: "exec".into(),
                        title: "write output".into(),
                        semantics: Default::default(),
                        arguments: InspectableArguments::new(Value::Null),
                    }),
                    [ItemEvent::Tool {
                        event: ToolItemEvent::ExecutionStarted,
                    }],
                    31,
                )?;
                store.save_exchange(&exchange)?;
                address
            };
            let scope = address.scope.clone().into();
            let observe = |exchange: &mut Exchange, update, now| {
                exchange.observe_provider_evidence(
                    &scope,
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: item.clone(),
                        event: ItemEvent::Tool {
                            event: ToolItemEvent::Output(update),
                        },
                    },
                    now,
                    Vec::new(),
                )
            };
            store.connection().execute_batch(if indexed {
                "CREATE TEMP TRIGGER forbid_tool_history_rewrite BEFORE UPDATE ON session_event
                 WHEN OLD.kind IN ('exchange_opened', 'tool_opened')
                 BEGIN SELECT RAISE(ABORT, 'unexpected history rewrite'); END;
                 CREATE TEMP TRIGGER block_replacement_timing BEFORE INSERT ON session_event
                 WHEN NEW.kind = 'exchange_clock_changed'
                 BEGIN SELECT RAISE(ABORT, 'replacement timing unavailable'); END"
            } else {
                "CREATE TEMP TRIGGER forbid_tool_history_rewrite BEFORE UPDATE ON exchange_record
                 BEGIN SELECT RAISE(ABORT, 'unexpected history rewrite'); END;
                 CREATE TEMP TRIGGER block_replacement_timing BEFORE UPDATE ON exchange_tool_timing
                 BEGIN SELECT RAISE(ABORT, 'replacement timing unavailable'); END"
            })?;
            let appended = observe(&mut exchange, TextUpdate::Append("old\n".into()), 40)?;
            store.save_tool_output_delta_behind(
                &exchange,
                &appended.tool_output.context("accepted append")?,
            )?;
            let observed = observe(
                &mut exchange,
                TextUpdate::Replace("ν replacement\n".into()),
                50,
            )?;
            let replacement = observed
                .tool_output_replacement
                .context("accepted replacement")?;
            let loaded_output =
                |store: &SqliteStore| -> Result<(crate::turn::ToolOutputText, u64)> {
                    let loaded = store
                        .load_exchange("active")?
                        .context("retained exchange")?;
                    let (_, tool, _) = loaded
                        .tool_history_record(&replacement.call)
                        .context("retained tool")?;
                    Ok((tool.output.clone(), loaded.metrics.observed_elapsed_ms))
                };
            assert!(
                format!(
                    "{:#}",
                    store
                        .save_tool_output_replacement(&exchange, &replacement)
                        .unwrap_err()
                )
                .contains("replacement timing unavailable")
            );
            assert_eq!(loaded_output(&store)?.0, "old\n");
            store
                .connection()
                .execute_batch("DROP TRIGGER block_replacement_timing")?;
            let conflicting = crate::exchange::ToolOutputReplacement {
                call: replacement.call.clone(),
                preceding_bytes: replacement.preceding_bytes,
                preceding_digest: "wrong digest".into(),
            };
            assert!(
                store
                    .save_tool_output_replacement(&exchange, &conflicting)
                    .unwrap_err()
                    .to_string()
                    .contains(if indexed {
                        "disagrees with its committed prefix"
                    } else {
                        "conflicts with its committed prefix"
                    })
            );
            store.save_tool_output_replacement(&exchange, &replacement)?;
            store.save_tool_output_replacement(&exchange, &replacement)?;
            let appended = observe(&mut exchange, TextUpdate::Append("after\n".into()), 51)?;
            store.save_tool_output_delta_behind(
                &exchange,
                &appended.tool_output.context("accepted append")?,
            )?;
            store.settle_write_behind();
            drop(store);
            let reopened = SqliteStore::read_only(root.path())?;
            let (output, elapsed) = loaded_output(&reopened)?;
            assert_eq!(output, "ν replacement\nafter\n");
            assert_eq!(elapsed, exchange.elapsed(50));
        }
        Ok(())
    }

    #[test]
    fn paused_exchange_clock_restores_without_rewriting_history() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("active");
        exchange.metrics.user_wait_resume = true;
        let indexed = store.uses_event_history();
        if indexed {
            store.save_event_exchange_opening(&exchange)?;
        } else {
            store.save_exchange(&exchange)?;
        }

        let headers: String = store.connection().query_row(
            if indexed {
                "SELECT details FROM session_event WHERE exchange_id='active' AND kind='exchange_opened'"
            } else {
                "SELECT payload FROM exchange_record WHERE id='active'"
            },
            [],
            |row| row.get(0),
        )?;
        let headers: Value = super::super::decode(&headers)?;
        assert!(headers.get("execution_started_at_ms").is_none());
        assert!(headers.get("duration_ms").is_none());
        assert_eq!(
            store
                .load_exchange("active")?
                .context("active exchange")?
                .execution_started_at_ms(),
            Some(30)
        );
        store.connection().execute_batch(if indexed {
            "CREATE TEMP TRIGGER forbid_history_rewrite BEFORE UPDATE ON session_event
             WHEN OLD.kind = 'exchange_opened'
             BEGIN SELECT RAISE(ABORT, 'unexpected exchange rewrite'); END"
        } else {
            "CREATE TEMP TRIGGER forbid_history_rewrite BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT, 'unexpected exchange rewrite'); END"
        })?;
        exchange.cancellation_requested = true;
        exchange.pause(530);
        store.save_paused_exchange_clock(&exchange, 530)?;
        drop(store);

        let reopened = SqliteStore::read_only(root.path())?;
        let restored = reopened
            .load_exchange("active")?
            .context("reopened exchange")?;
        assert_eq!(restored.execution_started_at_ms(), None);
        assert_eq!(restored.duration_ms(), 520);
        assert!(restored.cancellation_requested);
        assert!(!restored.metrics.user_wait_resume);
        Ok(())
    }

    #[test]
    fn indexed_exchange_reopens_at_the_committed_pause() -> Result<()> {
        use crate::exchange::ExchangeCollection;

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open_event_history(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        let mut exchange = super::super::test::running_exchange("active");
        store.save_event_exchange_opening(&exchange)?;
        exchange.cancellation_requested = true;
        exchange.pause(530);
        store.save_paused_exchange_clock(&exchange, 530)?;
        store.save_exchange_collection(&exchange, Some(ExchangeCollection::Settling), 531)?;
        assert!(
            store
                .save_exchange_collection(&exchange, None, 532)
                .is_err()
        );
        drop(store);

        let reopened = SqliteStore::open_event_history(root.path())?;
        let retained = reopened
            .load_exchange("active")?
            .context("reopened exchange")?;
        assert_eq!(retained.execution_started_at_ms(), None);
        assert_eq!(retained.duration_ms(), exchange.duration_ms());
        assert_eq!(retained.collection, Some(ExchangeCollection::Settling));
        assert!(retained.cancellation_requested);
        Ok(())
    }

    #[test]
    fn approval_wait_commits_receipts_in_order_and_preserves_overlapping_waits() -> Result<()> {
        use crate::provider::{
            ApprovalRequestId, ApprovalScope, PermissionApprovalEvent, PermissionApprovalRequest,
            PermissionApprovalResolution,
        };

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("approval-wait");
        let address = open_fixture_turn(&mut store, &mut exchange)?;
        let owner = crate::provider::EventScope::from(address.scope.clone());
        let scope = ApprovalScope::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
        };
        let indexed = store.uses_event_history();
        if !indexed {
            store.save_exchange(&exchange)?;
        }
        store.connection().execute_batch(if indexed {
            "CREATE TEMP TRIGGER freeze_approval_turn BEFORE UPDATE ON session_event
             WHEN OLD.kind GLOB 'turn_*'
             BEGIN SELECT RAISE(ABORT,'approval rewrote turn history'); END;"
        } else {
            "CREATE TEMP TRIGGER freeze_approval_turn BEFORE UPDATE ON exchange_turn_header
             BEGIN SELECT RAISE(ABORT,'approval rewrote turn history'); END;"
        })?;
        let requested = |id: &str| -> Result<_> {
            Ok(PermissionApprovalEvent::Requested(
                PermissionApprovalRequest {
                    request_id: ApprovalRequestId::new(id)?,
                    scope: scope.clone(),
                    reason: None,
                    targets: Vec::new(),
                    deadline: None,
                },
            ))
        };
        let resolved = |id: &str, resolved_at_ms| -> Result<_> {
            Ok(PermissionApprovalEvent::Resolved(
                PermissionApprovalResolution {
                    request_id: ApprovalRequestId::new(id)?,
                    scope: scope.clone(),
                    targets: Vec::new(),
                    resolved_at_ms,
                },
            ))
        };
        let apply = |exchange: &mut Exchange,
                     store: &mut SqliteStore,
                     event: &PermissionApprovalEvent,
                     now_ms| {
            exchange.commit_approval_observation(&owner, event, now_ms, |staged, previous| {
                store.save_approval_observation(staged, event, previous)
            })
        };
        assert!(apply(&mut exchange, &mut store, &requested("first")?, 40)?.is_some());
        assert!(exchange.execution_started_at_ms().is_none());
        let question = BTreeSet::from(["question".to_owned()]);
        assert!(exchange.commit_question_waits(
            &question,
            41,
            |staged, clock, questions, blockers| {
                store.save_question_waits(staged, clock, questions, blockers)
            }
        )?);
        assert!(apply(&mut exchange, &mut store, &requested("second")?, 42)?.is_some());
        assert!(apply(&mut exchange, &mut store, &resolved("first", 43)?, 43)?.is_some());
        assert!(exchange.metrics.awaiting_approval());
        assert!(exchange.metrics.awaiting_answer());
        assert!(exchange.execution_started_at_ms().is_none());

        store.connection().execute_batch(if indexed {
            "CREATE TEMP TRIGGER refuse_approval_timing BEFORE INSERT ON session_event
             WHEN NEW.kind = 'exchange_clock_changed'
             BEGIN SELECT RAISE(ABORT,'approval timing refused'); END;"
        } else {
            "CREATE TEMP TRIGGER refuse_approval_timing BEFORE UPDATE ON exchange_tool_timing
             BEGIN SELECT RAISE(ABORT,'approval timing refused'); END;"
        })?;
        let resolution = resolved("second", 44)?;
        let error = apply(&mut exchange, &mut store, &resolution, 44)
            .err()
            .context("approval timing must fail")?;
        assert!(format!("{error:#}").contains("approval timing refused"));
        assert_eq!(exchange.approval_resolution.len(), 1);
        assert!(exchange.metrics.awaiting_approval());
        assert!(exchange.metrics.awaiting_answer());
        assert!(exchange.metrics.user_wait_resume);
        let saved = store
            .load_exchange(&exchange.id)?
            .context("retained approval")?;
        assert_eq!(saved.approval_resolution.len(), 1);
        assert!(saved.metrics.awaiting_approval());
        assert!(saved.metrics.awaiting_answer());

        store
            .connection()
            .execute_batch("DROP TRIGGER refuse_approval_timing")?;
        assert!(apply(&mut exchange, &mut store, &resolution, 44)?.is_some());
        assert!(!exchange.metrics.awaiting_approval());
        assert!(exchange.metrics.awaiting_answer());
        assert!(exchange.execution_started_at_ms().is_none());
        assert!(apply(&mut exchange, &mut store, &resolution, 45)?.is_none());
        let mut reloaded = store
            .load_exchange(&exchange.id)?
            .context("committed approval")?;
        assert_eq!(reloaded.approval_resolution.len(), 2);
        assert!(apply(&mut reloaded, &mut store, &resolution, 45)?.is_none());
        assert!(apply(&mut reloaded, &mut store, &resolved("second", 45)?, 45).is_err());
        assert!(apply(&mut reloaded, &mut store, &requested("first")?, 47)?.is_none());
        assert!(exchange.commit_question_waits(
            &BTreeSet::new(),
            50,
            |staged, clock, questions, blockers| {
                store.save_question_waits(staged, clock, questions, blockers)
            },
        )?);
        assert_eq!(exchange.execution_started_at_ms(), Some(50));
        let saved = store
            .load_exchange(&exchange.id)?
            .context("resumed approval")?;
        assert_eq!(saved.execution_started_at_ms(), Some(50));
        assert!(!saved.metrics.awaiting_user());
        assert_eq!(saved.approval_resolution[0].request_id().as_str(), "first");
        assert_eq!(saved.approval_resolution[1].request_id().as_str(), "second");
        Ok(())
    }

    #[test]
    fn child_wait_commit_updates_only_membership_and_timing() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("child-wait");
        let address = open_fixture_turn(&mut store, &mut exchange)?;
        let indexed = store.uses_event_history();
        if !indexed {
            store.save_exchange(&exchange)?;
        }
        let clock = exchange.clock;
        store.connection().execute_batch(if indexed {
            "CREATE TEMP TRIGGER freeze_turn BEFORE UPDATE ON session_event WHEN OLD.kind GLOB 'turn_*'
             BEGIN SELECT RAISE(ABORT,'child wait rewrote terminal history'); END;
             CREATE TEMP TRIGGER refuse_wait_timing BEFORE INSERT ON session_event WHEN NEW.kind = 'exchange_clock_changed'
             BEGIN SELECT RAISE(ABORT,'child wait timing refused'); END;"
        } else {
            "CREATE TEMP TRIGGER freeze_turn BEFORE UPDATE ON exchange_turn_header
             BEGIN SELECT RAISE(ABORT,'child wait rewrote terminal history'); END;
             CREATE TEMP TRIGGER refuse_wait_timing BEFORE UPDATE ON exchange_tool_timing
             BEGIN SELECT RAISE(ABORT,'child wait timing refused'); END;"
        })?;
        let error = exchange
            .commit_agent_wait(true, 40, |staged, previous| {
                store.save_agent_wait(staged, previous)
            })
            .err()
            .context("expected a timing rejection")?;
        assert!(format!("{error:#}").contains("child wait timing refused"));
        assert_eq!(exchange.clock, clock);
        assert!(!exchange.metrics.waiting_for_agent());
        assert_eq!(exchange.metrics.activity_counts(), (0, 0));
        let saved = store
            .load_exchange(&exchange.id)?
            .context("rolled-back child wait")?;
        assert!(!saved.metrics.waiting_for_agent());
        assert_eq!(saved.metrics.activity_counts(), (0, 0));
        store
            .connection()
            .execute_batch("DROP TRIGGER refuse_wait_timing")?;

        assert!(
            exchange
                .commit_agent_wait(true, 40, |staged, previous| {
                    store.save_agent_wait(staged, previous)
                })?
                .is_some()
        );
        let saved = store
            .load_exchange(&exchange.id)?
            .context("committed child wait")?;
        assert!(saved.has_turn(&address));
        assert!(saved.metrics.waiting_for_agent());
        assert_eq!(saved.metrics.activity_counts(), (0, 1));
        assert_eq!(saved.clock, clock);
        assert!(
            exchange
                .commit_agent_wait(true, 41, |_, _| {
                    anyhow::bail!("duplicate child wait must avoid storage")
                })?
                .is_none()
        );

        assert!(
            exchange
                .commit_agent_wait(false, 50, |staged, previous| {
                    store.save_agent_wait(staged, previous)
                })?
                .is_some()
        );
        let saved = store
            .load_exchange(&exchange.id)?
            .context("finished child wait")?;
        assert!(!saved.metrics.waiting_for_agent());
        assert_eq!(saved.metrics.activity_counts(), (0, 0));
        assert_eq!(saved.metrics.blocked_duration_ms, 10);
        assert_eq!(saved.clock, clock);
        Ok(())
    }

    #[test]
    fn question_wait_commits_only_membership_and_timing_and_restores_on_failure() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("question-wait");
        let address = open_fixture_turn(&mut store, &mut exchange)?;
        let indexed = store.uses_event_history();
        if indexed {
            exchange.commit_agent_wait(true, 40, |staged, previous| {
                store.save_agent_wait(staged, previous)
            })?;
        } else {
            exchange.observe_blocker("agent_wait".into(), true, 40);
            store.save_exchange(&exchange)?;
        }
        store.connection().execute_batch(if indexed {
            "CREATE TEMP TRIGGER guard_wait_header BEFORE UPDATE ON session_event WHEN OLD.kind = 'exchange_opened'
             BEGIN SELECT RAISE(ABORT,'wait changed unrelated metadata'); END;
             CREATE TEMP TRIGGER refuse_wait_timing BEFORE INSERT ON session_event WHEN NEW.kind = 'exchange_clock_changed'
             BEGIN SELECT RAISE(ABORT,'wait timing failure'); END;"
        } else {
            "CREATE TEMP TRIGGER guard_wait_header BEFORE UPDATE ON exchange_record
             WHEN json_remove(NEW.payload,'$.metrics.blocker')
               <>json_remove(OLD.payload,'$.metrics.blocker')
             BEGIN SELECT RAISE(ABORT,'wait changed unrelated metadata'); END;
             CREATE TEMP TRIGGER refuse_wait_timing BEFORE UPDATE ON exchange_tool_timing
             BEGIN SELECT RAISE(ABORT,'wait timing failure'); END;"
        })?;
        let waiting = BTreeSet::from(["question-id".to_owned()]);
        let before = exchange.clock;
        let elapsed_before = exchange.metrics.observed_elapsed_ms;
        let error = exchange
            .commit_question_waits(&waiting, 50, |exchange, clock, questions, blockers| {
                store.save_question_waits(exchange, clock, questions, blockers)
            })
            .unwrap_err();
        assert!(error.to_string().contains("wait timing failure"));
        assert_eq!(exchange.clock, before);
        assert!(!exchange.metrics.awaiting_user());
        assert!(!exchange.metrics.user_wait_resume);
        assert!(exchange.metrics.waiting_for_agent());
        assert_eq!(exchange.metrics.observed_elapsed_ms, elapsed_before);
        let restored = store
            .load_exchange(&exchange.id)?
            .context("rolled back wait")?;
        assert_eq!(restored.clock, before);
        assert!(!restored.metrics.awaiting_user());
        store
            .connection()
            .execute_batch("DROP TRIGGER refuse_wait_timing")?;
        assert!(exchange.commit_question_waits(
            &waiting,
            50,
            |exchange, clock, questions, blockers| {
                store.save_question_waits(exchange, clock, questions, blockers)
            }
        )?);
        let paused = store
            .load_exchange(&exchange.id)?
            .context("committed wait")?;
        assert_eq!(paused.clock, exchange.clock);
        assert!(paused.metrics.awaiting_user());
        assert!(paused.metrics.waiting_for_agent());
        assert!(paused.has_turn(&address));
        assert!(exchange.commit_question_waits(
            &BTreeSet::new(),
            80,
            |exchange, clock, questions, blockers| {
                store.save_question_waits(exchange, clock, questions, blockers)
            }
        )?);
        let resumed = store.load_exchange(&exchange.id)?.context("ended wait")?;
        assert_eq!(resumed.execution_started_at_ms(), Some(80));
        assert!(!resumed.metrics.awaiting_user());
        assert!(resumed.metrics.waiting_for_agent());
        Ok(())
    }

    #[test]
    fn collection_acknowledgement_changes_only_the_matching_clock() -> Result<()> {
        use crate::exchange::ExchangeCollection;

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("collection");
        let address = open_fixture_turn(&mut store, &mut exchange)?;
        exchange.collection = Some(ExchangeCollection::TimedOut);
        exchange.cancellation_requested = true;
        exchange.pause(45);
        let indexed = store.uses_event_history();
        if indexed {
            store.save_paused_exchange_clock(&exchange, 45)?;
        } else {
            store.save_exchange(&exchange)?;
        }
        store.connection().execute_batch(if indexed {
            "CREATE TEMP TRIGGER forbid_collection_history_rewrite BEFORE UPDATE ON session_event
             WHEN OLD.kind = 'exchange_opened'
             BEGIN SELECT RAISE(ABORT,'collection rewrote history'); END;"
        } else {
            "CREATE TEMP TRIGGER forbid_collection_history_rewrite BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'collection rewrote history'); END;"
        })?;
        store.save_exchange_collection(&exchange, None, 50)?;
        assert!(
            store
                .save_exchange_collection(&exchange, Some(ExchangeCollection::Settling), 51)
                .is_err()
        );
        let restored = store
            .load_exchange(&exchange.id)?
            .context("retained collection owner")?;
        assert!(restored.collection.is_none());
        assert_eq!(restored.clock, exchange.clock);
        assert!(restored.cancellation_requested);
        assert!(restored.has_turn(&address));
        Ok(())
    }

    #[test]
    fn delegated_attribution_does_not_open_sibling_exchange_content() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let indexed = store.uses_event_history();
        let target = if indexed {
            open_indexed_managed_fixture_exchange(&mut store, "target")?
        } else {
            super::super::test::running_exchange("target")
        };
        let mut sibling = super::super::test::running_exchange("sibling");
        sibling.ordinal = target.ordinal + 1;
        let sibling_turn = if indexed {
            sibling.session_id.clone_from(&target.session_id);
            sibling.agent_id.clone_from(&target.agent_id);
            let turn = open_fixture_turn(&mut store, &mut sibling)?;
            assert!(store.connection().execute(
                "UPDATE content_chunk SET bytes = x'FF' WHERE stream_id = (
                     SELECT stream_id FROM session_event WHERE exchange_id = ?1 AND kind = 'exchange_opened'
                 )",
                [&sibling.id],
            )? > 0);
            assert!(store.list_exchange(&target.session_id).is_err());
            turn
        } else {
            let turn = crate::turn::test_support::address(&sibling, "latest");
            sibling.start_turn(turn.clone(), 30)?;
            store.save_exchange(&target)?;
            store.save_exchange(&sibling)?;
            store.connection().execute(
                "DELETE FROM exchange_source_order WHERE exchange_id=?1",
                [&sibling.id],
            )?;
            assert!(store.list_agent_exchange(&target.agent_id).is_err());
            turn
        };
        let frontier = store
            .latest_exchange_frontier(&target.session_id)?
            .context("latest root exchange")?;
        assert_eq!(frontier.id, sibling.id);
        assert_eq!(frontier.turn_count, 1);
        assert_eq!(frontier.last_turn.as_ref(), Some(&sibling_turn));
        let delegated_agent = if indexed {
            &target.session_id
        } else {
            &target.agent_id
        };
        let retained = store
            .load_delegated_exchange_metadata("session", delegated_agent, &target.id)?
            .context("original delegated exchange")?;
        assert_eq!(retained.id, target.id);
        assert!(
            store
                .load_delegated_exchange_metadata("session", "wrong-agent", &target.id,)?
                .is_none()
        );
        Ok(())
    }

    #[test]
    fn live_tool_metadata_preserves_output_and_rolls_back_its_predecessor() -> Result<()> {
        use forge_provider_api::{
            InspectableArguments, ItemEvent, ItemId, ItemStart, ProviderEvent, TextUpdate,
            ToolDescriptor, ToolInputUpdate, ToolItemEvent,
        };

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "."))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("tool-metadata");
        let address = open_fixture_turn(&mut store, &mut exchange)?;
        let item = ItemId::new("active")?;
        let indexed = store.uses_event_history();
        if indexed {
            open_indexed_fixture_tool(&mut store, &mut exchange, &address, &item, "before", 40)?;
            let appended = exchange
                .observe_provider_evidence(
                    &address.scope.clone().into(),
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: item.clone(),
                        event: ItemEvent::Tool {
                            event: ToolItemEvent::Output(TextUpdate::Append(
                                "retained output".into(),
                            )),
                        },
                    },
                    40,
                    Vec::new(),
                )?
                .tool_output
                .context("fixture tool output")?;
            store.save_tool_output_delta_behind(&exchange, &appended)?;
            store.settle_write_behind();
        } else {
            crate::turn::test_support::tool(
                &mut exchange,
                &address,
                item.as_str(),
                ItemStart::CommandExecution(ToolDescriptor {
                    name: "exec".into(),
                    title: "before".into(),
                    semantics: Default::default(),
                    arguments: InspectableArguments::new(Value::Null),
                }),
                [
                    ItemEvent::Tool {
                        event: ToolItemEvent::ExecutionStarted,
                    },
                    ItemEvent::Tool {
                        event: ToolItemEvent::Output(TextUpdate::Append("retained output".into())),
                    },
                ],
                40,
            )?;
            store.save_exchange(&exchange)?;
        }
        let call = crate::turn::ToolAddress {
            turn: address.clone(),
            item_id: ItemId::new("active")?,
        };
        let update = |exchange: &mut Exchange, event, now_ms| {
            exchange
                .observe_provider_evidence(
                    &address.scope.clone().into(),
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: call.item_id.clone(),
                        event: ItemEvent::Tool { event },
                    },
                    now_ms,
                    Vec::new(),
                )?
                .tool_metadata
                .context("accepted tool metadata")
        };
        let before = crate::codec::to_value(&exchange)?;
        let durable_before = crate::codec::to_value(
            &store
                .load_exchange(&exchange.id)?
                .context("durable tool fixture")?,
        )?;
        if !indexed {
            assert_eq!(durable_before, before);
        }
        store.connection().execute_batch(if indexed {
            "CREATE TEMP TRIGGER forbid_tool_metadata_header_rewrite BEFORE UPDATE ON session_event
             WHEN OLD.kind IN ('exchange_opened', 'tool_opened')
             BEGIN SELECT RAISE(ABORT,'tool metadata rewrote exchange header'); END;
             CREATE TEMP TRIGGER reject_tool_metadata_timing BEFORE INSERT ON session_event
             WHEN NEW.kind = 'exchange_clock_changed'
             BEGIN SELECT RAISE(ABORT,'tool metadata timing unavailable'); END;"
        } else {
            "CREATE TEMP TRIGGER forbid_tool_metadata_header_rewrite BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'tool metadata rewrote exchange header'); END;
             CREATE TEMP TRIGGER reject_tool_metadata_timing BEFORE UPDATE ON exchange_tool_timing
             BEGIN SELECT RAISE(ABORT,'tool metadata timing unavailable'); END;"
        })?;
        let title = update(
            &mut exchange,
            ToolItemEvent::TitleChanged("after".into()),
            50,
        )?;
        let error = store
            .save_tool_metadata(&exchange, &title, None)
            .unwrap_err();
        assert!(format!("{error:#}").contains("tool metadata timing unavailable"));
        exchange.restore_tool_metadata(&title);
        assert_eq!(crate::codec::to_value(&exchange)?, before);
        assert_eq!(exchange.running_tool_label().as_deref(), Some("before"));
        let loaded = store
            .load_exchange(&exchange.id)?
            .context("durable tool predecessor")?;
        assert_eq!(crate::codec::to_value(&loaded)?, durable_before);

        store
            .connection()
            .execute_batch("DROP TRIGGER reject_tool_metadata_timing")?;
        let title = update(
            &mut exchange,
            ToolItemEvent::TitleChanged("after".into()),
            50,
        )?;
        store.save_tool_metadata(&exchange, &title, None)?;
        assert!(store.save_tool_metadata(&exchange, &title, None).is_err());
        for delta in ["λ", " trailing"] {
            let input = update(
                &mut exchange,
                ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append(delta.into()))),
                55,
            )?;
            store.save_tool_metadata(&exchange, &input, None)?;
            assert!(store.save_tool_metadata(&exchange, &input, None).is_err());
        }
        let opened = SqliteStore::read_only(root.path())?;
        let retained = opened
            .load_exchange(&exchange.id)?
            .context("retained metadata tool")?;
        let (_, tool, execution) = retained
            .tool_history_record(&call)
            .context("original tool owner")?;
        assert_eq!(tool.title, "after");
        assert_eq!(tool.output, "retained output");
        assert_eq!(execution.input, "λ trailing");
        assert_eq!(
            retained.metrics.observed_elapsed_ms,
            exchange.metrics.observed_elapsed_ms
        );
        Ok(())
    }

    #[test]
    fn tool_lifecycle_persists_only_its_owner_and_restores_overlapping_timing() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("active");
        let address = open_fixture_turn(&mut store, &mut exchange)?;
        let indexed = store.uses_event_history();
        let scope = address.scope.clone().into();
        let first = ItemId::new("first")?;
        let second = ItemId::new("second")?;
        let message = ItemId::new("message")?;
        let apply = |exchange: &mut Exchange, item: &ItemId, event, now| {
            exchange.observe_provider_evidence(
                &scope,
                &ProviderEvent::Item {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    item_id: item.clone(),
                    event,
                },
                now,
                Vec::new(),
            )
        };
        for item in [&first, &second] {
            let opened = apply(
                &mut exchange,
                item,
                ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                    name: "exec".into(),
                    title: item.to_string(),
                    semantics: Default::default(),
                    arguments: InspectableArguments::new(Value::Null),
                })),
                31,
            )?;
            if indexed {
                assert!(store.save_addressed_item_admission(
                    &exchange,
                    None,
                    opened.tool_lifecycle.as_ref()
                )?);
            }
        }
        let opened = apply(
            &mut exchange,
            &message,
            ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                text: "initial".to_owned().into(),
                classification: MessageClassification::Unclassified,
            })),
            32,
        )?;
        if indexed {
            use crate::provider::{
                ApprovalRequestId, ApprovalScope, PermissionApprovalEvent,
                PermissionApprovalRequest,
            };

            assert!(store.save_addressed_item_admission(
                &exchange,
                opened.message.as_ref(),
                None
            )?);
            let approval = PermissionApprovalEvent::Requested(PermissionApprovalRequest {
                request_id: ApprovalRequestId::new("pending")?,
                scope: ApprovalScope::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                },
                reason: None,
                targets: Vec::new(),
                deadline: None,
            });
            exchange.commit_approval_observation(&scope, &approval, 33, |staged, previous| {
                store.save_approval_observation(staged, &approval, previous)
            })?;
        } else {
            exchange.observe_blocker("approval:pending".into(), true, 33);
            store.save_exchange(&exchange)?;
        }
        let saved_header = |store: &SqliteStore| -> Result<String> {
            Ok(store.connection().query_row(
                if indexed {
                    "SELECT details FROM session_event WHERE exchange_id='active' AND kind='exchange_opened'"
                } else {
                    "SELECT payload FROM exchange_record WHERE id='active'"
                },
                [],
                |row| row.get(0),
            )?)
        };
        let header = saved_header(&store)?;
        for (item, time) in [(&first, 40), (&second, 50)] {
            let update = apply(
                &mut exchange,
                item,
                ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
                time,
            )?;
            store.save_tool_lifecycle(&exchange, &update.tool_lifecycle.context("tool start")?)?;
        }
        let saved_metrics = serde_json::to_value(&exchange.metrics)?;
        let output = apply(
            &mut exchange,
            &first,
            ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append("prefix".into())),
            },
            51,
        )?;
        let background = apply(
            &mut exchange,
            &first,
            ItemEvent::Tool {
                event: ToolItemEvent::Backgrounded,
            },
            52,
        )?;
        let background = background.tool_lifecycle.context("background")?;
        let error = store
            .save_tool_lifecycle(&exchange, &background)
            .unwrap_err();
        assert!(error.to_string().contains("committed output prefix"));
        let loaded = store
            .load_provider_exchange("session", &address)?
            .context("owner")?;
        let (_, tool, execution) = loaded
            .tool_history_record(&background.call)
            .context("first tool")?;
        assert!(!execution.is_running_background(tool));
        assert_eq!(serde_json::to_value(&loaded.metrics)?, saved_metrics);
        store.save_tool_output_delta_behind(&exchange, &output.tool_output.context("output")?)?;
        store.save_tool_lifecycle(&exchange, &background)?;
        let loaded = store
            .load_provider_exchange("session", &address)?
            .context("owner")?;
        let turn = loaded.turn[0].id();
        let tool = loaded.tool(turn, &first).context("first tool")?;
        if indexed {
            assert!(tool.output.is_empty());
            let page = store.tool_output_page(&exchange.id, turn, first.as_str(), 0, 6)?;
            assert_eq!(page.output, "prefix");
            assert_eq!(page.total_chars, 6);
        } else {
            assert_eq!(tool.output.len(), 6);
        }
        assert_eq!(
            serde_json::to_value(&loaded.metrics)?,
            serde_json::to_value(&exchange.metrics)?
        );

        let completed = apply(
            &mut exchange,
            &first,
            ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                outcome: ToolOutcome::Succeeded,
                descriptor: None,
                output: Some("final".into()),
                changes: Default::default(),
            })),
            65,
        )?;
        store.save_tool_lifecycle(&exchange, &completed.tool_lifecycle.context("completion")?)?;
        let message = apply(
            &mut exchange,
            &message,
            ItemEvent::Message {
                event: MessageItemEvent::Delta(" prose".into()),
            },
            70,
        )?;
        let Some(crate::exchange::MessageUpdate::Appended(append)) = message.message else {
            anyhow::bail!("expected an accepted message append");
        };
        store.save_message_append(&exchange, append)?;
        store.settle_write_behind();
        assert_eq!(saved_header(&store)?, header);

        let reader = SqliteStore::read_only(root.path())?;
        let loaded = reader
            .load_provider_exchange("session", &address)?
            .context("owner")?;
        let turn = loaded.turn[0].id();
        assert_eq!(
            reader
                .tool_output_page(&exchange.id, turn, first.as_str(), 0, 32)?
                .output,
            "final"
        );
        assert_eq!(
            loaded.tool(turn, &first).context("first tool")?.state(),
            crate::turn::ToolState::Completed
        );
        assert_eq!(
            loaded.tool(turn, &second).context("second tool")?.state(),
            crate::turn::ToolState::Running
        );
        assert_eq!(
            serde_json::to_value(&loaded.metrics)?,
            serde_json::to_value(&exchange.metrics)?
        );

        if !indexed {
            store.save_exchange(&exchange)?;
            assert_ne!(saved_header(&store)?, header);
        }
        let remaining: i64 = reader.connection().query_row(
            if indexed {
                "SELECT count(*) FROM exchange WHERE id='active'"
            } else {
                "SELECT count(*) FROM exchange_tool_timing"
            },
            [],
            |row| row.get(0),
        )?;
        assert_eq!(remaining, 1);
        let loaded = reader
            .load_provider_exchange("session", &address)?
            .context("checkpointed owner")?;
        assert_eq!(
            serde_json::to_value(&loaded.metrics)?,
            serde_json::to_value(&exchange.metrics)?
        );
        Ok(())
    }
}
