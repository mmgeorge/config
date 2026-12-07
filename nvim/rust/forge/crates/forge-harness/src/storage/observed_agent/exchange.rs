use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde_json::{Value, json};

use crate::agent::ObservedAgentKey;
use crate::exchange::{Exchange, ExchangeMetrics, ToolClock};
use crate::provider::TurnAddress;
use crate::turn::{ToolAddress, ToolOutputText, TurnItem, TurnState};
use forge_provider_api::ItemId;

use super::super::{decode, encode};
use super::activity::Activity;
use super::{ledger, read_count, source, turn_header};

pub(super) struct TurnOwner {
    pub(super) id: String,
    pub(super) turn_id: String,
    pub(super) running: bool,
    pub(super) clock: ToolClock,
    pub(super) elapsed_ms: u64,
    pub(super) item_count: usize,
    pub(super) message_count: usize,
    pub(super) source_count: usize,
}

/// Resolve the fixed-size coordinates of one binding-qualified turn.
pub(super) fn owner(
    connection: &Connection,
    key: &ObservedAgentKey,
    id: &str,
    address: &TurnAddress,
) -> Result<Option<TurnOwner>> {
    let found: Option<(String, bool, String, u64, usize, usize, usize)> = connection
        .query_row(
            "SELECT turn_id,turn_running,clock,elapsed_ms,item_count,message_count,source_count FROM observed_exchange_record
         WHERE id=?1 AND binding_id=?2 AND agent_id=?3
           AND invocation_thread=?4 AND invocation_exchange=?5 AND invocation_turn=?6
           AND native_thread=?7 AND native_turn=?8",
            params![
                id,
                key.binding_id().as_str(),
                key.agent_id().as_str(),
                address.scope.thread_id.as_str(),
                address.scope.exchange_id.as_str(),
                address.scope.turn_id.as_str(),
                address.thread_id.as_str(),
                address.turn_id.as_str()
            ],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, read_count(row, 3)?,
                read_count(row, 4)?, read_count(row, 5)?, read_count(row, 6)?)),
        )
        .optional()?;
    found
        .map(
            |(turn_id, running, clock, elapsed_ms, item_count, message_count, source_count)| {
                Ok(TurnOwner {
                    id: id.to_owned(),
                    turn_id,
                    running,
                    clock: decode(&clock)?,
                    elapsed_ms,
                    item_count,
                    message_count,
                    source_count,
                })
            },
        )
        .transpose()
}

/// Read a single retained exchange at the caller's SQLite snapshot.
pub(super) fn load(connection: &Connection, key: &ObservedAgentKey, id: &str) -> Result<Exchange> {
    let (ordinal, turn_id, invocation_thread, invocation_exchange, invocation_turn, native_thread,
        native_turn, running, clock, elapsed_ms, item_count, message_count, source_count, activity, payload):
        (u64, String, String, String, String, String, String, bool, String, u64, usize, usize, usize, String, String) =
        connection.query_row(
            "SELECT ordinal,turn_id,invocation_thread,invocation_exchange,invocation_turn,native_thread,native_turn,
                    turn_running,clock,elapsed_ms,item_count,message_count,source_count,activity,payload
             FROM observed_exchange_record WHERE binding_id=?1 AND agent_id=?2 AND id=?3",
            params![key.binding_id().as_str(), key.agent_id().as_str(), id],
            |row| Ok((read_count(row, 0)?, row.get(1)?, row.get(2)?, row.get(3)?, row.get(4)?,
                row.get(5)?, row.get(6)?, row.get(7)?, row.get(8)?, read_count(row, 9)?,
                read_count(row, 10)?, read_count(row, 11)?, read_count(row, 12)?, row.get(13)?, row.get(14)?)),
        ).context("observed native turn has no durable exchange")?;
    let mut payload: Value = decode(&payload)?;
    let clock: ToolClock = decode(&clock)?;
    payload
        .as_object_mut()
        .context("observed exchange header is not an object")?
        .extend(
            crate::codec::to_value(clock.clock)?
                .as_object()
                .context("observed exchange clock is not an object")?
                .clone(),
        );
    let (tools, executions, active_tools) = hydrate_items(
        connection,
        id,
        &turn_id,
        item_count,
        message_count,
        &mut payload,
    )?;
    let metrics = payload
        .get_mut("metrics")
        .and_then(Value::as_object_mut)
        .context("observed exchange has no stored metrics")?;
    decode::<Activity>(&activity)?.hydrate(metrics, elapsed_ms, active_tools)?;
    let object = payload
        .as_object_mut()
        .context("observed exchange header is not an object")?;
    let mut metrics = object
        .remove("metrics")
        .context("observed exchange metrics disappeared")?;
    let turn = object
        .get_mut("turn")
        .and_then(Value::as_array_mut)
        .filter(|turns| turns.len() == 1)
        .context("observed accounting has no original turn")?;
    ledger::hydrate(connection, id, &mut turn[0], &mut metrics)?;
    object.insert("metrics".into(), metrics);
    let boundaries = source::hydrate(
        connection,
        id,
        &turn_id,
        source_count,
        &mut payload,
        tools,
        executions,
    )?;
    let exchange: Exchange = crate::codec::from_value(payload)?;
    ensure!(
        exchange.metrics.accounting_fingerprint() == ledger::fingerprint(connection, id)?,
        "observed accounting fingerprint disagrees with its retained reports"
    );
    let turn = exchange
        .turn
        .first()
        .filter(|_| exchange.turn.len() == 1)
        .context("observed exchange must own one native turn")?;
    let address = turn.provider();
    ensure!(
        exchange.id == id
            && exchange.ordinal == ordinal
            && turn.id() == turn_id
            && address.scope.thread_id.as_str() == invocation_thread
            && address.scope.exchange_id.as_str() == invocation_exchange
            && address.scope.turn_id.as_str() == invocation_turn
            && address.thread_id.as_str() == native_thread
            && address.turn_id.as_str() == native_turn
            && (turn.state() == TurnState::Running) == running
            && exchange.tool_clock().running == clock.running
            && exchange.tool_clock().completed_at_ms == clock.completed_at_ms,
        "observed exchange disagrees with its immutable durable owner"
    );
    for (node, boundary) in boundaries {
        ensure!(
            exchange.tool_boundary_at_source(&node) == boundary.as_deref(),
            "observed source disagrees with the tool admission boundary"
        );
    }
    Ok(exchange)
}

/// Read the child's exchanges in their original native admission order.
pub(super) fn list(connection: &Connection, key: &ObservedAgentKey) -> Result<Vec<Exchange>> {
    let mut statement = connection.prepare(
        "SELECT id FROM observed_exchange_record WHERE binding_id=?1 AND agent_id=?2 ORDER BY ordinal",
    )?;
    let ids: Vec<String> = statement
        .query_map(
            params![key.binding_id().as_str(), key.agent_id().as_str()],
            |row| row.get(0),
        )?
        .collect::<rusqlite::Result<_>>()?;
    ids.iter().map(|id| load(connection, key, id)).collect()
}

/// Get the next native exchange ordinal without visiting existing exchange content.
pub(super) fn next_ordinal(connection: &Connection, key: &ObservedAgentKey) -> Result<u64> {
    let last: u64 = connection.query_row(
        "SELECT coalesce((SELECT ordinal FROM observed_exchange_record
             WHERE binding_id=?1 AND agent_id=?2 ORDER BY ordinal DESC LIMIT 1),0)",
        params![key.binding_id().as_str(), key.agent_id().as_str()],
        |row| read_count(row, 0),
    )?;
    last.checked_add(1)
        .context("observed exchange ordinal exhausted")
}

/// Freeze moving display clocks at the last native publication without loading exchanges.
pub(super) fn freeze_clocks(
    connection: &Connection,
    key: &ObservedAgentKey,
    boundary_ms: i64,
) -> Result<()> {
    let mut statement = connection.prepare(
        "SELECT id,clock FROM observed_exchange_record WHERE binding_id=?1 AND agent_id=?2
           AND json_extract(clock,'$.clock.execution_started_at_ms') IS NOT NULL",
    )?;
    let clocks = statement
        .query_map(
            params![key.binding_id().as_str(), key.agent_id().as_str()],
            |row| Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?)),
        )?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    for (id, prior) in clocks {
        let mut clock: ToolClock = decode(&prior)?;
        clock.clock.pause(boundary_ms);
        let changed = connection.execute(
            "UPDATE observed_exchange_record SET clock=?3 WHERE id=?1 AND clock=?2",
            params![id, prior, encode(&clock)?],
        )?;
        ensure!(
            changed == 1,
            "observed exchange clock lost its durable predecessor"
        );
    }
    Ok(())
}

/// Choose which native item records the structural reduction changed.
#[derive(Clone, Copy)]
pub(super) enum Items<'item> {
    All,
    One(&'item ItemId),
    Unchanged,
}

pub(super) fn write(
    connection: &Connection,
    key: &ObservedAgentKey,
    exchange: &Exchange,
    items: Items<'_>,
) -> Result<()> {
    let turn = exchange
        .turn
        .first()
        .filter(|_| exchange.turn.len() == 1)
        .context("observed exchange must own one native turn")?;
    let address = turn.provider();
    let mut header = crate::codec::to_value(&exchange.history_header())?;
    header["turn"] = Value::Array(vec![turn_header::encode_turn_header(turn)?]);
    let metrics = header["metrics"]
        .as_object_mut()
        .context("observed metrics are not an object")?;
    Activity::split_from_header(metrics)?;
    ledger::strip_metrics(metrics);
    let item_count = turn.items().len();
    let message_count = turn
        .items()
        .iter()
        .filter(|item| matches!(item, TurnItem::Message { .. }))
        .count();
    let next_fingerprint = exchange.metrics.accounting_fingerprint();
    let prior_fingerprint: Option<[u8; 32]> = connection
        .query_row(
            "SELECT accounting_fingerprint FROM observed_exchange_record WHERE id=?1",
            [&exchange.id],
            |row| row.get(0),
        )
        .optional()?;
    let saved = connection.execute(
        "INSERT INTO observed_exchange_record(id,binding_id,agent_id,ordinal,turn_id,invocation_thread,
            invocation_exchange,invocation_turn,native_thread,native_turn,turn_running,clock,elapsed_ms,item_count,message_count,source_count,activity,accounting_fingerprint,payload)
         VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13,?14,?15,?16,?17,?18,?19)
         ON CONFLICT(id) DO UPDATE SET turn_running=excluded.turn_running,clock=excluded.clock,
            elapsed_ms=excluded.elapsed_ms,item_count=excluded.item_count,message_count=excluded.message_count,
            source_count=excluded.source_count,activity=excluded.activity,accounting_fingerprint=excluded.accounting_fingerprint,payload=excluded.payload
         WHERE observed_exchange_record.binding_id=excluded.binding_id
           AND observed_exchange_record.agent_id=excluded.agent_id AND observed_exchange_record.ordinal=excluded.ordinal
           AND observed_exchange_record.turn_id=excluded.turn_id
           AND observed_exchange_record.invocation_thread=excluded.invocation_thread
           AND observed_exchange_record.invocation_exchange=excluded.invocation_exchange
           AND observed_exchange_record.invocation_turn=excluded.invocation_turn
           AND observed_exchange_record.native_thread=excluded.native_thread
           AND observed_exchange_record.native_turn=excluded.native_turn",
        params![exchange.id, key.binding_id().as_str(), key.agent_id().as_str(), i64::try_from(exchange.ordinal)?, turn.id(),
            address.scope.thread_id.as_str(), address.scope.exchange_id.as_str(), address.scope.turn_id.as_str(),
            address.thread_id.as_str(), address.turn_id.as_str(), turn.state() == TurnState::Running,
            encode(&exchange.tool_clock())?, i64::try_from(exchange.metrics.observed_elapsed_ms)?,
            i64::try_from(item_count)?, i64::try_from(message_count)?, i64::try_from(exchange.source_node_count())?,
            encode(&Activity::from_metrics(&exchange.metrics))?, next_fingerprint.0.as_slice(), encode(&header)?],
    )?;
    ensure!(
        saved == 1,
        "observed exchange changed its original durable owner"
    );
    if prior_fingerprint != Some(next_fingerprint.0) {
        ledger::synchronize(connection, exchange, turn)?;
    }
    if matches!(items, Items::Unchanged) {
        return source::save(connection, exchange, turn);
    }
    for (ordinal, item) in turn.items().iter().enumerate() {
        let (
            native,
            local,
            kind,
            projection,
            execution,
            sequence,
            digest,
            hash_state,
            timing_active,
            text,
        ) = match item {
            TurnItem::Message { id } => {
                let message = turn
                    .message(id)
                    .context("observed message has no native owner")?;
                if matches!(items, Items::One(owned) if owned != message.provider_id()) {
                    continue;
                }
                let mut projection = crate::codec::to_value(&message.metadata())?;
                projection["has_visible_text"] = message.has_visible_text.into();
                (
                    message.provider_id().as_str(),
                    id.as_str(),
                    "message",
                    encode(&projection)?,
                    None,
                    message.append_sequence,
                    None,
                    None,
                    false,
                    message.text(),
                )
            }
            TurnItem::Tool { id } => {
                if matches!(items, Items::One(owned) if owned.as_str() != id) {
                    continue;
                }
                let call = ToolAddress {
                    turn: address.clone(),
                    item_id: ItemId::new(id.clone())?,
                };
                let (_, tool, execution) = exchange
                    .tool_history_record(&call)
                    .context("observed tool has no native owner")?;
                (
                    execution.item_id.as_str(),
                    id.as_str(),
                    "tool",
                    encode(&tool.history_metadata())?,
                    Some(encode(execution)?),
                    0,
                    Some(tool.output.digest()),
                    Some(tool.output.hash_state()),
                    exchange
                        .metrics
                        .tool_is_active(&ExchangeMetrics::tool_blocker_id(
                            turn.id(),
                            tool.id.as_str(),
                        )),
                    tool.output.as_ref(),
                )
            }
        };
        let saved = connection.execute(
            "INSERT INTO observed_item_record(exchange_id,item_id,local_id,ordinal,kind,projection,execution,
                bytes,characters,sequence,digest,hash_state,timing_active) VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13)
             ON CONFLICT(exchange_id,item_id) DO UPDATE SET projection=excluded.projection,execution=excluded.execution,
                bytes=excluded.bytes,characters=excluded.characters,sequence=excluded.sequence,
                digest=excluded.digest,hash_state=excluded.hash_state,timing_active=excluded.timing_active
             WHERE observed_item_record.local_id=excluded.local_id
               AND observed_item_record.ordinal=excluded.ordinal AND observed_item_record.kind=excluded.kind",
            params![exchange.id, native, local, i64::try_from(ordinal)?, kind, projection, execution,
                i64::try_from(text.len())?, i64::try_from(text.chars().count())?, i64::try_from(sequence)?, digest, hash_state, timing_active],
        )?;
        ensure!(
            saved == 1,
            "observed item changed its durable position or family"
        );
        replace_chunks(connection, &exchange.id, native, text)?;
    }
    source::save(connection, exchange, turn)
}

pub(super) fn replace_chunks(
    connection: &Connection,
    exchange_id: &str,
    item: &str,
    text: &str,
) -> Result<()> {
    connection.execute(
        "DELETE FROM observed_item_chunk WHERE exchange_id=?1 AND item_id=?2",
        params![exchange_id, item],
    )?;
    if !text.is_empty() {
        append_chunk(connection, exchange_id, item, 0, text)?;
    }
    Ok(())
}

pub(super) fn append_chunk(
    connection: &Connection,
    exchange_id: &str,
    item: &str,
    bytes: usize,
    text: &str,
) -> Result<()> {
    if text.is_empty() {
        return Ok(());
    }
    connection.execute(
        "INSERT INTO observed_item_chunk(exchange_id,item_id,byte_offset,text) VALUES(?1,?2,?3,?4)",
        params![exchange_id, item, i64::try_from(bytes)?, text],
    )?;
    Ok(())
}

pub(super) fn advance_elapsed(
    connection: &Connection,
    owner: &TurnOwner,
    elapsed_ms: u64,
) -> Result<()> {
    let changed = connection.execute(
        "UPDATE observed_exchange_record SET elapsed_ms=?2 WHERE id=?1 AND elapsed_ms=?3",
        params![
            owner.id,
            i64::try_from(elapsed_ms)?,
            i64::try_from(owner.elapsed_ms)?
        ],
    )?;
    ensure!(
        changed == 1,
        "observed exchange elapsed changed its durable predecessor"
    );
    Ok(())
}

fn hydrate_items(
    connection: &Connection,
    exchange_id: &str,
    turn_id: &str,
    item_count: usize,
    message_count: usize,
    header: &mut Value,
) -> Result<(
    serde_json::Map<String, Value>,
    serde_json::Map<String, Value>,
    Vec<Value>,
)> {
    let mut statement = connection.prepare(
        "SELECT item_id,local_id,ordinal,kind,projection,execution,bytes,characters,sequence,digest,hash_state,timing_active
         FROM observed_item_record WHERE exchange_id=?1 ORDER BY ordinal",
    )?;
    let mut rows = statement.query([exchange_id])?;
    let mut items = Vec::new();
    let mut messages = Vec::new();
    let mut tools = serde_json::Map::new();
    let mut executions = serde_json::Map::new();
    let mut active_tools = Vec::new();
    while let Some(row) = rows.next()? {
        let native: String = row.get(0)?;
        let local: String = row.get(1)?;
        let ordinal: usize = read_count(row, 2)?;
        ensure!(
            ordinal == items.len(),
            "observed native item order is discontinuous"
        );
        let kind: String = row.get(3)?;
        let raw_projection: String = row.get(4)?;
        let mut projection: Value = decode(&raw_projection)?;
        let bytes: usize = read_count(row, 6)?;
        let characters: usize = read_count(row, 7)?;
        let text = read_chunks(connection, exchange_id, &native, bytes)?;
        ensure!(
            text.chars().count() == characters && projection["id"] == local,
            "observed item summary disagrees with its metadata or stream"
        );
        if kind == "message" {
            ensure!(
                projection["provider_id"] == native
                    && projection["has_visible_text"] == text.chars().any(|ch| !ch.is_whitespace()),
                "observed message summary disagrees with its native item"
            );
            projection["text"] = text.into();
            projection["append_sequence"] = read_count::<u64>(row, 8)?.into();
            messages.push(projection);
        } else {
            ensure!(
                kind == "tool" && native == local,
                "observed tool identity changed"
            );
            let output = ToolOutputText::from(text.as_str());
            ensure!(
                output.digest() == row.get::<_, String>(9)?
                    && output.hash_state() == row.get::<_, Vec<u8>>(10)?,
                "observed tool output checkpoint disagrees with its stream"
            );
            projection["output"] = text.into();
            if row.get::<_, bool>(11)? {
                active_tools.push(ExchangeMetrics::tool_blocker_id(turn_id, &native).into());
            }
            tools.insert(native.clone(), projection);
            executions.insert(native, decode::<Value>(&row.get::<_, String>(5)?)?);
        }
        items.push(json!({"kind":kind,"id":local}));
    }
    let turn = header
        .get_mut("turn")
        .and_then(Value::as_array_mut)
        .filter(|turns| turns.len() == 1)
        .and_then(|turns| turns[0].as_object_mut())
        .context("observed exchange has no original turn header")?;
    ensure!(
        items.len() == item_count && messages.len() == message_count,
        "observed turn item counts changed"
    );
    turn.insert("item".into(), Value::Array(items));
    turn.insert("message".into(), Value::Array(messages));
    Ok((tools, executions, active_tools))
}

pub(super) fn read_chunks(
    connection: &Connection,
    exchange_id: &str,
    item: &str,
    bytes: usize,
) -> Result<String> {
    let mut statement = connection.prepare(
        "SELECT byte_offset,text FROM observed_item_chunk WHERE exchange_id=?1 AND item_id=?2 ORDER BY byte_offset",
    )?;
    let mut rows = statement.query(params![exchange_id, item])?;
    let mut text = String::new();
    while let Some(row) = rows.next()? {
        ensure!(
            read_count::<usize>(row, 0)? == text.len(),
            "observed item has a discontinuous byte offset"
        );
        text.push_str(&row.get::<_, String>(1)?);
    }
    ensure!(
        text.len() == bytes,
        "observed item body disagrees with its byte summary"
    );
    Ok(text)
}
