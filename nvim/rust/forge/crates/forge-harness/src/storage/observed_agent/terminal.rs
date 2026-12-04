use anyhow::{Context, Result, ensure};
use forge_provider_api::{ProviderEvent, TurnEvent};
use rusqlite::{Connection, params};
use serde::Deserialize;
use serde_json::Value;

use crate::exchange::{
    ExchangeMetrics, ExchangeOutcome, ExchangePhase, ExchangeQuestion, ExchangeState, TerminalTurn,
    ToolClock,
};
use crate::provider::TurnAddress;
use crate::turn::{Message, ToolCall, ToolExecution, ToolTurnFinish, TurnCompletion};

use super::super::{decode, encode};
use super::activity::Activity;
use super::exchange::TurnOwner;
use super::turn_header::{decode_turn_header, encode_turn_header};
use super::{ObservedAgentContent, ledger, read_count, source};

/// Commit one native terminal receipt and only the streaming or active records it settles.
pub(super) fn apply(
    connection: &Connection,
    owner: &TurnOwner,
    address: &TurnAddress,
    event: &ProviderEvent,
    now_ms: i64,
) -> Result<Option<ObservedAgentContent>> {
    let ProviderEvent::Turn {
        event: TurnEvent::Completed(completed),
        ..
    } = event
    else {
        return Ok(None);
    };
    let (prior, activity, clock): (String, String, String) = connection.query_row(
        "SELECT payload,activity,clock FROM observed_exchange_record WHERE id=?1",
        [&owner.id],
        |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
    )?;
    let mut header: Value = decode(&prior)?;
    let mut phase = ExchangePhase::deserialize(&header)?;
    let prior_state = phase.state();
    let outcome = ExchangeOutcome::for_native_turn_outcome(completed.result().outcome());
    let exchange_finished = matches!(phase, ExchangePhase::Finished(_));
    if exchange_finished {
        ensure!(
            phase.state() == outcome.state(),
            "completed exchange outcome cannot change"
        );
    }
    ensure!(
        phase.completed_at_ms() == owner.clock.completed_at_ms
            && (prior_state == ExchangeState::Running) == owner.clock.running,
        "observed terminal phase disagrees with its durable clock"
    );
    let mut turn_value = header
        .get("turn")
        .and_then(Value::as_array)
        .filter(|turns| turns.len() == 1)
        .context("observed native terminal must own exactly one turn")?[0]
        .clone();
    if let Some(retained) = turn_value.get("completed").filter(|value| !value.is_null()) {
        let retained: forge_provider_api::CompletedTurn =
            crate::codec::from_value(retained.clone())?;
        ensure!(
            turn_value["id"].as_str() == Some(owner.turn_id.as_str())
                && crate::codec::from_value::<TurnAddress>(turn_value["provider"].clone())?
                    == *address,
            "retained terminal changed its original owner"
        );
        ensure!(
            retained == *completed,
            "collected turn result cannot change"
        );
        if exchange_finished && header["provider_retry"].is_null() {
            return Ok(Some(ObservedAgentContent::Boundary {
                exchange_id: owner.id.clone(),
            }));
        }
        // Reconcile uncommon retained termination states with the complete reducer.
        return Ok(None);
    }
    let mut metrics_value = header
        .get("metrics")
        .cloned()
        .context("observed terminal has no accounting ledger")?;
    ledger::hydrate(connection, &owner.id, &mut turn_value, &mut metrics_value)?;
    let mut turn = decode_turn_header(turn_value, owner, address)?;
    let mut messages = streaming_messages(connection, owner)?;
    let turn_completion = turn
        .prepare_completion_with_streaming(
            completed,
            messages
                .iter()
                .map(|record| (&record.message, record.bytes)),
        )?
        .context("observed native terminal did not prepare a receipt")?;
    let affected_tools = unsettled_tools(connection, owner)?;
    let mut tool_blockers: Vec<_> = affected_tools
        .iter()
        .filter(|record| record.active)
        .map(|record| record.id.clone())
        .collect();
    tool_blockers.sort_unstable();
    let blocker_ids: Vec<_> = tool_blockers
        .iter()
        .map(|id| ExchangeMetrics::tool_blocker_id(&owner.turn_id, id))
        .collect();
    decode::<Activity>(&activity)?.hydrate(
        metrics_value
            .as_object_mut()
            .context("invalid observed accounting ledger")?,
        owner.elapsed_ms,
        blocker_ids.iter().cloned().map(Value::String).collect(),
    )?;
    let mut metrics: ExchangeMetrics = crate::codec::from_value(metrics_value)?;
    ensure!(
        metrics.accounting_fingerprint() == ledger::fingerprint(connection, &owner.id)?,
        "observed terminal changed its retained accounting fingerprint"
    );
    let usage = metrics.prepare_usage_completion(address, completed.result())?;
    metrics
        .project_usage_completion(&usage)
        .context("observed terminal usage lost its ledger predecessor")?;
    let observed_elapsed = owner.clock.elapsed(now_ms);
    for blocker in blocker_ids {
        metrics.block(blocker, false, observed_elapsed);
    }
    metrics.observe_elapsed(observed_elapsed);
    turn.apply_completion_header(&turn_completion);
    turn.set_usage(metrics.turn_usage(address));
    for (position, previous, report) in usage.records() {
        ledger::write_report(connection, &owner.id, position, previous, report)?;
    }
    if let Some((position, duration)) = usage.duration() {
        ledger::write_completion(connection, &owner.id, position, duration)?;
    }

    let completed_at = completed.result().completed_at_ms();
    write_messages(connection, owner, &turn_completion, &mut messages)?;
    let tool_finishes = write_tools(
        connection,
        owner,
        address,
        completed.result().outcome(),
        completed_at,
        affected_tools,
    )?;
    let mut clock_state = owner.clock.clock;
    if !exchange_finished {
        clock_state.pause(completed_at);
        metrics.settle(clock_state.duration_ms());
        phase.complete(outcome, completed_at);
        let mut question = ExchangeQuestion::deserialize(&header)?;
        question.set_waiting(false);
        overlay(&mut header, &question)?;
        header["collection"] = Value::Null;
    }
    overlay(&mut header, &phase)?;
    header["provider_retry"] = Value::Null;
    header["turn"][0] = encode_turn_header(&turn)?;
    let mut metrics_value = crate::codec::to_value(&metrics)?;
    Activity::split_from_header(
        metrics_value
            .as_object_mut()
            .context("invalid terminal metrics header")?,
    )?;
    ledger::strip_metrics(
        metrics_value
            .as_object_mut()
            .context("invalid observed accounting header")?,
    );
    header["metrics"] = metrics_value;
    let next_clock = ToolClock {
        clock: clock_state,
        running: false,
        completed_at_ms: phase.completed_at_ms(),
    };
    let source_predecessor = source::predecessor(connection, &owner.id, owner.source_count)?;
    let (previous_accounting, next_accounting) = usage.fingerprints();
    let changed = connection.execute(
        "UPDATE observed_exchange_record SET turn_running=0,payload=?5,activity=?6,clock=?7,elapsed_ms=?8,accounting_fingerprint=?10
         WHERE id=?1 AND payload=?2 AND activity=?3 AND clock=?4 AND elapsed_ms=?9 AND accounting_fingerprint=?11",
        params![owner.id, prior, activity, clock, encode(&header)?, encode(&Activity::from_metrics(&metrics))?, encode(&next_clock)?,
            i64::try_from(metrics.observed_elapsed_ms)?, i64::try_from(owner.elapsed_ms)?, next_accounting.0.as_slice(), previous_accounting.0.as_slice()],
    )?;
    ensure!(
        changed == 1,
        "observed terminal changed its durable header predecessor"
    );
    Ok(Some(ObservedAgentContent::Terminal {
        exchange_id: owner.id.clone(),
        terminal: Box::new(TerminalTurn::observed(
            turn_completion,
            usage,
            tool_finishes,
            tool_blockers,
            observed_elapsed,
            now_ms,
            &owner.clock,
            prior_state,
            owner.source_count,
            source_predecessor,
        )),
        item_count: owner.item_count,
        prior_elapsed_ms: owner.elapsed_ms,
    }))
}

fn overlay(header: &mut Value, fields: &impl serde::Serialize) -> Result<()> {
    let value = crate::codec::to_value(fields)?;
    header
        .as_object_mut()
        .context("observed terminal header is not an object")?
        .extend(
            value
                .as_object()
                .context("observed terminal fields are not an object")?
                .clone(),
        );
    Ok(())
}

struct StreamingMessage {
    projection: String,
    bytes: usize,
    message: Message,
}

fn streaming_messages(connection: &Connection, owner: &TurnOwner) -> Result<Vec<StreamingMessage>> {
    let mut statement = connection.prepare(
        "SELECT item_id,local_id,projection,bytes,sequence FROM observed_item_record
          WHERE exchange_id=?1 AND kind='message' AND json_extract(projection,'$.state')='streaming'
          ORDER BY ordinal DESC",
    )?;
    let mut rows = statement.query([&owner.id])?;
    let mut messages = Vec::new();
    while let Some(row) = rows.next()? {
        let item: String = row.get(0)?;
        let local: String = row.get(1)?;
        let projection: String = row.get(2)?;
        let mut metadata: Value = decode(&projection)?;
        let visible = metadata["has_visible_text"]
            .as_bool()
            .context("streaming message has no visibility summary")?;
        metadata["text"] = "".into();
        let mut message: Message = crate::codec::from_value(metadata)?;
        ensure!(
            message.id() == local && message.provider_id().as_str() == item,
            "observed terminal streaming message changed its original owner"
        );
        message.has_visible_text = visible;
        message.append_sequence = read_count(row, 4)?;
        messages.push(StreamingMessage {
            projection,
            bytes: read_count(row, 3)?,
            message,
        });
    }
    Ok(messages)
}

fn write_messages(
    connection: &Connection,
    owner: &TurnOwner,
    terminal: &TurnCompletion,
    messages: &mut [StreamingMessage],
) -> Result<()> {
    ensure!(
        terminal.streaming_messages().count() == messages.len(),
        "observed terminal lost a streaming message"
    );
    for (finish, record) in terminal.streaming_messages().zip(messages.iter_mut().rev()) {
        let message = &mut record.message;
        let previous_role = message.role();
        ensure!(
            finish.id == message.id()
                && finish.provider_id == *message.provider_id()
                && finish.bytes == record.bytes,
            "observed terminal streaming order changed"
        );
        finish.apply_to(message);
        let mut projection = crate::codec::to_value(message.metadata())?;
        projection["has_visible_text"] = message.has_visible_text.into();
        let changed = connection.execute(
            "UPDATE observed_item_record SET projection=?7 WHERE exchange_id=?1 AND item_id=?2 AND local_id=?3
             AND projection=?4 AND bytes=?5 AND sequence=?6 AND kind='message'",
            params![owner.id, message.provider_id().as_str(), message.id(), record.projection, i64::try_from(record.bytes)?,
                i64::try_from(message.append_sequence)?, encode(&projection)?],
        )?;
        ensure!(
            changed == 1,
            "observed terminal changed its streaming predecessor"
        );
        if previous_role != message.role() {
            let boundary = source::message_boundary(message);
            let node = format!("{}:content:{}", owner.turn_id, message.id());
            let changed = connection.execute(
                "UPDATE observed_source_node SET boundary=?4 WHERE exchange_id=?1 AND native_item_id=?2 AND node_id=?3",
                params![owner.id, message.provider_id().as_str(), node, boundary],
            )?;
            ensure!(
                changed == 1,
                "observed terminal message lost its durable source"
            );
        }
    }
    Ok(())
}

struct UnsettledTool {
    id: String,
    projection: String,
    execution: String,
    active: bool,
}

fn unsettled_tools(connection: &Connection, owner: &TurnOwner) -> Result<Vec<UnsettledTool>> {
    let mut statement = connection.prepare(
        "SELECT item.item_id,item.projection,item.execution,item.timing_active,anchor.ordinal
         FROM observed_item_record AS item
         LEFT JOIN observed_tool_location AS location ON item.exchange_id=location.exchange_id AND item.item_id=location.item_id
         LEFT JOIN observed_source_node AS anchor ON item.exchange_id=anchor.exchange_id AND location.anchor_node_id=anchor.node_id
         WHERE item.exchange_id=?1 AND item.kind='tool' AND (item.timing_active=1 OR json_extract(item.projection,'$.state')='running')
         ORDER BY json_extract(item.projection,'$.started_at_ms'),anchor.ordinal,location.group_ordinal,location.item_ordinal",
    )?;
    let mut rows = statement.query([&owner.id])?;
    let mut tools = Vec::new();
    while let Some(row) = rows.next()? {
        ensure!(
            row.get::<_, Option<i64>>(4)?.is_some(),
            "unsettled observed tool has no commentary placement"
        );
        tools.push(UnsettledTool {
            id: row.get(0)?,
            projection: row.get(1)?,
            execution: row.get(2)?,
            active: row.get(3)?,
        });
    }
    Ok(tools)
}

fn write_tools(
    connection: &Connection,
    owner: &TurnOwner,
    address: &TurnAddress,
    outcome: crate::turn::TurnOutcome,
    completed_at: i64,
    tools: Vec<UnsettledTool>,
) -> Result<Vec<ToolTurnFinish>> {
    let instant = owner.clock.instant(completed_at);
    let mut finishes = Vec::new();
    for record in tools {
        let mut tool: ToolCall = decode(&record.projection)?;
        let mut execution: ToolExecution = decode(&record.execution)?;
        ensure!(
            tool.id == record.id
                && execution.item_id.as_str() == record.id
                && execution.address == *address,
            "observed terminal tool changed its original owner"
        );
        let finish = ToolTurnFinish::prepare(&tool, &execution, outcome, instant);
        if let Some(finish) = &finish {
            finish.apply(&mut tool, &mut execution);
        }
        if finish.is_some() || record.active {
            let projection = if finish.is_some() {
                encode(&tool.history_metadata())?
            } else {
                record.projection.clone()
            };
            let execution = if finish.is_some() {
                encode(&execution)?
            } else {
                record.execution.clone()
            };
            let changed = connection.execute(
                "UPDATE observed_item_record SET projection=?6,execution=?7,timing_active=0
                 WHERE exchange_id=?1 AND item_id=?2 AND projection=?3 AND execution=?4 AND timing_active=?5 AND kind='tool'",
                params![owner.id, record.id, record.projection, record.execution, record.active, projection, execution],
            )?;
            ensure!(
                changed == 1,
                "observed terminal tool lost its durable predecessor"
            );
        }
        finishes.extend(finish);
    }
    Ok(finishes)
}
