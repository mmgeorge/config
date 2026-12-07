use std::collections::BTreeSet;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, params};
use serde::{Deserialize, Serialize};
use serde_json::Value;

use crate::exchange::{Exchange, ToolClock, close_activity_interval};

#[derive(Deserialize, Serialize)]
struct StoredClock {
    #[serde(flatten)]
    tool: ToolClock,
    cancellation_requested: bool,
    collection: Option<crate::exchange::ExchangeCollection>,
}

pub(super) fn encode_clock(exchange: &Exchange) -> Result<String> {
    encode_clock_with_cancellation(exchange, exchange.cancellation_requested)
}

pub(in crate::storage) fn encode_clock_with_cancellation(
    exchange: &Exchange,
    cancellation_requested: bool,
) -> Result<String> {
    Ok(serde_json::to_string(&StoredClock {
        tool: exchange.tool_clock(),
        cancellation_requested,
        collection: exchange.collection,
    })?)
}

/// Change the clock of a resumed exchange without rewriting its occupancy payload.
pub(in crate::storage) fn resume_clock(
    connection: &Connection,
    exchange: &Exchange,
    previous: &crate::exchange::ExchangeResumePredecessor<'_>,
) -> Result<()> {
    let before = super::super::encode(&StoredClock {
        tool: ToolClock {
            clock: previous.clock,
            ..exchange.tool_clock()
        },
        cancellation_requested: exchange.cancellation_requested,
        collection: previous.collection,
    })?;
    let updated = connection.execute(
        "UPDATE exchange_tool_timing SET clock=?3 WHERE exchange_id=?1 AND clock=?2",
        params![exchange.id, before, encode_clock(exchange)?],
    )?;
    ensure!(updated == 1, "resume lost its durable clock predecessor");
    Ok(())
}

/// Retain the scalar occupancy clock independently of the exchange's accounting ledger.
#[derive(Serialize, Deserialize)]
struct Timing {
    observed_elapsed_ms: u64,
    blocked_duration_ms: u64,
    blocked_started_ms: Option<u64>,
    timing_complete: bool,
    tool_duration_ms: u64,
    tool_started_ms: Option<u64>,
    active_tools: usize,
    blockers: usize,
}

pub(super) fn initialize(connection: &Connection) -> Result<()> {
    connection.execute_batch(
        "CREATE TABLE IF NOT EXISTS exchange_tool_timing (
            exchange_id TEXT PRIMARY KEY NOT NULL REFERENCES exchange_record(id) ON DELETE CASCADE,
            clock TEXT NOT NULL,
            payload TEXT NOT NULL
        )",
    )?;
    Ok(())
}

pub(super) fn save(connection: &Connection, exchange: &Exchange) -> Result<()> {
    let metrics = &exchange.metrics;
    let (active_tools, blockers) = metrics.activity_counts();
    let timing = Timing {
        observed_elapsed_ms: metrics.observed_elapsed_ms,
        blocked_duration_ms: metrics.blocked_duration_ms,
        blocked_started_ms: metrics.blocked_started_ms,
        timing_complete: metrics.timing_complete,
        tool_duration_ms: metrics.tool_duration_ms,
        tool_started_ms: metrics.tool_started_ms,
        active_tools,
        blockers,
    };
    connection.execute(
        "INSERT INTO exchange_tool_timing VALUES(?1,?2,?3)
         ON CONFLICT(exchange_id) DO UPDATE SET clock=excluded.clock,payload=excluded.payload",
        params![
            exchange.id,
            encode_clock(exchange)?,
            serde_json::to_string(&timing)?
        ],
    )?;
    Ok(())
}

/// Check the clock and active membership before settling the final interval.
pub(super) fn verify_settlement_predecessor(
    connection: &Connection,
    exchange: &Exchange,
    settlement: &crate::exchange::CheckpointSettlement<'_>,
) -> Result<()> {
    let clock = serde_json::to_string(&StoredClock {
        tool: ToolClock {
            clock: settlement.clock,
            running: settlement.phase.state() == crate::exchange::ExchangeState::Running,
            completed_at_ms: settlement.phase.completed_at_ms(),
        },
        cancellation_requested: exchange.cancellation_requested,
        collection: settlement.collection,
    })?;
    let (active_tools, blockers) = settlement.activity_count;
    let current: bool = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM exchange_tool_timing WHERE exchange_id=?1 AND clock=?2
          AND json_extract(payload,'$.active_tools')=?3 AND json_extract(payload,'$.blockers')=?4
          AND json_extract(payload,'$.observed_elapsed_ms')<=?5)",
        params![
            exchange.id,
            clock,
            i64::try_from(active_tools)?,
            i64::try_from(blockers)?,
            i64::try_from(exchange.metrics.observed_elapsed_ms)?,
        ],
        |row| row.get(0),
    )?;
    ensure!(
        current,
        "exchange settlement lost its durable timing predecessor"
    );
    Ok(())
}

/// Check that a question transition still owns the clock and blocker interval it observed.
pub(super) fn verify_wait_predecessor(
    connection: &Connection,
    exchange: &Exchange,
    previous_clock: crate::exchange::ExchangeClock,
    previous_blockers: usize,
    previous_occupancy: Option<(u64, Option<u64>)>,
) -> Result<()> {
    let (clock, payload): (String, String) = connection
        .query_row(
            "SELECT clock,payload FROM exchange_tool_timing WHERE exchange_id=?1",
            [&exchange.id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .context("wait transition has no durable timing")?;
    let previous: StoredClock = serde_json::from_str(&clock)?;
    let timing: Timing = serde_json::from_str(&payload)?;
    let next = exchange.tool_clock();
    ensure!(
        previous.tool.clock == previous_clock
            && previous.tool.running == next.running
            && previous.tool.completed_at_ms == next.completed_at_ms
            && previous.collection == exchange.collection
            && previous.cancellation_requested == exchange.cancellation_requested
            && timing.blockers == previous_blockers
            && timing.active_tools == exchange.metrics.activity_counts().0
            && timing.observed_elapsed_ms <= exchange.metrics.observed_elapsed_ms
            && previous_occupancy.is_none_or(|(duration, started)| {
                timing.blocked_duration_ms == duration && timing.blocked_started_ms == started
            }),
        "durable wait transition lost its clock predecessor"
    );
    Ok(())
}

/// Advance the occupancy clock for a completed tool without reading other owners.
pub(super) fn complete(
    connection: &Connection,
    exchange: &str,
    payload: &str,
    clock: &ToolClock,
    active: bool,
    now_ms: i64,
) -> Result<u64> {
    let elapsed = clock.elapsed(now_ms);
    release_tools(connection, exchange, payload, usize::from(active), elapsed)?;
    Ok(elapsed)
}

pub(super) fn release_tools(
    connection: &Connection,
    exchange: &str,
    payload: &str,
    released: usize,
    elapsed: u64,
) -> Result<()> {
    let mut timing: Timing = serde_json::from_str(payload).context("decode stored tool timing")?;
    if released != 0 {
        timing.active_tools = timing
            .active_tools
            .checked_sub(released)
            .context("missing active tool")?;
        if timing.active_tools == 0 {
            close_activity_interval(
                &mut timing.tool_started_ms,
                &mut timing.tool_duration_ms,
                elapsed,
            );
        }
    }
    release_blockers(connection, exchange, payload, timing, released, elapsed)
}

/// Release one header-owned blocker while preserving the durable clock and tool intervals.
pub(in crate::storage) fn release_non_tool_blocker(
    connection: &Connection,
    exchange: &str,
    remaining_non_tools: usize,
    elapsed: u64,
) -> Result<()> {
    let payload: String = connection
        .query_row(
            "SELECT payload FROM exchange_tool_timing WHERE exchange_id=?1",
            [exchange],
            |row| row.get(0),
        )
        .context("released blocker has no durable exchange timing")?;
    let timing: Timing = serde_json::from_str(&payload).context("decode stored tool timing")?;
    ensure!(
        timing
            .blockers
            .checked_sub(timing.active_tools)
            .and_then(|count| count.checked_sub(1))
            == Some(remaining_non_tools),
        "remaining non-tool blockers disagree with durable activity timing"
    );
    release_blockers(connection, exchange, &payload, timing, 1, elapsed)
}

fn release_blockers(
    connection: &Connection,
    exchange: &str,
    previous: &str,
    mut timing: Timing,
    released: usize,
    elapsed: u64,
) -> Result<()> {
    timing.observed_elapsed_ms = timing.observed_elapsed_ms.max(elapsed);
    if released != 0 {
        timing.blockers = timing
            .blockers
            .checked_sub(released)
            .context("missing active blocker")?;
        if timing.blockers == 0 {
            close_activity_interval(
                &mut timing.blocked_started_ms,
                &mut timing.blocked_duration_ms,
                elapsed,
            );
        }
    }
    let updated = connection.execute(
        "UPDATE exchange_tool_timing SET payload=?2 WHERE exchange_id=?1 AND payload=?3",
        params![exchange, serde_json::to_string(&timing)?, previous],
    )?;
    ensure!(
        updated == 1,
        "durable exchange timing changed before blocker release"
    );
    Ok(())
}

pub(super) fn hydrate(
    connection: &Connection,
    exchange: &str,
    record: &mut Value,
    active_tools: BTreeSet<String>,
) -> Result<()> {
    let (clock, payload): (String, String) = connection
        .query_row(
            "SELECT clock,payload FROM exchange_tool_timing WHERE exchange_id=?1",
            [exchange],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .context("stored exchange has no tool timing")?;
    let clock: StoredClock =
        serde_json::from_str(&clock).context("decode stored exchange clock")?;
    let Value::Object(coordinates) = serde_json::to_value(clock.tool.clock)? else {
        unreachable!("the exchange clock serializes as a record");
    };
    record
        .as_object_mut()
        .context("exchange metadata is not an object")?
        .extend(coordinates);
    record["cancellation_requested"] = clock.cancellation_requested.into();
    record["collection"] = serde_json::to_value(clock.collection)?;
    let metrics = &mut record["metrics"];
    let mut timing: Timing = serde_json::from_str(&payload).context("decode stored tool timing")?;
    timing.observed_elapsed_ms = timing.observed_elapsed_ms.max(
        metrics["observed_elapsed_ms"]
            .as_u64()
            .context("stored exchange has no elapsed coordinate")?,
    );
    let metrics = metrics
        .as_object_mut()
        .context("stored exchange has no metrics")?;
    let blockers = metrics
        .get_mut("blocker")
        .context("stored metrics have no activity membership")?;
    let mut members: BTreeSet<String> = serde_json::from_value(std::mem::take(blockers))?;
    members.retain(|id| !id.starts_with("tool:"));
    ensure!(
        timing.active_tools == active_tools.len()
            && timing.blockers == members.len() + active_tools.len(),
        "stored tool timing and activity disagree"
    );
    members.extend(active_tools.iter().cloned());
    *blockers = serde_json::to_value(members)?;
    metrics.insert("tool".into(), serde_json::to_value(active_tools)?);
    let Value::Object(mut scalars) = serde_json::to_value(timing)? else {
        unreachable!("tool timing is a record")
    };
    scalars.remove("active_tools");
    scalars.remove("blockers");
    metrics.extend(scalars);
    Ok(())
}

/// Observe running background metadata and restore the occupied interval if settlement closed it.
pub(super) fn activate_background_tool(
    connection: &Connection,
    exchange: &str,
    payload: &str,
    was_active: bool,
    elapsed_ms: u64,
) -> Result<()> {
    let mut timing: Timing = serde_json::from_str(payload).context("decode stored tool timing")?;
    timing.observed_elapsed_ms = timing.observed_elapsed_ms.max(elapsed_ms);
    if !was_active {
        timing.active_tools = timing
            .active_tools
            .checked_add(1)
            .context("too many active tools")?;
        timing.blockers = timing
            .blockers
            .checked_add(1)
            .context("too many active blockers")?;
        timing.tool_started_ms.get_or_insert(elapsed_ms);
        timing.blocked_started_ms.get_or_insert(elapsed_ms);
    }
    let updated = connection.execute(
        "UPDATE exchange_tool_timing SET payload=?2 WHERE exchange_id=?1",
        params![exchange, serde_json::to_string(&timing)?],
    )?;
    ensure!(
        updated == 1,
        "background tool observation has no durable exchange timing"
    );
    Ok(())
}
