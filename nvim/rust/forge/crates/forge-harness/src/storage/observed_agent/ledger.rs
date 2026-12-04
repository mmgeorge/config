use anyhow::{Context, Result, ensure};
use forge_provider_api::{TurnAddress, TurnUsageReport};
use rusqlite::{Connection, OptionalExtension, params};
use serde_json::{Map, Value, json};

use crate::exchange::{AccountingFingerprint, Exchange, RetainedUsage, UsageMutation};
use crate::turn::Turn;

use super::super::{decode, encode};
use super::exchange::TurnOwner;
use super::read_count;

pub(super) enum PreparedUsage {
    Reload,
    Duplicate,
    Mutation(UsageMutation),
}

/// Certify a retained receipt against the single original ledger and report identity.
pub(super) fn prepare(
    connection: &Connection,
    owner: &TurnOwner,
    address: &TurnAddress,
    received: &TurnUsageReport,
    candidate: Option<RetainedUsage>,
) -> Result<PreparedUsage> {
    let Some(candidate) = candidate else {
        return Ok(PreparedUsage::Reload);
    };
    if candidate.exchange_id != owner.id
        || candidate.turn_id != owner.turn_id
        || candidate.turn_count != 1
        || candidate.fingerprint != fingerprint(connection, &owner.id)?
    {
        return Ok(PreparedUsage::Reload);
    }
    let prior: Option<(usize, String)> = connection.query_row(
        "SELECT position,payload FROM observed_usage_report WHERE exchange_id=?1 AND report_id=?2",
        params![owner.id, received.report_id().as_str()], |row| Ok((read_count(row, 0)?, row.get(1)?)),
    ).optional()?;
    let (position, previous, merged) = if let Some((position, raw)) = prior {
        let previous: TurnUsageReport = decode(&raw)?;
        let mut merged = previous.clone();
        if !merged.merge(received)? {
            return Ok(if candidate.mutation.is_none() {
                PreparedUsage::Duplicate
            } else {
                PreparedUsage::Reload
            });
        }
        (position, Some(previous), merged)
    } else {
        (
            next_position(connection, &owner.id)?,
            None,
            received.clone(),
        )
    };
    let Some(mutation) = candidate.mutation else {
        return Ok(PreparedUsage::Reload);
    };
    let (retained_position, retained, next) = mutation.record();
    if mutation.address() == address
        && retained_position == position
        && retained == previous.as_ref()
        && next == &merged
        && mutation.fingerprints().0 == candidate.fingerprint
    {
        Ok(PreparedUsage::Mutation(mutation))
    } else {
        Ok(PreparedUsage::Reload)
    }
}

pub(super) fn fingerprint(
    connection: &Connection,
    exchange: &str,
) -> Result<AccountingFingerprint> {
    let stored: [u8; 32] = connection.query_row(
        "SELECT accounting_fingerprint FROM observed_exchange_record WHERE id=?1",
        [exchange],
        |row| row.get(0),
    )?;
    Ok(AccountingFingerprint(stored))
}

pub(super) fn advance(
    connection: &Connection,
    owner: &TurnOwner,
    elapsed_ms: u64,
    (previous, next): (AccountingFingerprint, AccountingFingerprint),
) -> Result<()> {
    let changed = connection.execute(
        "UPDATE observed_exchange_record SET accounting_fingerprint=?3,elapsed_ms=?4
         WHERE id=?1 AND accounting_fingerprint=?2 AND elapsed_ms=?5",
        params![
            owner.id,
            previous.0.as_slice(),
            next.0.as_slice(),
            i64::try_from(elapsed_ms)?,
            i64::try_from(owner.elapsed_ms)?
        ],
    )?;
    ensure!(
        changed == 1,
        "observed accounting lost its durable ledger predecessor"
    );
    Ok(())
}

pub(super) fn write_report(
    connection: &Connection,
    exchange: &str,
    position: usize,
    previous: Option<&TurnUsageReport>,
    report: &TurnUsageReport,
) -> Result<()> {
    let changed = if let Some(previous) = previous {
        connection.execute(
            "UPDATE observed_usage_report SET payload=?5 WHERE exchange_id=?1 AND position=?2 AND report_id=?3 AND payload=?4",
            params![exchange, i64::try_from(position)?, report.report_id().as_str(), encode(previous)?, encode(report)?],
        )?
    } else {
        ensure!(
            position == next_position(connection, exchange)?,
            "observed report lost its ordered accounting tail"
        );
        connection.execute(
            "INSERT INTO observed_usage_report(exchange_id,position,report_id,payload) VALUES(?1,?2,?3,?4)",
            params![exchange, i64::try_from(position)?, report.report_id().as_str(), encode(report)?],
        )?
    };
    ensure!(
        changed == 1,
        "observed report changed its durable identity or predecessor"
    );
    Ok(())
}

fn next_position(connection: &Connection, exchange: &str) -> Result<usize> {
    let last: Option<usize> = connection.query_row(
        "SELECT position FROM observed_usage_report WHERE exchange_id=?1 ORDER BY position DESC LIMIT 1",
        [exchange], |row| read_count(row, 0),
    ).optional()?;
    last.map_or(Ok(0), |last| {
        last.checked_add(1)
            .context("observed report position exhausted")
    })
}

pub(super) fn write_completion(
    connection: &Connection,
    exchange: &str,
    position: usize,
    duration: Option<u64>,
) -> Result<()> {
    ensure!(
        position == 0,
        "observed exchange can own only one completion timing"
    );
    let text = duration.map(|duration| duration.to_string());
    connection.execute(
        "INSERT INTO observed_usage_completion(exchange_id,reported_duration_ms) VALUES(?1,?2)
         ON CONFLICT(exchange_id) DO NOTHING",
        params![exchange, text],
    )?;
    let retained: Option<String> = connection.query_row(
        "SELECT reported_duration_ms FROM observed_usage_completion WHERE exchange_id=?1",
        [exchange],
        |row| row.get(0),
    )?;
    ensure!(
        text == retained,
        "observed completion timing changed its durable value"
    );
    Ok(())
}

/// Synchronize accounting only at a deliberate structural exchange save.
pub(super) fn synchronize(connection: &Connection, exchange: &Exchange, turn: &Turn) -> Result<()> {
    for (position, (address, report)) in exchange.metrics.history_reports().enumerate() {
        ensure!(
            address == turn.provider(),
            "observed report crossed its original turn"
        );
        let saved = connection.execute(
            "INSERT INTO observed_usage_report(exchange_id,position,report_id,payload) VALUES(?1,?2,?3,?4)
             ON CONFLICT(exchange_id,position) DO UPDATE SET payload=excluded.payload WHERE report_id=excluded.report_id",
            params![exchange.id, i64::try_from(position)?, report.report_id().as_str(), encode(report)?],
        )?;
        ensure!(
            saved == 1,
            "observed report changed its original accounting position"
        );
    }
    for (position, (address, duration)) in exchange.metrics.history_completions().enumerate() {
        ensure!(
            address == turn.provider(),
            "observed completion timing crossed its original turn"
        );
        write_completion(connection, &exchange.id, position, duration)?;
    }
    Ok(())
}

/// Restore both views of the same normalized report and completion records.
pub(super) fn hydrate(
    connection: &Connection,
    exchange: &str,
    turn: &mut Value,
    metrics: &mut Value,
) -> Result<()> {
    let address = turn
        .get("provider")
        .cloned()
        .context("observed usage has no original turn address")?;
    let mut statement = connection.prepare(
        "SELECT report_id,position,payload FROM observed_usage_report WHERE exchange_id=?1 ORDER BY position",
    )?;
    let mut rows = statement.query([exchange])?;
    let mut reports = Vec::new();
    let mut turn_reports = Map::new();
    while let Some(row) = rows.next()? {
        let id: String = row.get(0)?;
        ensure!(
            read_count::<usize>(row, 1)? == reports.len(),
            "observed report order is discontinuous"
        );
        let report: TurnUsageReport = decode(&row.get::<_, String>(2)?)?;
        ensure!(
            report.report_id().as_str() == id,
            "observed report changed its own identity"
        );
        let value = crate::codec::to_value(&report)?;
        reports.push(json!({"address": &address, "report": &value}));
        turn_reports.insert(id, value);
    }
    let duration: Option<Option<String>> = connection
        .query_row(
            "SELECT reported_duration_ms FROM observed_usage_completion WHERE exchange_id=?1",
            [exchange],
            |row| row.get(0),
        )
        .optional()?;
    let mut completed = Vec::new();
    if let Some(duration) = duration {
        let duration = duration
            .map(|text| {
                let value: u64 = text
                    .parse()
                    .context("invalid observed completion duration")?;
                ensure!(
                    value.to_string() == text,
                    "observed completion duration is not canonical"
                );
                Ok(value)
            })
            .transpose()?;
        completed.push(json!({"address": address, "reported_duration_ms": duration}));
    }
    turn.as_object_mut()
        .context("observed accounting turn is not an object")?
        .insert("usage_reports".into(), Value::Object(turn_reports));
    let metrics = metrics
        .as_object_mut()
        .context("observed accounting metrics are not an object")?;
    metrics.insert("reports".into(), Value::Array(reports));
    metrics.insert("completed_timing".into(), Value::Array(completed));
    Ok(())
}

pub(super) fn strip_turn(turn: &mut Map<String, Value>) {
    turn.remove("usage_reports");
    turn.remove("usage");
}

pub(super) fn strip_metrics(metrics: &mut Map<String, Value>) {
    for key in [
        "reports",
        "completed_timing",
        "request_count",
        "reported_output_tokens",
        "reported_response_ms",
    ] {
        metrics.remove(key);
    }
}
