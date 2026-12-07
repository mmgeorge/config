use std::collections::HashMap;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde_json::{Map, Value};

use crate::exchange::{
    AccountingFingerprint, Exchange, ExchangeMetrics, RetainedUsage, ToolClock, UsageMutation,
};
use crate::provider::ScopeOwner;
use forge_provider_api::{TurnAddress, TurnUsageReport};

use super::SqliteStore;

pub(crate) enum SettledUsage {
    Unresolved,
    Duplicate,
    Committed {
        exchange_id: String,
        turn_count: usize,
        elapsed_ms: u64,
        mutation: Box<UsageMutation>,
    },
}

pub(super) fn initialize(connection: &Connection) -> Result<()> {
    connection.execute_batch(
        "CREATE TABLE exchange_usage_fingerprint (
            exchange_id TEXT PRIMARY KEY NOT NULL REFERENCES exchange_record(id) ON DELETE CASCADE,
            fingerprint BLOB NOT NULL CHECK(typeof(fingerprint)='blob' AND length(fingerprint)=32),
            observed_elapsed_ms INTEGER NOT NULL CHECK(observed_elapsed_ms >= 0)
        );
        CREATE TABLE exchange_usage_report (
            exchange_id TEXT NOT NULL, turn_id TEXT NOT NULL, report_id TEXT NOT NULL,
            position INTEGER NOT NULL CHECK(position >= 0), payload TEXT NOT NULL,
            elapsed_ms INTEGER NOT NULL CHECK(elapsed_ms >= 0),
            PRIMARY KEY(exchange_id,position),
            UNIQUE(exchange_id,turn_id,report_id),
            FOREIGN KEY(exchange_id,turn_id) REFERENCES exchange_turn_address(exchange_id,turn_id) ON DELETE CASCADE
        );
        CREATE TABLE exchange_usage_completion (
            exchange_id TEXT NOT NULL, position INTEGER NOT NULL CHECK(position >= 0),
            turn_id TEXT NOT NULL, reported_duration_ms TEXT,
            PRIMARY KEY(exchange_id,position), UNIQUE(exchange_id,turn_id),
            FOREIGN KEY(exchange_id,turn_id) REFERENCES exchange_turn_address(exchange_id,turn_id) ON DELETE CASCADE
        )",
    )?;
    Ok(())
}

pub(super) fn synchronize(connection: &Connection, exchange: &Exchange) -> Result<()> {
    let mut count = 0;
    let mut write = connection.prepare_cached(
        "INSERT INTO exchange_usage_report VALUES(?1,?2,?3,?4,?5,0)
         ON CONFLICT(exchange_id,position) DO UPDATE SET payload=excluded.payload
         WHERE turn_id=excluded.turn_id AND report_id=excluded.report_id",
    )?;
    for (position, (address, report)) in exchange.metrics.history_reports().enumerate() {
        let turn = exchange
            .turn_by_address(address)
            .context("usage report has no turn owner")?;
        let rows = write.execute(params![
            exchange.id,
            turn.id(),
            report.report_id().as_str(),
            i64::try_from(position)?,
            super::encode(report)?,
        ])?;
        ensure!(rows == 1, "stored usage report changed identity");
        count = position + 1;
    }
    connection.execute(
        "DELETE FROM exchange_usage_report WHERE exchange_id=?1 AND position>=?2",
        params![exchange.id, i64::try_from(count)?],
    )?;
    let mut completions = 0;
    for (position, (address, duration)) in exchange.metrics.history_completions().enumerate() {
        let turn = exchange
            .turn_by_address(address)
            .context("completion timing has no turn owner")?;
        write_completion(connection, &exchange.id, turn.id(), position, duration)?;
        completions = position + 1;
    }
    connection.execute(
        "DELETE FROM exchange_usage_completion WHERE exchange_id=?1 AND position>=?2",
        params![exchange.id, i64::try_from(completions)?],
    )?;
    connection.execute(
        "INSERT INTO exchange_usage_fingerprint VALUES(?1,?2,?3)
         ON CONFLICT(exchange_id) DO UPDATE SET fingerprint=excluded.fingerprint,
           observed_elapsed_ms=max(observed_elapsed_ms,excluded.observed_elapsed_ms)",
        params![
            exchange.id,
            exchange.metrics.accounting_fingerprint().0.as_slice(),
            i64::try_from(exchange.metrics.observed_elapsed_ms)?,
        ],
    )?;
    Ok(())
}

impl SqliteStore {
    /// Seed the next root exchange from retained accounting without hydrating the previous transcript.
    pub(crate) fn following_exchange_metrics(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<ExchangeMetrics> {
        if self.uses_event_history() {
            return self.event_following_exchange_metrics(session_id, exchange_id);
        }
        self.read_snapshot(|| {
            let accounting: Value = self
                .load_payload(
                    "SELECT json_object('id',id,'session_id',session_id,'agent_id',agent_id,
                                    'turn_format',json_extract(payload,'$.turn_format'),
                                    'usage_format',json_extract(payload,'$.usage_format'),
                                    'completion_format',json_extract(payload,'$.completion_format'),
                                    'metrics',json_extract(payload,'$.metrics'))
                 FROM exchange_record WHERE id=?1 AND session_id=?2 AND agent_id=?3",
                    params![
                        exchange_id,
                        session_id,
                        crate::session::HarnessSession::primary_agent_id(session_id)
                    ],
                )?
                .context("previous exchange disappeared")?;
            let (previous, _) = hydrate_metrics(self.connection(), exchange_id, accounting)?;
            Ok(ExchangeMetrics::following(&previous))
        })
    }

    /// Update the accounting of a settled turn without opening its source or item records.
    pub(crate) fn save_settled_usage(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        report: &TurnUsageReport,
        now_ms: i64,
        projected: Option<RetainedUsage>,
    ) -> Result<SettledUsage> {
        let owner = address.scope.owner();
        ensure!(
            owner.session_id().as_str() == session_id,
            "usage crosses original session"
        );
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
            return Err(failure.into());
        }
        if self.uses_event_history() {
            return self.save_event_settled_usage(session_id, address, report);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let retained: Option<(String, String, Option<String>)> = transaction
            .query_row(
                "SELECT origin.exchange_id,origin.turn_id,timing.clock
             FROM exchange_turn_address AS origin
             JOIN exchange_record AS exchange ON exchange.id=origin.exchange_id
               AND exchange.session_id=origin.session_id AND exchange.agent_id=origin.agent_id
             JOIN exchange_turn_header AS header ON header.exchange_id=origin.exchange_id
               AND header.turn_id=origin.turn_id
               AND json_extract(header.payload,'$.state.kind')='finished'
             LEFT JOIN exchange_tool_timing AS timing ON timing.exchange_id=origin.exchange_id
             WHERE origin.session_id=?1 AND origin.agent_id=?2 AND origin.invocation_thread=?3
               AND origin.invocation_exchange=?4 AND origin.invocation_turn=?5
               AND origin.native_thread=?6 AND origin.native_turn=?7 AND origin.settled",
                params![
                    session_id,
                    owner.agent_id().as_str(),
                    address.scope.thread_id.as_str(),
                    address.scope.exchange_id.as_str(),
                    address.scope.turn_id.as_str(),
                    address.thread_id.as_str(),
                    address.turn_id.as_str()
                ],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
            )
            .optional()?;
        let Some((exchange_id, turn_id, clock)) = retained else {
            return Ok(SettledUsage::Unresolved);
        };
        let clock: ToolClock =
            super::decode(clock.as_deref().context("usage owner has no clock")?)?;
        let (fingerprint, observed_elapsed_ms) = load_fingerprint(&transaction, &exchange_id)?;
        let retained = projected.filter(|candidate| {
            candidate.exchange_id == exchange_id
                && candidate.turn_id == turn_id
                && candidate.fingerprint == fingerprint
        });
        let (turn_count, mutation, observed_elapsed_ms) = if let Some(candidate) = retained
            && matches_retained_usage(&transaction, &candidate, address, report)?
        {
            (
                candidate.turn_count,
                candidate.mutation,
                observed_elapsed_ms,
            )
        } else {
            let (metrics, count) = load_metrics_with_turn_count(&transaction, &exchange_id)?;
            (
                count,
                metrics.prepare_usage_report(address, report)?,
                observed_elapsed_ms.max(metrics.observed_elapsed_ms),
            )
        };
        let Some(mutation) = mutation else {
            return Ok(SettledUsage::Duplicate);
        };
        let elapsed_ms = observed_elapsed_ms.max(clock.elapsed(now_ms));
        write_usage_mutation(&transaction, &exchange_id, &turn_id, elapsed_ms, &mutation)?;
        transaction.commit()?;
        Ok(SettledUsage::Committed {
            exchange_id,
            turn_count,
            elapsed_ms,
            mutation: Box::new(mutation),
        })
    }

    /// Commit an accepted report at its original slot after the ordered writer prefix.
    pub(crate) fn save_usage_report(
        &mut self,
        exchange: &Exchange,
        mutation: &UsageMutation,
    ) -> Result<()> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        if self.uses_event_history() {
            return self.save_event_usage_report(exchange, mutation);
        }
        let address = mutation.address();
        let turn = exchange
            .turn_by_address(address)
            .context("accepted usage report has no turn")?;
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let owner: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM exchange_turn_address WHERE exchange_id=?1 AND turn_id=?2
              AND session_id=?3 AND agent_id=?4 AND invocation_thread=?5 AND invocation_exchange=?6
              AND invocation_turn=?7 AND native_thread=?8 AND native_turn=?9)",
            params![
                exchange.id,
                turn.id(),
                exchange.session_id,
                exchange.agent_id,
                address.scope.thread_id.as_str(),
                address.scope.exchange_id.as_str(),
                address.scope.turn_id.as_str(),
                address.thread_id.as_str(),
                address.turn_id.as_str()
            ],
            |row| row.get(0),
        )?;
        ensure!(owner, "usage report has no durable turn owner");
        write_usage_mutation(
            &transaction,
            &exchange.id,
            turn.id(),
            exchange.metrics.observed_elapsed_ms,
            mutation,
        )?;
        transaction.commit()?;
        Ok(())
    }
}

fn write_usage_mutation(
    connection: &Connection,
    exchange_id: &str,
    turn_id: &str,
    elapsed_ms: u64,
    mutation: &UsageMutation,
) -> Result<()> {
    let (position, previous, report) = mutation.record();
    write_report(
        connection,
        exchange_id,
        turn_id,
        elapsed_ms,
        position,
        previous,
        report,
    )?;
    advance_fingerprint(connection, exchange_id, elapsed_ms, mutation.fingerprints())
}

fn matches_retained_usage(
    connection: &Connection,
    candidate: &RetainedUsage,
    address: &TurnAddress,
    received: &TurnUsageReport,
) -> Result<bool> {
    let turn_count: i64 = connection.query_row(
        "SELECT coalesce(max(ordinal)+1,0) FROM exchange_turn_header WHERE exchange_id=?1",
        [&candidate.exchange_id],
        |row| row.get(0),
    )?;
    if turn_count != i64::try_from(candidate.turn_count)? {
        return Ok(false);
    }
    let durable: Option<(i64, String)> = connection
        .query_row(
            "SELECT position,payload FROM exchange_usage_report
         WHERE exchange_id=?1 AND turn_id=?2 AND report_id=?3",
            params![
                candidate.exchange_id,
                candidate.turn_id,
                received.report_id().as_str()
            ],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    let Some((stored_position, payload)) = durable else {
        return Ok(candidate.mutation.as_ref().is_some_and(|mutation| {
            let (_, previous, merged) = mutation.record();
            mutation.address() == address && previous.is_none() && merged == received
        }));
    };
    let previous: TurnUsageReport = super::decode(&payload)?;
    let mut merged = previous.clone();
    if !merged.merge(received)? {
        return Ok(candidate.mutation.is_none());
    }
    let stored_position = usize::try_from(stored_position)?;
    Ok(candidate.mutation.as_ref().is_some_and(|mutation| {
        let (position, retained, next) = mutation.record();
        mutation.address() == address
            && position == stored_position
            && retained == Some(&previous)
            && next == &merged
    }))
}

/// Read the durable identity and observed elapsed coordinate of an exchange ledger.
pub(super) fn load_fingerprint(
    connection: &Connection,
    exchange_id: &str,
) -> Result<(AccountingFingerprint, u64)> {
    let (fingerprint, elapsed): ([u8; 32], i64) = connection.query_row(
        "SELECT fingerprint,observed_elapsed_ms FROM exchange_usage_fingerprint WHERE exchange_id=?1",
        [exchange_id], |row| Ok((row.get(0)?, row.get(1)?)),
    ).context("exchange has no durable accounting fingerprint")?;
    Ok((AccountingFingerprint(fingerprint), u64::try_from(elapsed)?))
}

/// Commit the ledger identity with the rows that advanced it.
pub(super) fn advance_fingerprint(
    connection: &Connection,
    exchange_id: &str,
    elapsed_ms: u64,
    (previous, next): (AccountingFingerprint, AccountingFingerprint),
) -> Result<()> {
    let updated = connection.execute(
        "UPDATE exchange_usage_fingerprint
         SET fingerprint=?3,observed_elapsed_ms=max(observed_elapsed_ms,?4)
         WHERE exchange_id=?1 AND (fingerprint=?2 OR fingerprint=?3)",
        params![
            exchange_id,
            previous.0.as_slice(),
            next.0.as_slice(),
            i64::try_from(elapsed_ms)?
        ],
    )?;
    ensure!(
        updated == 1,
        "usage changed its durable accounting predecessor"
    );
    Ok(())
}

/// Commit one accepted usage report at its original accounting position.
pub(super) fn write_report(
    connection: &Connection,
    exchange_id: &str,
    turn_id: &str,
    elapsed_ms: u64,
    position: usize,
    previous: Option<&TurnUsageReport>,
    report: &TurnUsageReport,
) -> Result<()> {
    let position = i64::try_from(position)?;
    let elapsed = i64::try_from(elapsed_ms)?;
    let payload = super::encode(report)?;
    let previous = previous.map(super::encode).transpose()?;
    let retained: Option<(String, String, String)> = connection.query_row(
            "SELECT turn_id,report_id,payload FROM exchange_usage_report WHERE exchange_id=?1 AND position=?2",
            params![exchange_id, position],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        ).optional()?;
    let id = report.report_id().as_str();
    if let Some((stored_turn, stored_id, stored)) = retained {
        ensure!(
            stored_turn == turn_id && stored_id == id,
            "stored usage report changed identity"
        );
        if stored != payload {
            ensure!(
                previous.as_deref() == Some(stored.as_str()),
                "stored usage report has a conflicting predecessor"
            );
            connection.execute(
                "UPDATE exchange_usage_report SET payload=?3,elapsed_ms=max(elapsed_ms,?4)
                     WHERE exchange_id=?1 AND position=?2",
                params![exchange_id, position, payload, elapsed],
            )?;
        }
    } else {
        ensure!(previous.is_none(), "stored usage report has no predecessor");
        let last: Option<i64> = connection.query_row(
            "SELECT max(position) FROM exchange_usage_report WHERE exchange_id=?1",
            [exchange_id],
            |row| row.get(0),
        )?;
        ensure!(
            last.unwrap_or(-1).checked_add(1) == Some(position),
            "stored usage reports are discontinuous"
        );
        connection.execute(
            "INSERT INTO exchange_usage_report VALUES(?1,?2,?3,?4,?5,?6)",
            params![exchange_id, turn_id, id, position, payload, elapsed],
        )?;
    }
    Ok(())
}

/// Commit one independently ordered native completion duration without narrowing u64 values.
pub(super) fn write_completion(
    connection: &Connection,
    exchange_id: &str,
    turn_id: &str,
    position: usize,
    reported_duration_ms: Option<u64>,
) -> Result<()> {
    let position = i64::try_from(position)?;
    let duration = reported_duration_ms.map(|duration| duration.to_string());
    let stored: Option<(i64, String, Option<String>)> = connection
        .query_row(
            "SELECT position,turn_id,reported_duration_ms FROM exchange_usage_completion
             WHERE exchange_id=?1 AND turn_id=?2",
            params![exchange_id, turn_id],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )
        .optional()?;
    if let Some((stored_position, stored_turn, stored_duration)) = stored {
        ensure!(
            stored_position == position && stored_turn == turn_id && stored_duration == duration,
            "stored completion timing changed its durable identity or value"
        );
        return Ok(());
    }
    connection.execute(
        "INSERT INTO exchange_usage_completion VALUES(?1,?2,?3,?4)",
        params![exchange_id, position, turn_id, duration],
    )?;
    Ok(())
}

/// Read authoritative accounting without loading source rows or item bodies.
pub(super) fn load_metrics(connection: &Connection, exchange_id: &str) -> Result<ExchangeMetrics> {
    Ok(load_metrics_with_turn_count(connection, exchange_id)?.0)
}

fn load_metrics_with_turn_count(
    connection: &Connection,
    exchange_id: &str,
) -> Result<(ExchangeMetrics, usize)> {
    let payload: String = connection
        .query_row(
            "SELECT json_object('id',id,'session_id',session_id,'agent_id',agent_id,
                       'turn_format',json_extract(payload,'$.turn_format'),
                       'usage_format',json_extract(payload,'$.usage_format'),
                       'completion_format',json_extract(payload,'$.completion_format'),
                       'metrics',json_extract(payload,'$.metrics'))
         FROM exchange_record WHERE id=?1",
            [exchange_id],
            |row| row.get(0),
        )
        .context("accounting owner disappeared")?;
    hydrate_metrics(connection, exchange_id, super::decode(&payload)?)
}

fn hydrate_metrics(
    connection: &Connection,
    exchange_id: &str,
    mut header: Value,
) -> Result<(ExchangeMetrics, usize)> {
    super::history_message::hydrate_accounting_turns(connection, &mut header)?;
    let turn_count = header["turn"]
        .as_array()
        .context("stored exchange has no turns")?
        .len();
    let Value::Object(mut accounting) = header else {
        anyhow::bail!("hydrated accounting is not an object");
    };
    hydrate_usage(connection, exchange_id, &mut accounting, false)?;
    let mut metrics = serde_json::from_value(
        accounting
            .remove("metrics")
            .context("stored exchange has no metrics")?,
    )?;
    verify_fingerprint(connection, exchange_id, &mut metrics)?;
    Ok((metrics, turn_count))
}

fn verify_fingerprint(
    connection: &Connection,
    exchange_id: &str,
    metrics: &mut ExchangeMetrics,
) -> Result<()> {
    let (fingerprint, observed_elapsed_ms) = load_fingerprint(connection, exchange_id)?;
    ensure!(
        metrics.accounting_fingerprint() == fingerprint,
        "durable accounting fingerprint disagrees with its reports"
    );
    metrics.observe_elapsed(observed_elapsed_ms);
    Ok(())
}

pub(super) fn hydrate(
    connection: &Connection,
    exchange: &str,
    object: &mut Map<String, Value>,
) -> Result<()> {
    hydrate_usage(connection, exchange, object, true)
}

fn hydrate_usage(
    connection: &Connection,
    exchange: &str,
    object: &mut Map<String, Value>,
    full: bool,
) -> Result<()> {
    ensure!(
        object.get("usage_format").and_then(Value::as_u64) == Some(1),
        "invalid stored usage format"
    );
    ensure!(
        object.get("completion_format").and_then(Value::as_u64) == Some(1),
        "invalid stored completion timing format"
    );
    let turns = object
        .get_mut("turn")
        .and_then(Value::as_array_mut)
        .context("stored exchange has no turns")?;
    let mut position = HashMap::new();
    for (index, turn) in turns.iter_mut().enumerate() {
        let id = turn["id"]
            .as_str()
            .context("stored turn has no identity")?
            .to_owned();
        position.insert(id, index);
        if full {
            turn["usage_reports"] = Value::Object(Map::new());
        }
    }
    let mut reports = Vec::new();
    let mut elapsed = 0;
    let mut statement = connection.prepare_cached(
        "SELECT turn_id,report_id,position,payload,elapsed_ms FROM exchange_usage_report
         WHERE exchange_id=?1 ORDER BY position",
    )?;
    let mut rows = statement.query([exchange])?;
    while let Some(row) = rows.next()? {
        let turn: String = row.get(0)?;
        let id: String = row.get(1)?;
        ensure!(
            row.get::<_, i64>(2)? == i64::try_from(reports.len())?,
            "stored usage reports are discontinuous"
        );
        let report: Value = super::decode(&row.get::<_, String>(3)?)?;
        elapsed = elapsed.max(u64::try_from(row.get::<_, i64>(4)?)?);
        let turn = &mut turns[*position
            .get(&turn)
            .context("usage report has no stored turn")?];
        reports.push(serde_json::json!({"address": &turn["provider"], "report": &report}));
        if full {
            turn["usage_reports"][id] = report;
        }
    }
    let mut completions = Vec::new();
    let mut statement = connection.prepare_cached(
        "SELECT turn_id,position,reported_duration_ms FROM exchange_usage_completion
         WHERE exchange_id=?1 ORDER BY position",
    )?;
    let mut rows = statement.query([exchange])?;
    while let Some(row) = rows.next()? {
        let turn_id: String = row.get(0)?;
        ensure!(
            row.get::<_, i64>(1)? == i64::try_from(completions.len())?,
            "stored completion timings are discontinuous"
        );
        let duration = row
            .get::<_, Option<String>>(2)?
            .map(|text| {
                let parsed = text
                    .parse::<u64>()
                    .context("stored completion duration is not a u64")?;
                ensure!(
                    parsed.to_string() == text,
                    "stored completion duration is not canonical"
                );
                Ok(Value::from(parsed))
            })
            .transpose()?;
        let turn = &turns[*position
            .get(&turn_id)
            .context("completion timing has no stored turn")?];
        completions.push(serde_json::json!({
            "address": &turn["provider"],
            "reported_duration_ms": duration,
        }));
    }
    let metrics = object
        .get_mut("metrics")
        .context("stored exchange has no metrics")?;
    metrics["reports"] = Value::Array(reports);
    metrics["completed_timing"] = Value::Array(completions);
    if elapsed > metrics["observed_elapsed_ms"].as_u64().unwrap_or_default() {
        metrics["observed_elapsed_ms"] = elapsed.into();
    }
    Ok(())
}

pub(super) fn restore(connection: &Connection, value: Value) -> Result<Exchange> {
    let addressed = value.get("usage_format").is_some();
    let mut exchange: Exchange = serde_json::from_value(value)?;
    if addressed {
        verify_fingerprint(connection, &exchange.id, &mut exchange.metrics)?;
        exchange.restore_turn_usage();
    }
    Ok(exchange)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use forge_provider_api::usage::TokenUsage;
    use forge_provider_api::{ProviderEvent, TurnEvent, UsageReportId};

    fn usage_exchange(store: &mut SqliteStore, id: &str) -> Result<Exchange> {
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let exchange = super::super::test::running_exchange(id);
        if store.uses_event_history() {
            store.save_event_exchange_opening(&exchange)?;
        }
        Ok(exchange)
    }

    fn start_usage_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
        at: i64,
    ) -> Result<()> {
        if !store.uses_event_history() {
            return exchange.start_turn(address.clone(), at);
        }
        super::super::test::seed_event_turn_request(store, &address.scope, at)?;
        let start = exchange
            .observe_provider_evidence(
                &address.scope.clone().into(),
                &ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(at)),
                },
                at,
                Vec::new(),
            )?
            .turn_start
            .context("missing usage owner start")?;
        assert!(store.save_native_turn_start(exchange, &start)?);
        Ok(())
    }

    fn finish_indexed_usage_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
        outcome: crate::turn::TurnOutcome,
        at: i64,
    ) -> Result<()> {
        let receipt = crate::provider::test_support::completed_turn(
            address.scope.clone(),
            forge_provider_api::TurnResult::new(outcome, at, None, vec![], vec![], None)?,
        )?;
        let terminal = exchange
            .prepare_terminal_turn(address, &receipt, at)?
            .context("missing usage owner finish")?;
        store.save_terminal_turn(exchange, &terminal)?;
        exchange.apply_terminal_turn(&terminal);
        Ok(())
    }

    fn close_usage_exchange(store: &mut SqliteStore, exchange: &mut Exchange) -> Result<()> {
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, 45)?;
        if store.uses_event_history() {
            store.save_event_exchange_close(exchange)?;
            *exchange = store
                .load_exchange(&exchange.id)?
                .context("missing durable usage owner")?;
        } else {
            store.save_exchange(exchange)?;
        }
        Ok(())
    }

    fn break_source_history(
        store: &SqliteStore,
        connection: &Connection,
        exchange_id: &str,
    ) -> Result<()> {
        if store.uses_event_history() {
            connection.execute(
                "UPDATE session_event SET details = '{}' WHERE exchange_id = ?1 AND kind = 'exchange_opened'",
                [exchange_id],
            )?;
        } else {
            connection.execute(
                "DELETE FROM exchange_source_order WHERE exchange_id = ?1",
                [exchange_id],
            )?;
        }
        assert!(store.load_exchange(exchange_id).is_err());
        Ok(())
    }

    fn forbid_usage_history_rewrite(store: &SqliteStore) -> Result<()> {
        let trigger = if store.uses_event_history() {
            "CREATE TEMP TRIGGER forbid_usage_history_rewrite BEFORE UPDATE ON exchange
             BEGIN SELECT RAISE(ABORT,'usage rewrote exchange history'); END;
             CREATE TEMP TRIGGER forbid_usage_unrelated_append BEFORE INSERT ON session_event
             WHEN NEW.kind != 'turn_usage' BEGIN SELECT RAISE(ABORT,'usage appended unrelated history'); END;"
        } else {
            "CREATE TEMP TRIGGER forbid_usage_history_rewrite BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'usage rewrote exchange history'); END;"
        };
        store.connection().execute_batch(trigger)?;
        Ok(())
    }

    #[test]
    fn settled_usage_applies_without_source_history() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let mut exchange = usage_exchange(&mut store, "settled-usage")?;
        let address = crate::turn::test_support::address(&exchange, "turn");
        start_usage_turn(&mut store, &mut exchange, &address, 30)?;
        if !store.uses_event_history() {
            store.save_exchange(&exchange)?;
        }
        let report = TurnUsageReport::timing(UsageReportId::new("first")?, 48, 7);
        assert!(matches!(
            store.save_settled_usage(&exchange.session_id, &address, &report, 50, None)?,
            SettledUsage::Unresolved
        ));

        let outcome = crate::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        };
        if store.uses_event_history() {
            finish_indexed_usage_turn(&mut store, &mut exchange, &address, outcome, 44)?;
        } else {
            let completed = crate::turn::test_support::completed_event(&address, outcome, 44);
            assert!(exchange.observe_event(&completed, 44)?);
        }
        close_usage_exchange(&mut store, &mut exchange)?;
        forbid_usage_history_rewrite(&store)?;
        let SettledUsage::Committed {
            exchange_id,
            elapsed_ms,
            mutation,
            ..
        } = store.save_settled_usage(&exchange.session_id, &address, &report, 50, None)?
        else {
            anyhow::bail!("settled usage was not committed");
        };
        assert_eq!(exchange_id, exchange.id);
        assert!(exchange.project_usage(*mutation, elapsed_ms));
        let reopened = store
            .load_exchange(&exchange.id)?
            .context("settled exchange")?;
        assert_eq!(
            reopened.metrics.observed_elapsed_ms,
            exchange.metrics.observed_elapsed_ms
        );
        assert_eq!(
            reopened
                .turn_by_address(&address)
                .context("settled turn")?
                .duration_ms(),
            Some(7)
        );

        break_source_history(&store, store.connection(), &exchange.id)?;
        assert!(matches!(
            store.save_settled_usage(&exchange.session_id, &address, &report, 55, None)?,
            SettledUsage::Duplicate
        ));
        let late = TurnUsageReport::timing(UsageReportId::new("second")?, 56, 2);
        assert!(matches!(
            store.save_settled_usage(&exchange.session_id, &address, &late, 57, None)?,
            SettledUsage::Committed { .. }
        ));
        Ok(())
    }

    #[test]
    fn retained_settled_usage_checks_the_durable_ledger_without_hydration() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let mut exchange = usage_exchange(&mut store, "retained-usage")?;
        let outcome = crate::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        };
        let first = crate::turn::test_support::address(&exchange, "first");
        start_usage_turn(&mut store, &mut exchange, &first, 30)?;
        if store.uses_event_history() {
            finish_indexed_usage_turn(&mut store, &mut exchange, &first, outcome, 35)?;
        } else {
            exchange.turn[0].finish(outcome, 35)?;
        }
        let target = crate::turn::test_support::address(&exchange, "target");
        start_usage_turn(&mut store, &mut exchange, &target, 36)?;
        if store.uses_event_history() {
            finish_indexed_usage_turn(&mut store, &mut exchange, &target, outcome, 42)?;
        } else {
            exchange.turn[1].finish(outcome, 42)?;
        }
        close_usage_exchange(&mut store, &mut exchange)?;

        let prior_id = UsageReportId::new("prior")?;
        let prior = TurnUsageReport::timing(prior_id.clone(), 43, 7);
        let SettledUsage::Committed {
            elapsed_ms,
            mutation,
            ..
        } = store.save_settled_usage(&exchange.session_id, &first, &prior, 50, None)?
        else {
            anyhow::bail!("prior usage was not committed");
        };
        assert!(exchange.project_usage(*mutation, elapsed_ms));
        let candidate = |exchange: &Exchange, report: &TurnUsageReport| -> Result<RetainedUsage> {
            Ok(RetainedUsage {
                exchange_id: exchange.id.clone(),
                turn_id: exchange.turn[1].id().to_owned(),
                turn_count: exchange.turn.len(),
                fingerprint: exchange.metrics.accounting_fingerprint(),
                mutation: exchange.metrics.prepare_usage_report(&target, report)?,
            })
        };
        let late = TurnUsageReport::timing(UsageReportId::new("late")?, 51, 2);
        let stale = candidate(&exchange, &late)?;
        let amendment = TurnUsageReport::tokens(
            prior_id,
            None,
            43,
            Some(TokenUsage {
                output: Some(17),
                ..Default::default()
            }),
            None,
            None,
        )?;
        assert!(matches!(
            store.save_settled_usage(&exchange.session_id, &first, &amendment, 52, None)?,
            SettledUsage::Committed { .. }
        ));
        let SettledUsage::Committed {
            elapsed_ms,
            mutation,
            ..
        } = store.save_settled_usage(&exchange.session_id, &target, &late, 53, Some(stale))?
        else {
            anyhow::bail!("stale retained usage did not recover");
        };
        assert!(!exchange.project_usage(*mutation, elapsed_ms));
        let mut exchange = store.load_exchange(&exchange.id)?.context("usage owner")?;
        assert_eq!(exchange.usage().output, Some(17));

        // The target remains addressable when an unrelated turn cannot hydrate.
        if store.uses_event_history() {
            store.connection().execute(
                "UPDATE session_event SET details = json_set(details, '$.access_label', 7)
                 WHERE exchange_id = ?1 AND turn_id = ?2 AND kind = 'turn_timing'",
                params![exchange.id, first.scope.turn_id.as_str()],
            )?;
            assert!(store.load_exchange(&exchange.id).is_err());
        } else {
            store.connection().execute(
                "DELETE FROM exchange_turn_header WHERE exchange_id=?1 AND turn_id=?2",
                params![exchange.id, exchange.turn[0].id()],
            )?;
            assert!(load_metrics(store.connection(), &exchange.id).is_err());
        }
        let next = TurnUsageReport::timing(UsageReportId::new("next")?, 54, 3);
        let retained = candidate(&exchange, &next)?;
        let SettledUsage::Committed {
            elapsed_ms,
            mutation,
            ..
        } = store.save_settled_usage(&exchange.session_id, &target, &next, 55, Some(retained))?
        else {
            anyhow::bail!("certified usage was not committed");
        };
        assert!(exchange.project_usage(*mutation, elapsed_ms));
        if store.uses_event_history() {
            let details: String = store.connection().query_row(
                "SELECT details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                 AND turn_id = ?3 AND item_id = ?4 AND kind = 'turn_usage'",
                params![
                    exchange.session_id,
                    exchange.id,
                    target.scope.turn_id.as_str(),
                    next.report_id().as_str()
                ],
                |row| row.get(0),
            )?;
            assert_eq!(
                serde_json::from_str::<Value>(&details)?["report"],
                serde_json::to_value(&next)?
            );
        } else {
            assert_eq!(
                load_fingerprint(store.connection(), &exchange.id)?.0,
                exchange.metrics.accounting_fingerprint(),
            );
        }
        assert!(matches!(
            store.save_settled_usage(
                &exchange.session_id,
                &target,
                &next,
                56,
                Some(candidate(&exchange, &next)?)
            )?,
            SettledUsage::Duplicate
        ));
        Ok(())
    }

    #[test]
    fn usage_commits_by_address_and_reopens_without_rewriting_history() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let mut exchange = usage_exchange(&mut store, "usage")?;
        let address = crate::turn::test_support::address(&exchange, "turn");
        start_usage_turn(&mut store, &mut exchange, &address, 30)?;
        if store.uses_event_history() {
            let reports: i64 = store.connection().query_row(
                "SELECT count(*) FROM session_event WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'turn_usage'",
                params![exchange.session_id, exchange.id], |row| row.get(0),
            )?;
            assert_eq!(
                reports, 0,
                "turn admission should not create accounting evidence"
            );
        } else {
            store.save_exchange(&exchange)?;
            let header: String = store.connection().query_row(
                "SELECT payload FROM exchange_record WHERE id=?1",
                [&exchange.id],
                |row| row.get(0),
            )?;
            let header: Value = super::super::decode(&header)?;
            assert!(header["metrics"].get("reports").is_none());
            assert!(header["turn"][0].get("usage_reports").is_none());
        }
        forbid_usage_history_rewrite(&store)?;
        let scope = address.scope.clone().into();
        let observe = |exchange: &mut Exchange, report| -> Result<UsageMutation> {
            let event = ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Usage(report),
            };
            exchange
                .observe_provider_evidence(&scope, &event, 65, Vec::new())?
                .usage
                .context("usage accepted")
        };
        let id = UsageReportId::new("first")?;
        let first = observe(
            &mut exchange,
            TurnUsageReport::tokens(
                id.clone(),
                None,
                35,
                Some(TokenUsage {
                    output: Some(37),
                    ..Default::default()
                }),
                Some(TokenUsage {
                    output: Some(37),
                    ..Default::default()
                }),
                Some(37),
            )?,
        )?;
        let amendment = observe(&mut exchange, TurnUsageReport::timing(id, 42, 7))?;
        let error = store.save_usage_report(&exchange, &amendment).unwrap_err();
        let missing_predecessor = if store.uses_event_history() {
            "durable predecessor"
        } else {
            "no predecessor"
        };
        assert!(error.to_string().contains(missing_predecessor), "{error:#}");
        store.save_usage_report(&exchange, &first)?;
        store.save_usage_report(&exchange, &amendment)?;
        store.save_usage_report(&exchange, &amendment)?;
        let error = store.save_usage_report(&exchange, &first).unwrap_err();
        let conflicting_predecessor = if store.uses_event_history() {
            "durable predecessor"
        } else {
            "conflicting predecessor"
        };
        assert!(
            error.to_string().contains(conflicting_predecessor),
            "{error:#}"
        );
        drop(store);

        let reopened = SqliteStore::read_only(root.path())?;
        let restored = reopened
            .load_exchange(&exchange.id)?
            .context("persisted usage owner")?;
        assert_eq!(restored.usage(), exchange.usage());
        assert_eq!(
            restored.metrics.observed_elapsed_ms,
            exchange.metrics.observed_elapsed_ms
        );
        let turn = restored
            .turn_by_address(&address)
            .context("restored turn")?;
        assert_eq!(turn.usage().and_then(|usage| usage.output), Some(37));
        assert_eq!(turn.duration_ms(), Some(7));
        let baseline = crate::exchange::ExchangeMetrics::following(&exchange.metrics);
        assert_eq!(
            serde_json::to_value(
                reopened.following_exchange_metrics(&exchange.session_id, &exchange.id)?
            )?,
            serde_json::to_value(&baseline)?,
        );
        // An unrelated missing source chain must not affect accounting handoff.
        let connection = super::super::test::raw_connection(root.path())?;
        break_source_history(&reopened, &connection, &exchange.id)?;
        assert_eq!(
            serde_json::to_value(
                reopened.following_exchange_metrics(&exchange.session_id, &exchange.id)?
            )?,
            serde_json::to_value(&baseline)?,
        );
        Ok(())
    }
}
