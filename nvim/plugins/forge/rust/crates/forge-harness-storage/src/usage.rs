//! Read and commit accounting under the original exchange and turn positions.
use crate::ensure;
use crate::{Context, Result};
use crate::{
    identity::{read_id, row_id},
    turn::TurnOwner,
};
use forge_exchange::{
    Exchange, ExchangeMetrics, TerminalTurn, ThreadUsageBaseline, UsageBreakdown, UsageMutation,
};
use forge_provider_api::{InvocationScope, ThreadId, TurnAddress, TurnId, TurnUsageReport};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde::Serialize;
use std::collections::BTreeMap;

/// A known token subtotal and whether it omits any measurements.
#[derive(Clone, Copy, Default)]
pub struct TokenAmount {
    sum: u128,
    known: bool,
    partial: bool,
}

impl TokenAmount {
    pub fn add(&mut self, (sum, partial): (Option<u128>, bool)) {
        self.sum += sum.unwrap_or_default();
        self.known |= sum.is_some();
        self.partial |= partial;
    }

    pub fn reported(self) -> ReportedTokenAmount {
        ReportedTokenAmount {
            count: (self.known || !self.partial).then(|| self.sum.to_string()),
            partial: self.partial,
        }
    }
}

/// Token expenditure grouped by original execution owner.
#[derive(Default)]
pub struct SessionTokenSpend {
    total: [TokenAmount; 2],
    main: [TokenAmount; 2],
    subagents: [TokenAmount; 2],
}

/// Displayable token amounts in input and output order, using decimal strings for exact counts.
#[derive(serde::Deserialize, Serialize)]
pub struct SessionTokenReport {
    total: [ReportedTokenAmount; 2],
    main: [ReportedTokenAmount; 2],
    subagents: [ReportedTokenAmount; 2],
}

#[derive(serde::Deserialize, Serialize)]
pub struct ReportedTokenAmount {
    #[serde(skip_serializing_if = "Option::is_none")]
    count: Option<String>,
    partial: bool,
}

impl SessionTokenSpend {
    /// Add the canonical input and output measurements for one native turn.
    pub fn add(&mut self, child: bool, spend: [(Option<u128>, bool); 2]) {
        let owner = if child {
            &mut self.subagents
        } else {
            &mut self.main
        };
        for (index, amount) in spend.into_iter().enumerate() {
            owner[index].add(amount);
            self.total[index].add(amount);
        }
    }

    /// Format the measured subtotals for transport without losing integer precision.
    pub fn report(self) -> SessionTokenReport {
        SessionTokenReport {
            total: self.total.map(TokenAmount::reported),
            main: self.main.map(TokenAmount::reported),
            subagents: self.subagents.map(TokenAmount::reported),
        }
    }
}

pub enum SettledUsage {
    Unresolved,
    Duplicate,
    Committed {
        exchange_id: String,
        turn_count: usize,
        elapsed_ms: u64,
        mutation: Box<UsageMutation>,
        following: Vec<ThreadUsageBaseline>,
    },
}
/// One usage-bearing turn and the identity of its owning session.
pub struct UsageTurn<'turn> {
    pub session_id: &'turn str,
    pub profile: Option<String>,
    pub provider: String,
    pub native_id: Option<String>,
    pub forked: bool,
    pub model: Option<String>,
    pub breakdown: UsageBreakdown,
}
/// Read usage-bearing turns and their original session identities from one snapshot.
pub fn usage_turns(
    connection: &Connection,
    root: &str,
    include_model: bool,
    mut add: impl FnMut(UsageTurn<'_>) -> Result<()>,
) -> Result<()> {
    let mut statement = connection.prepare_cached(
        "SELECT s.id, CASE WHEN t.agent_id IS NOT NULL THEN coalesce(a.definition, a.native_id) END,
                t.provider, CASE WHEN t.agent_id IS NULL THEN s.provider_thread_id ELSE a.native_thread_id END,
                s.source_turn_id IS NOT NULL AND s.provider IS parent.provider,
                CASE WHEN ?2 THEN t.model_id END, t.usage_breakdown_json
         FROM session s JOIN exchange e ON e.session_id = s.id
         JOIN turn t ON t.exchange_id = e.id
         LEFT JOIN session parent ON parent.id = s.parent_id
         LEFT JOIN agent a ON a.exchange_id = e.id AND a.id = t.agent_id
         WHERE s.id = ?1 AND s.deleted = 0
           AND (t.started_at_ms IS NOT NULL OR t.usage_breakdown_json IS NOT NULL)
         ORDER BY e.id, t.id",
    )?;
    let mut rows = statement.query(params![root, include_model])?;
    while let Some(row) = rows.next()? {
        let breakdown: Option<String> = row.get(6)?;
        add(UsageTurn {
            session_id: row.get_ref(0)?.as_str()?,
            profile: row.get(1)?,
            provider: row.get(2)?,
            native_id: row.get(3)?,
            forked: row.get(4)?,
            model: row.get(5)?,
            breakdown: breakdown
                .as_deref()
                .map(serde_json::from_str)
                .transpose()?
                .unwrap_or([(None, true); 6]),
        })?;
    }
    Ok(())
}
pub fn following_session_metrics(
    connection: &Connection,
    session_id: &str,
) -> Result<Option<(String, Vec<ThreadUsageBaseline>)>> {
    let exchange_id = connection
        .query_row(
            "SELECT id FROM exchange WHERE session_id = ?1 AND history_disposition = 0
                 AND retracted_at_ms IS NULL ORDER BY opened_at_ms DESC, id DESC LIMIT 1",
            [session_id],
            |row| read_id(row, 0),
        )
        .optional()?;
    let Some(exchange_id) = exchange_id else {
        return Ok(None);
    };
    let following = ledger(connection, session_id, &exchange_id)?.following_usage_baseline();
    Ok(Some((exchange_id, following)))
}
pub fn save_settled_usage(
    connection: &mut Connection,
    owner: TurnOwner<'_>,
    address: &TurnAddress,
    report: &TurnUsageReport,
) -> Result<SettledUsage> {
    let session_id = owner.session_id;
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    let finished: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM turn JOIN exchange ON exchange.id = turn.exchange_id
                           WHERE turn.id = ?1 AND turn.exchange_id = ?2 AND exchange.session_id = ?3
                             AND turn.started_at_ms IS NOT NULL AND turn.finished_at_ms IS NOT NULL)",
            params![row_id(owner.turn_id)?, row_id(owner.exchange_id)?, owner.session_id],
            |row| row.get(0),
        )?;
    if !finished {
        return Ok(SettledUsage::Unresolved);
    }
    let metrics = ledger(&transaction, session_id, owner.exchange_id)?;
    let Some(mutation) = metrics.prepare_usage_report(address, report)? else {
        return Ok(SettledUsage::Duplicate);
    };
    let turn_count: i64 = transaction.query_row(
        "SELECT count(*) FROM turn WHERE agent_id IS NULL AND exchange_id = ?1 AND started_at_ms IS NOT NULL",
        [row_id(owner.exchange_id)?],
        |row| row.get(0),
    )?;
    let elapsed_ms = metrics.observed_elapsed_ms;
    commit_report(&transaction, owner, &mutation, elapsed_ms)?;
    let mut projected = metrics;
    projected
        .project_usage(mutation.clone())
        .context("accounting lost its report predecessor")?;
    refresh_summary_totals(&transaction, row_id(owner.exchange_id)?, &projected)?;
    transaction.commit()?;
    Ok(SettledUsage::Committed {
        exchange_id: owner.exchange_id.to_owned(),
        turn_count: usize::try_from(turn_count)?,
        elapsed_ms,
        mutation: Box::new(mutation),
        following: projected.following_usage_baseline(),
    })
}
/// Retain native cumulative counters at admission so reopen charges only new usage.
pub fn retain_baseline(connection: &Connection, exchange: &Exchange) -> Result<()> {
    let baseline = exchange.metrics.usage_baseline();
    if baseline.is_empty() {
        return Ok(());
    }
    let details = serde_json::to_string(baseline)?;
    let changed = connection.execute(
        "UPDATE exchange SET usage_baseline_json = ?3 WHERE id = ?1 AND session_id = ?2
         AND usage_baseline_json IN ('[]', ?3)",
        params![row_id(&exchange.id)?, exchange.session_id, details],
    )?;
    ensure!(changed == 1, "exchange accounting baseline changed");
    Ok(())
}

/// Rebuild accounting for an addressed exchange from its owned report and timing rows.
pub fn ledger(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
) -> Result<ExchangeMetrics> {
    let exchange_key = row_id(exchange_id)?;
    let (baseline, elapsed) = connection
        .query_row(
            "SELECT usage_baseline_json, observed_elapsed_ms FROM exchange
         WHERE id = ?1 AND session_id = ?2",
            params![exchange_key, session_id],
            |row| Ok((row.get::<_, String>(0)?, row.get::<_, u64>(1)?)),
        )
        .optional()?
        .context("owned usage exchange is unavailable")?;
    let mut metrics = ExchangeMetrics::from_usage_baseline(serde_json::from_str(&baseline)?);
    let mut statement = connection.prepare_cached(
        "SELECT id, usage_reports_json, usage_completion_position, usage_completion_duration_ms
         FROM turn WHERE agent_id IS NULL AND exchange_id = ?1
            AND (usage_reports_json <> '{}' OR usage_completion_position IS NOT NULL)",
    )?;
    let thread_id = ThreadId::host(
        session_id,
        &forge_thread_identity::primary_agent_id(session_id),
    )?;
    let mut reports = BTreeMap::new();
    let mut completions = BTreeMap::new();
    let mut rows = statement.query([exchange_key])?;
    while let Some(row) = rows.next()? {
        let turn_id = TurnId::new(read_id(row, 0)?)?;
        let address = TurnAddress {
            scope: InvocationScope {
                thread_id: thread_id.clone(),
                exchange_id: exchange_id.into(),
                turn_id: turn_id.clone(),
            },
            thread_id: thread_id.clone(),
            turn_id,
        };
        for (position, report) in decode_reports(row.get_ref(1)?.as_str()?)? {
            ensure!(
                reports
                    .insert(position, (address.clone(), report))
                    .is_none(),
                "exchange has duplicate usage positions"
            );
        }
        if let Some(position) = row.get::<_, Option<u64>>(2)? {
            ensure!(
                completions
                    .insert(position, (address, row.get(3)?))
                    .is_none(),
                "exchange has duplicate usage completion positions"
            );
        }
    }
    for (expected, (position, (address, report))) in reports.into_iter().enumerate() {
        ensure!(
            expected == position,
            "exchange has a gap in usage positions"
        );
        metrics.usage_report(&address, &report)?;
    }
    for (expected, (position, (address, duration))) in completions.into_iter().enumerate() {
        ensure!(
            u64::try_from(expected)? == position,
            "exchange has a gap in completion positions"
        );
        metrics.restore_usage_completion(address, duration);
    }
    metrics.observe_elapsed(elapsed);
    Ok(metrics)
}

/// Retain accepted live usage under its original turn at a settlement boundary.
pub fn commit_resident_usage(connection: &Connection, exchange: &Exchange) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "resident usage requires a transaction"
    );
    let mut reports = BTreeMap::new();
    for (position, address, report) in exchange.metrics.usage_records() {
        ensure!(
            address.scope.exchange_id.as_str() == exchange.id
                && address.scope.thread_id.host_parts()?.0 == exchange.session_id,
            "resident usage changed its owning exchange"
        );
        let (_, turn_reports) = reports
            .entry(row_id(address.scope.turn_id.as_str())?)
            .or_insert_with(|| (address, BTreeMap::new()));
        turn_reports.insert(position, report);
    }
    let exchange_id = row_id(&exchange.id)?;
    let mut update = connection.prepare_cached(
        "UPDATE turn SET usage_reports_json = ?3, usage_breakdown_json = ?4,
             input_tokens = ?5, output_tokens = ?6, cached_input_tokens = ?7, reasoning_tokens = ?8
         WHERE id = ?1 AND exchange_id = ?2
           AND (usage_reports_json <> ?3 OR usage_breakdown_json IS NOT ?4)",
    )?;
    for (turn_id, (address, reports)) in reports {
        let breakdown = exchange.metrics.turn_usage_breakdown(address);
        let [input, output, cached, reasoning, _, _] = breakdown;
        update.execute(params![
            turn_id,
            exchange_id,
            encode_reports(&reports)?,
            serde_json::to_string(&breakdown)?,
            complete_total(input)?,
            complete_total(output)?,
            complete_total(cached)?,
            complete_total(reasoning)?,
        ])?;
    }
    Ok(())
}

/// Persist a native child's measurements against its local row, never its root invocation.
pub fn commit_child_usage(
    connection: &Connection,
    exchange: i64,
    local: i64,
    agent: &str,
    record: &Exchange,
) -> Result<()> {
    let address = record.turn[0].provider();
    let reports = record
        .metrics
        .usage_records()
        .map(|(slot, _, report)| (slot, report))
        .collect();
    let breakdown = record.metrics.turn_usage_breakdown(address);
    let [input, output, cached, reasoning, _, _] = breakdown;
    connection.execute(
        "UPDATE turn SET usage_reports_json=?4, usage_breakdown_json=?5,
        input_tokens=?6,output_tokens=?7,cached_input_tokens=?8,reasoning_tokens=?9
        WHERE exchange_id=?1 AND id=?2 AND agent_id=?3",
        params![
            exchange,
            local,
            agent,
            encode_reports(&reports)?,
            serde_json::to_string(&breakdown)?,
            complete_total(input)?,
            complete_total(output)?,
            complete_total(cached)?,
            complete_total(reasoning)?
        ],
    )?;
    Ok(())
}

/// Persist a prepared completion and all affected turn totals in the caller's transaction.
pub fn commit_completion(
    connection: &Connection,
    owner: TurnOwner<'_>,
    terminal: &TerminalTurn,
) -> Result<()> {
    let reports = terminal
        .usage
        .records()
        .map(|(slot, _, report)| (slot, report))
        .collect();
    let completion = terminal
        .usage
        .duration()
        .map(|(position, duration)| -> Result<_> {
            Ok((
                i64::try_from(position)?,
                duration.map(i64::try_from).transpose()?,
            ))
        })
        .transpose()?;
    write_prepared_usage(connection, owner, &reports, completion)?;
    write_breakdowns(connection, owner.exchange_id, terminal.usage.breakdowns())
}

pub fn commit_report(
    connection: &Connection,
    owner: TurnOwner<'_>,
    mutation: &UsageMutation,
    elapsed_ms: u64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "turn usage requires a transaction"
    );
    let (slot, previous, report) = mutation.record();
    let changed = connection.execute(
        "UPDATE turn SET usage_reports_json = json_set(usage_reports_json, ?3, ?4)
         WHERE id = ?1 AND exchange_id = ?2
           AND json_extract(usage_reports_json, ?3) IS ?5",
        params![
            row_id(owner.turn_id)?,
            row_id(owner.exchange_id)?,
            format!("$.\"{slot}\""),
            serde_json::to_string(report)?,
            previous.map(serde_json::to_string).transpose()?
        ],
    )?;
    ensure!(changed == 1, "usage report changed its durable predecessor");
    write_elapsed(connection, owner, elapsed_ms)?;
    write_breakdowns(connection, owner.exchange_id, mutation.breakdowns())
}

fn write_prepared_usage(
    connection: &Connection,
    owner: TurnOwner<'_>,
    reports: &BTreeMap<usize, &TurnUsageReport>,
    completion: Option<(i64, Option<i64>)>,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "turn usage requires a transaction"
    );
    let exchange_id = row_id(owner.exchange_id)?;
    if !reports.is_empty() || completion.is_some() {
        let changed = connection.execute(
            "UPDATE turn SET
                 usage_reports_json = json_patch(usage_reports_json, ?3),
                 usage_completion_position = coalesce(?4, usage_completion_position),
                 usage_completion_duration_ms = CASE
                      WHEN ?4 IS NULL THEN usage_completion_duration_ms ELSE ?5 END
             WHERE id = ?1 AND exchange_id = ?2
               AND (?4 IS NULL OR usage_completion_position IS NULL OR usage_completion_position = ?4)",
            params![row_id(owner.turn_id)?, exchange_id, encode_reports(reports)?,
                completion.map(|(position, _)| position), completion.and_then(|(_, duration)| duration)],
        )?;
        ensure!(changed == 1, "turn usage lost its admitted owner");
    }
    Ok(())
}

fn write_elapsed(connection: &Connection, owner: TurnOwner<'_>, elapsed_ms: u64) -> Result<()> {
    connection.execute(
        "UPDATE exchange SET observed_elapsed_ms = ?3 WHERE id = ?1 AND session_id = ?2
         AND observed_elapsed_ms < ?3",
        params![
            row_id(owner.exchange_id)?,
            owner.session_id,
            i64::try_from(elapsed_ms)?
        ],
    )?;
    Ok(())
}

fn write_breakdowns<'breakdown>(
    connection: &Connection,
    exchange_id: &str,
    breakdowns: impl Iterator<Item = (&'breakdown TurnId, &'breakdown UsageBreakdown)>,
) -> Result<()> {
    let exchange_id = row_id(exchange_id)?;
    let mut statement = connection.prepare_cached(
        "UPDATE turn SET input_tokens = ?3, output_tokens = ?4,
             cached_input_tokens = ?5, reasoning_tokens = ?6, usage_breakdown_json = ?7
         WHERE id = ?1 AND exchange_id = ?2",
    )?;
    for (turn, breakdown) in breakdowns {
        let [input, output, cached, reasoning, _, _] = *breakdown;
        let changed = statement.execute(params![
            row_id(turn.as_str())?,
            exchange_id,
            complete_total(input)?,
            complete_total(output)?,
            complete_total(cached)?,
            complete_total(reasoning)?,
            serde_json::to_string(breakdown)?,
        ])?;
        ensure!(changed == 1, "usage correction lost its admitted turn");
    }
    Ok(())
}

fn refresh_summary_totals(
    connection: &Connection,
    exchange_id: i64,
    metrics: &ExchangeMetrics,
) -> Result<()> {
    let usage = metrics.usage();
    connection.execute(
        "UPDATE exchange_summary SET token_input_count = ?2, token_cached_input_count = ?3,
             token_output_count = ?4, response_duration_ms = ?5
         WHERE exchange_id = ?1 AND EXISTS (
             SELECT 1 FROM exchange WHERE id = ?1 AND closed_at_ms IS NOT NULL AND state IN (3, 4, 5, 7)
         )",
        params![
            exchange_id,
            usage.input,
            usage.cached_input,
            usage.output,
            metrics.reported_response_ms,
        ],
    )?;
    refresh_model_output(connection, exchange_id)
}

fn complete_total((total, incomplete): (Option<u128>, bool)) -> Result<Option<i64>> {
    Ok(total
        .filter(|_| !incomplete)
        .map(i64::try_from)
        .transpose()?)
}

/// Read raw usage evidence for an addressed retained turn without reading other turns.
pub fn reports(connection: &Connection, owner: TurnOwner<'_>) -> Result<Vec<TurnUsageReport>> {
    let stored: Option<String> = connection
        .query_row(
            "SELECT usage_reports_json FROM turn WHERE id = ?1 AND exchange_id = ?2",
            params![row_id(owner.turn_id)?, row_id(owner.exchange_id)?],
            |row| row.get(0),
        )
        .optional()?;
    stored.map_or_else(
        || Ok(Vec::new()),
        |stored| Ok(decode_reports(&stored)?.into_values().collect()),
    )
}

fn encode_reports(reports: &BTreeMap<usize, &TurnUsageReport>) -> Result<String> {
    // Keep a report atomic when the completion transaction patches its position.
    let records = reports
        .iter()
        .map(|(&position, report)| Ok((position, serde_json::to_string(report)?)))
        .collect::<Result<BTreeMap<_, _>>>()?;
    Ok(serde_json::to_string(&records)?)
}

fn decode_reports(stored: &str) -> Result<BTreeMap<usize, TurnUsageReport>> {
    serde_json::from_str::<BTreeMap<usize, String>>(stored)?
        .into_iter()
        .map(|(position, report)| Ok((position, serde_json::from_str(&report)?)))
        .collect()
}

/// Refresh the measured normal-turn token total after a late usage correction.
fn refresh_model_output(connection: &Connection, exchange_id: i64) -> Result<()> {
    let normal = serde_json::to_string(&forge_provider_api::turn::TurnCompletionReason::Normal)?;
    connection.execute(
        "UPDATE exchange_summary SET response_token_output_count = (
             SELECT CASE WHEN count(*) = count(output_tokens) THEN sum(output_tokens) END
             FROM turn WHERE agent_id IS NULL AND exchange_id = ?1 AND estimated_model_active_ms > 0
                AND completion_reason = ?2
         ) WHERE exchange_id = ?1 AND estimated_model_active_ms > 0 AND EXISTS (
             SELECT 1 FROM exchange WHERE id = ?1 AND closed_at_ms IS NOT NULL AND state IN (3, 4, 5, 7)
         )",
        params![exchange_id, normal],
    )?;
    Ok(())
}
