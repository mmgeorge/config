use std::collections::BTreeMap;

use anyhow::{Context, Result, ensure};
use forge_provider_api::{InvocationScope, TurnAddress, TurnId, TurnUsageReport};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    exchange::{
        Exchange, ExchangeMetrics, TerminalTurn, ThreadUsageBaseline, UsageBreakdown, UsageMutation,
    },
    provider::{ScopeOwner, ThreadOwner},
    storage::{
        SqliteStore,
        history_usage::{SessionTokenSpend, SettledUsage},
    },
};

use super::{
    admission::{read_id, row_id},
    session::record::ForkState,
    state_code::StateCode,
    turn::{TurnOwner, addressed_owner},
};

/// One usage-bearing turn and the identity of its owning session.
pub(crate) struct UsageTurn<'turn> {
    pub session_id: &'turn str,
    pub profile: Option<String>,
    pub provider: String,
    pub native_id: Option<String>,
    pub forked: bool,
    pub model: Option<String>,
    pub breakdown: UsageBreakdown,
}

impl SqliteStore {
    /// Sum committed token expenditure for the root and its managed descendants.
    pub(crate) fn session_token_spend(&self, root: &str) -> Result<SessionTokenSpend> {
        let mut spend = SessionTokenSpend::default();
        self.usage_turns(root, false, |turn| {
            spend.add(
                turn.profile.is_some(),
                [turn.breakdown[0], turn.breakdown[1]],
            );
            Ok(())
        })?;
        Ok(spend)
    }

    /// Read usage-bearing turns and their original session identities from one snapshot.
    pub(crate) fn usage_turns(
        &self,
        root: &str,
        include_model: bool,
        mut add: impl FnMut(UsageTurn<'_>) -> Result<()>,
    ) -> Result<()> {
        self.read_snapshot(|| {
            let mut statement = self.connection.prepare_cached(
                "WITH RECURSIVE member(id) AS (
                     SELECT id FROM session WHERE id = ?1 AND deleted = 0
                     UNION
                     SELECT child.id FROM session AS child JOIN member ON child.parent_id = member.id
                     WHERE child.session_type = 4
                 ), owners(id, profile, provider, native_id, forked) AS (
                     SELECT session.id, subagent.profile, provider, provider_thread_id,
                            (fork.source_turn_id IS NOT NULL AND fork.state <> ?4)
                                OR coalesce(fork.state = ?3, 0) OR coalesce(subagent.forked, 0)
                     FROM member JOIN session USING (id)
                     LEFT JOIN subagent ON subagent.session_id = session.id
                     LEFT JOIN fork ON fork.session_id = session.id
                     WHERE session.deleted = 0
                 )
                 SELECT owner.id, owner.profile, owner.provider, owner.native_id, owner.forked,
                        CASE WHEN ?2 THEN turn.model_id END, turn.usage_breakdown_json
                 FROM owners AS owner
                 JOIN exchange ON exchange.session_id = owner.id
                 JOIN turn ON turn.exchange_id = exchange.id
                 WHERE turn.started_at_ms IS NOT NULL OR turn.usage_breakdown_json IS NOT NULL
                 ORDER BY exchange.id, turn.id",
            )?;
            let mut rows = statement.query(params![
                root,
                include_model,
                StateCode(ForkState::ReadyCopied),
                // A continued chat's source turn inherits no native context.
                StateCode(ForkState::Ready),
            ])?;
            while let Some(row) = rows.next()? {
                let breakdown: Option<String> = row.get(6)?;
                add(UsageTurn {
                    session_id: row.get_ref(0)?.as_str()?,
                    profile: row.get(1)?,
                    provider: row.get(2)?,
                    native_id: row.get(3)?,
                    forked: row.get(4)?,
                    model: row.get(5)?,
                    breakdown: breakdown.as_deref().map(serde_json::from_str).transpose()?
                        .unwrap_or([(None, true); 6]),
                })?;
            }
            Ok(())
        })
    }

    /// Load the latest visible cumulative baseline once when an owner attaches or rewinds.
    pub(crate) fn following_session_metrics(
        &self,
        session_id: &str,
    ) -> Result<Option<(String, Vec<ThreadUsageBaseline>)>> {
        self.read_snapshot(|| {
            let exchange_id = self
                .connection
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
            let following =
                ledger(&self.connection, session_id, &exchange_id)?.following_usage_baseline();
            Ok(Some((exchange_id, following)))
        })
    }

    pub(in crate::storage) fn save_event_settled_usage(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        report: &TurnUsageReport,
    ) -> Result<SettledUsage> {
        let owner = addressed_owner(session_id, address)?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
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
            "SELECT count(*) FROM turn WHERE exchange_id = ?1 AND started_at_ms IS NOT NULL",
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
}

/// Retain native cumulative counters at admission so reopen charges only new usage.
pub(super) fn retain_baseline(connection: &Connection, exchange: &Exchange) -> Result<()> {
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
pub(super) fn ledger(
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
         FROM turn WHERE exchange_id = ?1
            AND (usage_reports_json <> '{}' OR usage_completion_position IS NOT NULL)",
    )?;
    let thread_id = ThreadOwner::root(session_id).thread_id();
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
pub(in crate::storage) fn commit_resident_usage(
    connection: &Connection,
    exchange: &Exchange,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "resident usage requires a transaction"
    );
    let mut reports = BTreeMap::new();
    for (position, address, report) in exchange.metrics.usage_records() {
        ensure!(
            address.scope.exchange_id.as_str() == exchange.id
                && address.scope.owner().session_id().as_str() == exchange.session_id,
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

/// Persist a prepared completion and all affected turn totals in the caller's transaction.
pub(super) fn commit_completion(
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

fn commit_report(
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
         WHERE exchange_id = ?1",
        params![
            exchange_id,
            usage.input,
            usage.cached_input,
            usage.output,
            metrics.reported_response_ms,
        ],
    )?;
    super::exchange_summary::refresh_model_output(connection, exchange_id)
}

fn complete_total((total, incomplete): (Option<u128>, bool)) -> Result<Option<i64>> {
    Ok(total
        .filter(|_| !incomplete)
        .map(i64::try_from)
        .transpose()?)
}

/// Read raw usage evidence for an addressed retained turn without reading other turns.
pub(super) fn reports(
    connection: &Connection,
    owner: TurnOwner<'_>,
) -> Result<Vec<TurnUsageReport>> {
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

#[cfg(test)]
mod tests {
    use forge_provider_api::{UsageReportId, usage::TokenUsage};
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    use super::super::{fork, session};
    use super::*;
    use crate::storage::test::session as fixture_session;

    #[test]
    fn a_provider_continuation_owns_a_fresh_usage_history() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let transaction = store.connection.transaction()?;
        let source = session::SessionRow::from_session(&fixture_session("source", "/workspace"), None);
        session::create(&transaction, &source)?;
        transaction.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind)
             VALUES (1, 'source', 3, 1, 3, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                               started_at_ms, finished_at_ms)
             VALUES (1, 1, 'codex', 2, 1, 2, 3);",
        )?;
        let mut child = session::SessionRow::from_session(&fixture_session("child", "/workspace"), None);
        child.provider = "other-provider".to_owned();
        child.parent = session::SessionParent::Fork("source".to_owned());
        fork::admit(&transaction, "source", child, fork::Boundary::Continuation)?;
        transaction.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (2, 'child', 1, 4, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms)
             VALUES (2, 2, 'other-provider', 1, 4, 5);",
        )?;
        transaction.commit()?;

        let mut owners = Vec::new();
        store.usage_turns("child", false, |turn| {
            owners.push((turn.session_id.to_owned(), turn.forked));
            Ok(())
        })?;
        assert_eq!(owners, [("child".to_owned(), false)]);
        Ok(())
    }

    #[test]
    fn resident_usage_correction_writes_only_changed_totals() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        connection.execute_batch(include_str!("schema.sql"))?;
        connection.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                  deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'source', 1, 1, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
             VALUES (1, 1, 'codex', 1, 1), (2, 1, 'codex', 1, 2), (3, 1, 'codex', 1, 3);
             CREATE TEMP TABLE amended_usage (turn_id INTEGER NOT NULL);
             CREATE TEMP TRIGGER record_usage_write AFTER UPDATE OF input_tokens ON turn
             BEGIN INSERT INTO amended_usage VALUES (NEW.id); END;",
        )?;
        let mut metrics = ExchangeMetrics::default();
        let snapshot = |id, time, amount| -> Result<_> {
            let tokens = TokenUsage {
                input: Some(amount),
                ..Default::default()
            };
            Ok(TurnUsageReport::tokens(
                UsageReportId::new(id)?,
                None,
                time,
                Some(tokens.clone()),
                Some(tokens),
                Some(amount),
            )?)
        };
        let first = snapshot("first", 10, 10)?;
        let second = snapshot("second", 30, 30)?;
        let independent = TurnUsageReport::accounting(
            UsageReportId::new("independent")?,
            40,
            Some(TokenUsage {
                input: Some(7),
                ..Default::default()
            }),
            None,
        )?;
        for (turn_id, report) in [("1", first), ("2", second), ("3", independent)] {
            let owner = TurnOwner {
                session_id: "source",
                exchange_id: "1",
                turn_id,
            };
            let address = fixture_address(owner)?;
            let mutation = metrics
                .prepare_usage_report(&address, &report)?
                .context("new report")?;
            let transaction = connection.transaction()?;
            commit_report(&transaction, owner, &mutation, 3)?;
            transaction.commit()?;
            metrics
                .project_usage(mutation)
                .context("prepared report lost its predecessor")?;
        }
        connection.execute("DELETE FROM amended_usage", [])?;
        connection.flush_prepared_statement_cache();
        connection.authorizer(Some(|request: AuthContext<'_>| match request.action {
            AuthAction::Select => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;

        let owner = TurnOwner {
            session_id: "source",
            exchange_id: "1",
            turn_id: "1",
        };
        let address = fixture_address(owner)?;
        let correction = snapshot("late snapshot", 20, 15)?;
        let mutation = metrics
            .prepare_usage_report(&address, &correction)?
            .context("new report")?;
        let transaction = connection.transaction()?;
        commit_report(&transaction, owner, &mutation, 4)?;
        transaction.commit()?;
        metrics
            .project_usage(mutation)
            .context("prepared correction lost its predecessor")?;
        connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;

        let written = connection
            .prepare("SELECT turn_id FROM amended_usage ORDER BY turn_id")?
            .query_map([], |row| row.get::<_, i64>(0))?
            .collect::<rusqlite::Result<Vec<_>>>()?;
        assert_eq!(written, [1, 2]);
        let totals = connection
            .prepare("SELECT input_tokens FROM turn ORDER BY id")?
            .query_map([], |row| row.get::<_, i64>(0))?
            .collect::<rusqlite::Result<Vec<_>>>()?;
        assert_eq!(totals, [15, 15, 7]);
        let reopened = ledger(&connection, "source", "1")?;
        assert!(
            reopened
                .prepare_usage_report(&address, &correction)?
                .is_none()
        );
        assert_eq!(reopened.usage().input, Some(37));
        assert_eq!(reopened.observed_elapsed_ms, 4);
        Ok(())
    }

    fn fixture_address(owner: TurnOwner<'_>) -> Result<TurnAddress> {
        let thread_id = ThreadOwner::root(owner.session_id).thread_id();
        let turn_id = TurnId::new(owner.turn_id)?;
        Ok(TurnAddress {
            scope: InvocationScope {
                thread_id: thread_id.clone(),
                exchange_id: owner.exchange_id.into(),
                turn_id: turn_id.clone(),
            },
            thread_id,
            turn_id,
        })
    }
}
