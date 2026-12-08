use anyhow::{Context, Result, ensure};
use forge_provider_api::{CompletedTurn, InvocationScope, TurnAddress, TurnId, TurnUsageReport};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
use serde::{Deserialize, Serialize};

use crate::{
    exchange::{Exchange, ExchangeMetrics, UsageMutation},
    provider::ThreadOwner,
    storage::{
        SqliteStore,
        history_usage::{SessionTokenSpend, SettledUsage},
    },
};

use super::{
    admission::{read_id, row_id},
    turn::{TurnOwner, addressed_owner},
};

#[derive(Deserialize, Serialize)]
struct Observation {
    report: TurnUsageReport,
    elapsed_ms: u64,
}

/// One usage-bearing turn and the identity of its owning session.
pub(crate) struct UsageTurn<'turn> {
    pub session_id: &'turn str,
    pub profile: Option<String>,
    pub id: TurnId,
    pub provider: String,
    pub native_id: Option<String>,
    pub forked: bool,
    pub model: Option<String>,
    pub metrics: &'turn ExchangeMetrics,
}

impl SqliteStore {
    /// Sum committed token expenditure for the root and its managed descendants.
    pub(crate) fn session_token_spend(&self, root: &str) -> Result<SessionTokenSpend> {
        let mut spend = SessionTokenSpend::default();
        self.usage_turns(root, false, |turn| {
            spend.add(turn.profile.is_some(), turn.metrics.turn_spend(&turn.id));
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
                            fork.source_turn_id IS NOT NULL OR EXISTS (
                                SELECT 1 FROM session_event AS selection
                                WHERE selection.session_id = session.id
                                  AND selection.kind = 'managed_profile_selected'
                                  AND json_extract(selection.details, '$.selection.forked') = 1
                            )
                     FROM member JOIN session USING (id)
                     LEFT JOIN subagent ON subagent.session_id = session.id
                     LEFT JOIN fork ON fork.session_id = session.id
                     WHERE session.deleted = 0
                 )
                 SELECT owner.id, owner.profile, exchange.id, request.turn_id, owner.provider,
                        owner.native_id, owner.forked, CASE WHEN ?2 THEN (
                            SELECT json_extract(model.details, '$.model_id')
                            FROM session_event AS model
                            WHERE model.turn_id = request.turn_id AND model.kind = 'turn_model_resolved'
                            ORDER BY model.event_id DESC LIMIT 1
                        ) END
                 FROM owners AS owner
                 JOIN exchange ON exchange.session_id = owner.id
                 JOIN session_event AS request ON request.exchange_id = exchange.id
                     AND request.kind = 'turn_requested'
                 WHERE EXISTS (
                     SELECT 1 FROM session_event AS evidence
                     WHERE evidence.turn_id = request.turn_id AND (
                         evidence.kind = 'turn_usage' OR
                         (evidence.kind = 'turn_timing' AND
                          json_extract(evidence.details, '$.native_started_at_ms') IS NOT NULL)
                     )
                 )
                 ORDER BY exchange.id, request.event_id",
            )?;
            let mut rows = statement.query(params![root, include_model])?;
            let mut exchange = String::new();
            let mut metrics = ExchangeMetrics::default();
            while let Some(row) = rows.next()? {
                let exchange_id = super::admission::read_id(row, 2)?;
                if exchange != exchange_id {
                    metrics = ledger(
                        &self.connection,
                        row.get_ref(0)?.as_str()?,
                        &exchange_id,
                        i64::MAX,
                    )?;
                    exchange.clear();
                    exchange.push_str(&exchange_id);
                }
                add(UsageTurn {
                    session_id: row.get_ref(0)?.as_str()?,
                    profile: row.get(1)?,
                    id: TurnId::new(super::admission::read_id(row, 3)?)?,
                    provider: row.get(4)?,
                    native_id: row.get(5)?,
                    forked: row.get(6)?,
                    model: row.get(7)?,
                    metrics: &metrics,
                })?;
            }
            Ok(())
        })
    }

    /// Preserve a report under the same attempt that accepted it in memory.
    pub(in crate::storage) fn save_event_usage_report(
        &mut self,
        exchange: &Exchange,
        mutation: &UsageMutation,
    ) -> Result<()> {
        let owner = addressed_owner(&exchange.session_id, mutation.address())?;
        ensure!(
            owner.exchange_id == exchange.id,
            "usage changed its owning exchange"
        );
        let (_, predecessor, report) = mutation.record();
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let current =
            latest(&transaction, owner, report)?.map(|(_, observation)| observation.report);
        ensure!(
            current.as_ref() == predecessor || current.as_ref() == Some(report),
            "usage report changed its durable predecessor"
        );
        retain(
            &transaction,
            owner,
            report,
            exchange.metrics.observed_elapsed_ms,
        )?;
        refresh_turn_totals(&transaction, owner)?;
        if exchange.is_finished() {
            super::exchange_summary::refresh_parent(&transaction, owner.exchange_id)?;
        }
        transaction.commit()?;
        Ok(())
    }

    pub(in crate::storage) fn event_following_exchange_metrics(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<ExchangeMetrics> {
        self.read_snapshot(|| {
            let owns_exchange: bool = self.connection.query_row(
                "SELECT EXISTS(SELECT 1 FROM exchange WHERE id = ?1 AND session_id = ?2)",
                params![exchange_id, session_id],
                |row| row.get(0),
            )?;
            ensure!(owns_exchange, "previous exchange disappeared");
            Ok(ExchangeMetrics::following(&ledger(
                &self.connection,
                session_id,
                exchange_id,
                i64::MAX,
            )?))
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
        if owner.native_started_at(&transaction)?.is_none()
            || owner.retained_finish(&transaction)?.is_none()
        {
            return Ok(SettledUsage::Unresolved);
        }
        let metrics = ledger(&transaction, session_id, owner.exchange_id, i64::MAX)?;
        let Some(mutation) = metrics.prepare_usage_report(address, report)? else {
            return Ok(SettledUsage::Duplicate);
        };
        let turn_count: i64 = transaction.query_row(
            "SELECT count(DISTINCT turn_id) FROM session_event
             WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'turn_timing'
               AND json_extract(details, '$.native_started_at_ms') IS NOT NULL",
            params![session_id, owner.exchange_id],
            |row| row.get(0),
        )?;
        let elapsed_ms = metrics.observed_elapsed_ms;
        retain(&transaction, owner, mutation.record().2, elapsed_ms)?;
        refresh_turn_totals(&transaction, owner)?;
        super::exchange_summary::refresh_parent(&transaction, owner.exchange_id)?;
        transaction.commit()?;
        Ok(SettledUsage::Committed {
            exchange_id: owner.exchange_id.to_owned(),
            turn_count: usize::try_from(turn_count)?,
            elapsed_ms,
            mutation: Box::new(mutation),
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
    let previous: Option<String> = connection
        .query_row(
            "SELECT details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND kind IN ('exchange_accounting_baseline', 'turn_usage', 'turn_collected')
         AND kind = 'exchange_accounting_baseline'",
            params![exchange.session_id, exchange.id],
            |row| row.get(0),
        )
        .optional()?;
    if let Some(previous) = previous {
        ensure!(previous == details, "exchange accounting baseline changed");
        return Ok(());
    }
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, 'exchange_accounting_baseline', ?3, ?4)",
        params![
            exchange.session_id,
            exchange.id,
            exchange.created_at_ms,
            details
        ],
    )?;
    Ok(())
}

/// Rebuild the exchange's ordered accounting through an inclusive history boundary.
pub(super) fn ledger(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    cutoff: i64,
) -> Result<ExchangeMetrics> {
    let mut statement = connection.prepare_cached(
        "SELECT kind, turn_id, details FROM session_event
         WHERE exchange_id = ?1 AND session_id = ?2 AND event_id <= ?3
           AND kind IN ('exchange_accounting_baseline', 'turn_usage', 'turn_collected')
         ORDER BY event_id",
    )?;
    let owner = ThreadOwner::root(session_id);
    let thread_id = owner.thread_id();
    let mut metrics = ExchangeMetrics::default();
    let mut rows = statement.query(params![exchange_id, session_id, cutoff])?;
    while let Some(row) = rows.next()? {
        let kind: String = row.get(0)?;
        let details: String = row.get(2)?;
        if kind == "exchange_accounting_baseline" {
            metrics = ExchangeMetrics::from_usage_baseline(serde_json::from_str(&details)?);
            continue;
        }
        let turn_id = TurnId::new(read_id(row, 1)?)?;
        let address = TurnAddress {
            scope: InvocationScope {
                thread_id: thread_id.clone(),
                exchange_id: exchange_id.into(),
                turn_id: turn_id.clone(),
            },
            thread_id: thread_id.clone(),
            turn_id,
        };
        if kind == "turn_usage" {
            let observation: Observation = serde_json::from_str(&details)?;
            metrics.usage_report(&address, &observation.report)?;
            metrics.observe_elapsed(observation.elapsed_ms);
        } else {
            let receipt: CompletedTurn = serde_json::from_str(&details)?;
            let completion = metrics.prepare_usage_completion(&address, receipt.result())?;
            metrics
                .project_usage_completion(&completion)
                .context("accounting lost its prepared completion")?;
        }
    }
    Ok(metrics)
}

/// Reconcile persisted turn totals after recording accounting evidence in this transaction.
///
/// A late cumulative counter can change attribution across turns in the same exchange. Keep
/// partial measures in the observations and save only categories covered in full.
pub(super) fn refresh_turn_totals(connection: &Connection, owner: TurnOwner<'_>) -> Result<()> {
    let exchange_id = row_id(owner.exchange_id)?;
    let metrics = ledger(connection, owner.session_id, owner.exchange_id, i64::MAX)?;
    let mut statement = connection.prepare_cached("SELECT id FROM turn WHERE exchange_id = ?1")?;
    let turns = statement
        .query_map([exchange_id], |row| row.get::<_, i64>(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    let mut statement = connection.prepare_cached(
        "UPDATE turn SET input_tokens = ?3, output_tokens = ?4,
             cached_input_tokens = ?5, reasoning_tokens = ?6
         WHERE id = ?1 AND exchange_id = ?2
           AND (input_tokens, output_tokens, cached_input_tokens, reasoning_tokens)
               IS NOT (?3, ?4, ?5, ?6)",
    )?;
    for turn in turns {
        let id = TurnId::new(turn.to_string())?;
        let [input, output, cached, reasoning, _, _] = metrics.turn_breakdown(&id);
        statement.execute(params![
            turn,
            exchange_id,
            complete_total(input)?,
            complete_total(output)?,
            complete_total(cached)?,
            complete_total(reasoning)?,
        ])?;
    }
    let usage = metrics.usage();
    connection.execute(
        "UPDATE exchange_summary SET token_input_count = ?2, token_cached_input_count = ?3,
             token_output_count = ?4, response_token_output_count = ?5, response_duration_ms = ?6
         WHERE exchange_id = ?1",
        params![
            exchange_id,
            usage.input,
            usage.cached_input,
            usage.output,
            metrics.reported_output_tokens,
            metrics.reported_response_ms,
        ],
    )?;
    Ok(())
}

fn complete_total((total, incomplete): (Option<u128>, bool)) -> Result<Option<i64>> {
    Ok(total
        .filter(|_| !incomplete)
        .map(i64::try_from)
        .transpose()?)
}

/// Record the next version of an identified accounting report under its original turn.
///
/// Exact retries reuse the saved event. Complementary measures extend the report for
/// later snapshots. Conflicting measures fail before changing history.
pub(super) fn retain(
    connection: &Connection,
    owner: TurnOwner<'_>,
    incoming: &TurnUsageReport,
    elapsed_ms: u64,
) -> Result<i64> {
    ensure!(
        !connection.is_autocommit(),
        "turn usage requires a transaction"
    );
    let report_id = incoming.report_id().as_str();
    let previous = latest(connection, owner, incoming)?;
    let observation = if let Some((event_id, mut observation)) = previous {
        if !observation.report.merge(incoming)? && elapsed_ms <= observation.elapsed_ms {
            return Ok(event_id);
        }
        observation.elapsed_ms = observation.elapsed_ms.max(elapsed_ms);
        observation
    } else {
        Observation {
            report: incoming.clone(),
            elapsed_ms,
        }
    };
    connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
         SELECT session_id, exchange_id, turn_id, ?4, 'turn_usage', ?5, ?6
         FROM session_event WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND kind = 'turn_requested'
         RETURNING event_id",
        params![owner.session_id, owner.exchange_id, owner.turn_id, report_id, incoming.observed_at_ms(), serde_json::to_string(&observation)?],
        |row| row.get(0),
    ).optional()?.context("usage report has no admitted turn")
}

fn latest(
    connection: &Connection,
    owner: TurnOwner<'_>,
    report: &TurnUsageReport,
) -> Result<Option<(i64, Observation)>> {
    let row: Option<(i64, String)> = connection
        .query_row(
            "SELECT event_id, details FROM session_event WHERE turn_id = ?1 AND item_id = ?2
             AND session_id = ?3 AND exchange_id = ?4 AND kind = 'turn_usage'
         ORDER BY event_id DESC LIMIT 1",
            params![
                owner.turn_id,
                report.report_id().as_str(),
                owner.session_id,
                owner.exchange_id
            ],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    row.map(|(id, details)| Ok((id, serde_json::from_str(&details)?)))
        .transpose()
}

/// Read one version of each report for the selected turn through an inclusive cutoff.
pub(super) fn reports(
    connection: &Connection,
    owner: TurnOwner<'_>,
    cutoff: i64,
) -> Result<Vec<TurnUsageReport>> {
    let mut statement = connection.prepare_cached(
        "SELECT report.details FROM session_event AS report
         WHERE report.turn_id = ?1 AND report.session_id = ?2 AND report.exchange_id = ?3
             AND report.kind = 'turn_usage' AND report.event_id <= ?4
             AND NOT EXISTS (
                 SELECT 1 FROM session_event AS newer WHERE newer.turn_id = report.turn_id
                     AND newer.item_id = report.item_id AND newer.kind = 'turn_usage'
                     AND newer.event_id > report.event_id AND newer.event_id <= ?4
             )
         ORDER BY report.item_id",
    )?;
    let mut rows = statement.query(params![
        owner.turn_id,
        owner.session_id,
        owner.exchange_id,
        cutoff
    ])?;
    let mut reports = Vec::new();
    while let Some(row) = rows.next()? {
        let observation: Observation = serde_json::from_str(&row.get::<_, String>(0)?)?;
        reports.push(observation.report);
    }
    Ok(reports)
}

#[cfg(test)]
mod tests {
    use forge_provider_api::{UsageReportId, usage::TokenUsage};

    use crate::exchange::ExchangeState;

    use super::super::exchange::ExchangeOwner;
    use super::*;

    #[test]
    fn report_merges_complementary_native_evidence_within_its_visibility_cutoff() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        super::super::schema::initialize_current(&mut connection)?;
        let transaction = connection.transaction()?;
        transaction.execute(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1)",
            [],
        )?;
        ExchangeOwner {
            session_id: "source",
            exchange_id: "1",
        }
        .open(&transaction, 1, ExchangeState::Running)?;
        let owner = TurnOwner {
            session_id: "source",
            exchange_id: "1",
            turn_id: "1",
        };
        owner.request(&transaction, 2)?;
        let id = UsageReportId::new("report")?;
        let timing = TurnUsageReport::timing(id.clone(), 3, 4);
        let original = retain(&transaction, owner, &timing, 2)?;
        assert_eq!(retain(&transaction, owner, &timing, 2)?, original);
        let interval = TurnUsageReport::interval(id.clone(), None, 4, Some(2), Some(6))?;
        let revised = retain(&transaction, owner, &interval, 3)?;
        assert!(revised > original);
        assert!(
            retain(
                &transaction,
                owner,
                &TurnUsageReport::timing(id.clone(), 5, 5),
                4
            )
            .is_err()
        );
        assert_eq!(reports(&transaction, owner, original)?, [timing.clone()]);
        let mut combined = timing;
        combined.merge(&interval)?;
        assert_eq!(reports(&transaction, owner, i64::MAX)?, [combined]);
        assert_eq!(
            ledger(&transaction, owner.session_id, owner.exchange_id, i64::MAX)?
                .observed_elapsed_ms,
            3
        );
        transaction.execute(
            "UPDATE exchange SET state = 3, closed_at_ms = 5 WHERE id = 1",
            [],
        )?;
        let summary = super::super::exchange_summary::record::CompletedExchangeSummary::new(
            1,
            crate::exchange::ExchangeOutcome::Complete,
        );
        summary.write(&transaction)?;
        let usage = TurnUsageReport::accounting(
            id,
            6,
            Some(TokenUsage {
                input: Some(11),
                cached_input: Some(0),
                output: Some(5),
                reasoning: None,
            }),
            None,
        )?;
        let accepted = retain(&transaction, owner, &usage, 3)?;
        assert_eq!(retain(&transaction, owner, &usage, 3)?, accepted);
        refresh_turn_totals(&transaction, owner)?;
        transaction.commit()?;

        type Counter = Option<i64>;
        let totals: (Counter, Counter, Counter, Counter) = connection.query_row(
            "SELECT input_tokens, cached_input_tokens, output_tokens, reasoning_tokens
             FROM turn WHERE id = 1",
            [],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
        )?;
        assert_eq!(totals, (Some(11), Some(0), Some(5), None));
        let summary = super::super::exchange_summary::read_one(&connection, "source", "1")?
            .context("settled exchange summary disappeared")?;
        assert_eq!(summary.token_input_count, Some(11));
        assert_eq!(summary.token_cached_input_count, Some(0));
        assert_eq!(summary.token_output_count, Some(5));
        assert_eq!(
            summary.exchange_outcome,
            crate::exchange::ExchangeOutcome::Complete
        );
        Ok(())
    }
}
