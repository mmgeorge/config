use anyhow::{Result, ensure};
use serde::Serialize;

use crate::exchange::{Exchange, ThreadUsageBaseline, UsageMutation};
use crate::provider::ScopeOwner;
use forge_provider_api::{TurnAddress, TurnUsageReport};

use super::SqliteStore;

/// A known token subtotal and whether it omits any measurements.
#[derive(Clone, Copy, Default)]
pub(crate) struct TokenAmount {
    sum: u128,
    known: bool,
    partial: bool,
}

impl TokenAmount {
    pub(crate) fn add(&mut self, (sum, partial): (Option<u128>, bool)) {
        self.sum += sum.unwrap_or_default();
        self.known |= sum.is_some();
        self.partial |= partial;
    }

    pub(crate) fn reported(self) -> ReportedTokenAmount {
        ReportedTokenAmount {
            count: (self.known || !self.partial).then(|| self.sum.to_string()),
            partial: self.partial,
        }
    }
}

/// Token expenditure grouped by original execution owner.
#[derive(Default)]
pub(crate) struct SessionTokenSpend {
    total: [TokenAmount; 2],
    main: [TokenAmount; 2],
    subagents: [TokenAmount; 2],
}

/// Displayable token amounts in input and output order, using decimal strings for exact counts.
#[derive(Serialize)]
pub(crate) struct SessionTokenReport {
    total: [ReportedTokenAmount; 2],
    main: [ReportedTokenAmount; 2],
    subagents: [ReportedTokenAmount; 2],
}

#[derive(Serialize)]
pub(crate) struct ReportedTokenAmount {
    #[serde(skip_serializing_if = "Option::is_none")]
    count: Option<String>,
    partial: bool,
}

impl SessionTokenSpend {
    /// Add the canonical input and output measurements for one native turn.
    pub(super) fn add(&mut self, child: bool, spend: [(Option<u128>, bool); 2]) {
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
    pub(crate) fn report(self) -> SessionTokenReport {
        SessionTokenReport {
            total: self.total.map(TokenAmount::reported),
            main: self.main.map(TokenAmount::reported),
            subagents: self.subagents.map(TokenAmount::reported),
        }
    }
}

pub(crate) enum SettledUsage {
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

impl SqliteStore {
    /// Update the accounting of a settled turn without opening its source or item records.
    pub(crate) fn save_settled_usage(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        report: &TurnUsageReport,
    ) -> Result<SettledUsage> {
        let owner = address.scope.owner();
        ensure!(
            owner.session_id().as_str() == session_id,
            "usage crosses original session"
        );
        if let Some(failure) = self.history_write_failure(session_id) {
            return Err(failure.into());
        }
        { self.save_event_settled_usage(session_id, address, report) }
    }

    /// Commit an accepted report at its original slot after the ordered writer prefix.
    pub(crate) fn save_usage_report(
        &mut self,
        exchange: &Exchange,
        mutation: &UsageMutation,
        elapsed_ms: u64,
    ) -> Result<()> {
        if let Some(failure) = self.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        { self.save_event_usage_report(exchange, mutation, elapsed_ms) }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use anyhow::Context;
    use forge_provider_api::usage::TokenUsage;
    use forge_provider_api::{ProviderEvent, TurnEvent, UsageReportId};
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};
    use rusqlite::{Connection, params};

    fn usage_exchange(store: &mut SqliteStore, id: &str) -> Result<Exchange> {
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange(id);
        {
            store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        }
        Ok(exchange)
    }

    #[test]
    fn session_token_spend_matches_editor_recording() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        for (owner, parent) in [
            ("session", None),
            ("child", Some("session")),
            ("nested", Some("child")),
            ("unrelated", None),
        ] {
            store.save_session(&super::super::test::session(owner, "D:/work"))?;
            if let Some(parent) = parent {
                store.connection().execute(
                    "UPDATE session SET session_type = 4, parent_id = ?2 WHERE id = ?1",
                    params![owner, parent],
                )?;
                store.connection().execute(
                    "INSERT INTO subagent (session_id, profile, model_id, service_tier, source,
                                          instructions, forked, reasoning_effort, approval_mode, write_access)
                     VALUES (?1, 'worker', 'mock', 0, 'model', '', 0, 'medium', 'ask', 'read_only')",
                    [owner],
                )?;
            }
            store.save_agent_run(&crate::agent::Agent::primary(owner, 0))?;
        }

        for (owner, exchange_id, ordinal, input, output) in [
            ("session", "main", 1, 52_000, Some(8_100)),
            ("child", "first", 1, 20_000, Some(2_000)),
            ("child", "follow-up", 2, 8_000, None),
            ("nested", "nested", 1, 4_000, Some(2_300)),
            ("unrelated", "other", 1, 18_000, Some(10_000)),
        ] {
            let mut exchange = super::super::test::running_exchange(exchange_id);
            exchange.session_id = owner.into();
            exchange.agent_id = format!("{owner}:agent:primary");
            exchange.ordinal = ordinal;
            store.save_allocated_exchange_opening(&mut exchange, None, None)?;
            let address = crate::storage::test::next_indexed_turn_address(&store, &exchange)?;
            start_usage_turn(&mut store, &mut exchange, &address, 30)?;
            let report = TurnUsageReport::tokens(
                UsageReportId::new("tokens")?,
                None,
                35,
                Some(TokenUsage {
                    input: Some(input),
                    output,
                    ..Default::default()
                }),
                None,
                None,
            )?;
            let mutation = exchange
                .metrics
                .prepare_usage_report(&address, &report)?
                .context("token report must add new accounting")?;
            store.save_usage_report(&exchange, &mutation, exchange.metrics.observed_elapsed_ms)?;

            let queued = crate::storage::test::next_indexed_turn_address(&store, &exchange)?;
            super::super::test::seed_event_turn_request(&store, &queued.scope, 32)?;
        }

        let result = serde_json::to_value(store.session_token_spend("session")?.report())?;
        assert_eq!(result["total"][0]["count"], "84000");
        assert_eq!(result["total"][1]["count"], "12400");
        assert_eq!(result["subagents"][1]["partial"], true);
        forge_recorded_fixtures::assert_matches_recording("session-token-spend.json", &result);
        Ok(())
    }

    fn start_usage_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
        at: i64,
    ) -> Result<()> {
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
        assert!(store.save_native_turn_start(exchange, &start, &[])?);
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
        store.save_terminal_turn(exchange, &terminal, &[])?;
        exchange.apply_terminal_turn(&terminal);
        Ok(())
    }

    fn close_usage_exchange(store: &mut SqliteStore, exchange: &mut Exchange) -> Result<()> {
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, 45)?;
        {
            store.save_event_exchange_close(exchange)?;
            *exchange = store
                .load_exchange(&exchange.id)?
                .context("missing durable usage owner")?;
        }
        Ok(())
    }

    fn deny_transcript_reads(connection: &Connection) {
        connection.flush_prepared_statement_cache();
        connection
            .authorizer(Some(|request: AuthContext<'_>| match request.action {
                AuthAction::Read {
                    table_name: "content_chunk" | "exchange_text" | "tool_call",
                    ..
                }
                | AuthAction::Read {
                    table_name: "exchange",
                    column_name: "opening_stream_id",
                } => Authorization::Deny,
                _ => Authorization::Allow,
            }))
            .expect("install the transcript-read guard");
    }

    #[test]
    fn settled_usage_applies_without_source_history() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let mut exchange = usage_exchange(&mut store, "settled-usage")?;
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
        start_usage_turn(&mut store, &mut exchange, &address, 30)?;
        let report = TurnUsageReport::timing(UsageReportId::new("first")?, 48, 7);
        assert!(matches!(
            store.save_settled_usage(&exchange.session_id, &address, &report)?,
            SettledUsage::Unresolved
        ));

        let outcome = crate::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        };
        {
            finish_indexed_usage_turn(&mut store, &mut exchange, &address, outcome, 44)?;
        }
        close_usage_exchange(&mut store, &mut exchange)?;
        let SettledUsage::Committed {
            exchange_id,
            elapsed_ms,
            mutation,
            ..
        } = store.save_settled_usage(&exchange.session_id, &address, &report)?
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

        deny_transcript_reads(store.connection());
        assert!(store.load_exchange(&exchange.id).is_err());
        assert!(matches!(
            store.save_settled_usage(&exchange.session_id, &address, &report)?,
            SettledUsage::Duplicate
        ));
        let late = TurnUsageReport::timing(UsageReportId::new("second")?, 56, 2);
        assert!(matches!(
            store.save_settled_usage(&exchange.session_id, &address, &late)?,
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
        let first = crate::storage::test::indexed_turn_address(&exchange, "1");
        start_usage_turn(&mut store, &mut exchange, &first, 30)?;
        {
            finish_indexed_usage_turn(&mut store, &mut exchange, &first, outcome, 35)?;
        }
        let target = crate::storage::test::indexed_turn_address(&exchange, "2");
        start_usage_turn(&mut store, &mut exchange, &target, 36)?;
        {
            finish_indexed_usage_turn(&mut store, &mut exchange, &target, outcome, 42)?;
        }
        close_usage_exchange(&mut store, &mut exchange)?;

        let prior_id = UsageReportId::new("prior")?;
        let prior = TurnUsageReport::timing(prior_id.clone(), 43, 7);
        let SettledUsage::Committed {
            elapsed_ms,
            mutation,
            ..
        } = store.save_settled_usage(&exchange.session_id, &first, &prior)?
        else {
            anyhow::bail!("prior usage was not committed");
        };
        assert!(exchange.project_usage(*mutation, elapsed_ms));
        let late = TurnUsageReport::timing(UsageReportId::new("late")?, 51, 2);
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
            store.save_settled_usage(&exchange.session_id, &first, &amendment)?,
            SettledUsage::Committed { .. }
        ));
        let SettledUsage::Committed {
            elapsed_ms,
            mutation,
            ..
        } = store.save_settled_usage(&exchange.session_id, &target, &late)?
        else {
            anyhow::bail!("late usage did not commit after the earlier turn correction");
        };
        assert!(!exchange.project_usage(*mutation, elapsed_ms));
        let mut exchange = store.load_exchange(&exchange.id)?.context("usage owner")?;
        assert_eq!(exchange.usage().output, Some(17));

        // The addressed correction needs owned accounting facts only.
        deny_transcript_reads(store.connection());
        assert!(store.load_exchange(&exchange.id).is_err());
        let next = TurnUsageReport::timing(UsageReportId::new("next")?, 54, 3);
        let SettledUsage::Committed {
            elapsed_ms,
            mutation,
            ..
        } = store.save_settled_usage(&exchange.session_id, &target, &next)?
        else {
            anyhow::bail!("addressed correction was not committed");
        };
        assert!(exchange.project_usage(*mutation, elapsed_ms));
        let stored: String = store.connection().query_row(
            "SELECT usage_reports_json FROM turn WHERE id = ?1 AND exchange_id = ?2",
            params![target.scope.turn_id.as_str(), exchange.id],
            |row| row.get(0),
        )?;
        let reports: std::collections::BTreeMap<usize, String> = serde_json::from_str(&stored)?;
        assert!(reports.values().any(|report| {
            serde_json::from_str::<TurnUsageReport>(report).is_ok_and(|report| report == next)
        }));
        assert!(matches!(
            store.save_settled_usage(&exchange.session_id, &target, &next,)?,
            SettledUsage::Duplicate
        ));
        Ok(())
    }

    #[test]
    fn usage_commits_by_address_and_reopens_without_rewriting_history() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let mut exchange = usage_exchange(&mut store, "usage")?;
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
        start_usage_turn(&mut store, &mut exchange, &address, 30)?;
        {
            let reports: i64 = store.connection().query_row(
                "SELECT count(*) FROM turn WHERE exchange_id = ?1 AND usage_reports_json <> '{}'",
                [&exchange.id],
                |row| row.get(0),
            )?;
            assert_eq!(
                reports, 0,
                "turn admission should not create accounting evidence"
            );
        }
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
        let error = store
            .save_usage_report(&exchange, &amendment, exchange.metrics.observed_elapsed_ms)
            .unwrap_err();
        let missing_predecessor = { "durable predecessor" };
        assert!(error.to_string().contains(missing_predecessor), "{error:#}");
        store.save_usage_report(&exchange, &first, exchange.metrics.observed_elapsed_ms)?;
        store.save_usage_report(&exchange, &amendment, exchange.metrics.observed_elapsed_ms)?;
        let error = store
            .save_usage_report(&exchange, &first, exchange.metrics.observed_elapsed_ms)
            .unwrap_err();
        let conflicting_predecessor = { "durable predecessor" };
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
        let baseline = serde_json::to_value(exchange.metrics.following_usage_baseline())?;
        let read_baseline = || -> Result<_> {
            let (id, following) = reopened
                .following_session_metrics(&exchange.session_id)?
                .context("usage predecessor")?;
            assert_eq!(id, exchange.id);
            Ok(serde_json::to_value(following)?)
        };
        assert_eq!(read_baseline()?, baseline);
        deny_transcript_reads(reopened.connection());
        assert!(reopened.load_exchange(&exchange.id).is_err());
        assert_eq!(read_baseline()?, baseline);
        Ok(())
    }
}
