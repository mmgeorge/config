use crate::error::{Result, ensure};

use crate::provider::ScopeOwner;
use forge_provider_api::{TurnAddress, TurnUsageReport};

use super::SqliteStore;

pub(crate) use forge_harness_storage::usage::{ReportedTokenAmount, SettledUsage, TokenAmount};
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
        self.save_event_settled_usage(session_id, address, report)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::error::Context;
    use crate::exchange::Exchange;
    use crate::session::SessionStore;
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

    fn start_usage_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
        at: i64,
    ) -> Result<()> {
        super::super::test::seed_event_turn_request(store, &address.scope, at)?;
        let start = crate::exchange::fixture::start(
            exchange,
            &address.scope.clone().into(),
            &ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(at)),
            },
        )?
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
                    table_name: "exchange_text" | "tool_call",
                    ..
                }
                | AuthAction::Read {
                    table_name: "exchange",
                    column_name: "opening_text",
                } => Authorization::Deny,
                _ => Authorization::Allow,
            }))
            .expect("install the transcript-read guard");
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
            crate::error::bail!("prior usage was not committed");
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
            crate::error::bail!("late usage did not commit after the earlier turn correction");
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
            crate::error::bail!("addressed correction was not committed");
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
}
