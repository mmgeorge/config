use super::turn::addressed_owner;
use crate::storage::SqliteStore;
#[cfg(test)]
use crate::storage::event_store::session::SessionProjection as _;
use anyhow::Result;
use forge_exchange::ThreadUsageBaseline;
pub(in crate::storage) use forge_harness_storage::usage::{
    SessionTokenSpend, SettledUsage, UsageTurn, commit_completion, commit_resident_usage,
    retain_baseline,
};
#[cfg(test)]
pub(in crate::storage) use forge_harness_storage::usage::{ledger, reports};
use forge_provider_api::{TurnAddress, TurnUsageReport};
#[cfg(test)]
use {
    crate::provider::ThreadOwner,
    forge_exchange::ExchangeMetrics,
    forge_harness_storage::{turn::TurnOwner, usage::commit_report},
    forge_provider_api::{InvocationScope, TurnId},
    rusqlite::Connection,
};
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
        add: impl FnMut(UsageTurn<'_>) -> Result<()>,
    ) -> Result<()> {
        self.read_snapshot(|| {
            forge_harness_storage::usage::usage_turns(&self.connection, root, include_model, add)
        })
    }
    /// Load the latest visible cumulative baseline once when an owner attaches or rewinds.
    pub(crate) fn following_session_metrics(
        &self,
        session_id: &str,
    ) -> Result<Option<(String, Vec<ThreadUsageBaseline>)>> {
        self.read_snapshot(|| {
            forge_harness_storage::usage::following_session_metrics(&self.connection, session_id)
        })
    }
    pub(in crate::storage) fn save_event_settled_usage(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        report: &TurnUsageReport,
    ) -> Result<SettledUsage> {
        let owner = addressed_owner(session_id, address)?;
        forge_harness_storage::usage::save_settled_usage(
            &mut self.connection,
            owner,
            address,
            report,
        )
    }
}
#[cfg(test)]
mod tests {
    use forge_provider_api::{UsageReportId, usage::TokenUsage};
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    use super::super::{fork, session};
    use super::*;
    use crate::storage::test::session as fixture_session;
    use anyhow::Context;

    #[test]
    fn a_provider_continuation_owns_a_fresh_usage_history() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let transaction = store.connection.transaction()?;
        let source =
            session::SessionRow::from_session(&fixture_session("source", "/workspace"), None);
        session::create(&transaction, &source)?;
        transaction.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind)
             VALUES (1, 'source', 3, 1, 3, 0);
             INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                               started_at_ms, finished_at_ms)
             VALUES (1, 1, 'codex', 2, 1, 2, 3);",
        )?;
        let mut child =
            session::SessionRow::from_session(&fixture_session("child", "/workspace"), None);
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
        connection.execute_batch(crate::storage::test::SCHEMA)?;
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
