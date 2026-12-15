use crate::error::{Result, ensure};

use crate::exchange::Exchange;
use crate::provider::{Compaction, TurnAddress};
use crate::timeline::SessionEventRecord;

use super::SqliteStore;

pub(crate) use forge_harness_storage::compaction::{
    AutomaticCompactionSource, ExistingCompactionOwner, RetainedCompaction,
};

impl SqliteStore {
    /// Commit a compaction under the current live exchange and exact source predecessor.
    pub(crate) fn retain_active_exchange_compaction(
        &mut self,
        session_id: &str,
        exchange: &Exchange,
        compaction: &Compaction,
        now_ms: i64,
        address: Option<&TurnAddress>,
    ) -> Result<RetainedCompaction> {
        ensure!(
            exchange.session_id == session_id,
            "compaction belongs to another session"
        );
        if let Some(failure) = self.history_write_failure(session_id) {
            return Err(failure.into());
        }
        self.retain_indexed_active_compaction(exchange, compaction, now_ms, address)
    }

    /// Load the first admitted session compaction matching the provider operation.
    pub(crate) fn load_session_compaction(
        &self,
        session_id: &str,
        thread_id: &str,
        operation_id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        self.load_event_session_compaction(session_id, thread_id, operation_id)
    }

    /// Read the latest start of a session compaction that may have replaced native history.
    pub(crate) fn newest_session_compaction(&self, session_id: &str) -> Result<Option<i64>> {
        self.event_newest_session_compaction(session_id)
    }

    /// Append late compaction evidence under its admitted provider turn.
    pub(crate) fn admit_late_exchange_compaction(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        compaction: &Compaction,
        now_ms: i64,
    ) -> Result<Option<RetainedCompaction>> {
        if let Some(failure) = self.history_write_failure(session_id) {
            return Err(failure.into());
        }
        self.admit_indexed_late_exchange_compaction(session_id, address, compaction, now_ms)
    }

    /// Identify the status root with the same precedence as session observation.
    pub(crate) fn compaction_status_root(
        &self,
        session_id: &str,
    ) -> Result<Option<(String, crate::exchange::ExchangeState)>> {
        forge_harness_storage::compaction::status_root(&self.connection, session_id)
            .map_err(crate::HarnessError::from)
    }

    /// Resolve the original compaction owner from the source-node index.
    pub(crate) fn exchange_compaction_owner(
        &self,
        session_id: &str,
        thread_id: &str,
        compaction_id: &str,
        _preferred_exchange: Option<&str>,
    ) -> Result<Option<String>> {
        self.event_exchange_compaction_owner(session_id, thread_id, compaction_id)
    }

    /// Merge native observation evidence into the admitted compaction at its original position.
    pub(crate) fn observe_retained_exchange_compaction(
        &mut self,
        session_id: &str,
        exchange_id: &str,
        compaction: &Compaction,
        now_ms: i64,
    ) -> Result<Option<RetainedCompaction>> {
        if let Some(failure) = self.history_write_failure(session_id) {
            return Err(failure.into());
        }
        self.observe_indexed_retained_exchange_compaction(
            session_id,
            exchange_id,
            compaction,
            now_ms,
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::error::Context;
    use crate::exchange::TerminalCompactionPolicy;
    use crate::provider::CompactionState;
    use crate::session::SessionStore;
    use forge_exchange::CompactionPredecessor;

    fn indexed_compaction_turn(
        store: &mut SqliteStore,
        session_id: &str,
        exchange_id: &str,
        ordinal: u64,
        at: i64,
    ) -> Result<(Exchange, TurnAddress)> {
        use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

        let mut exchange = super::super::test::running_exchange(exchange_id);
        exchange.session_id = session_id.into();
        exchange.agent_id = forge_thread_identity::primary_agent_id(session_id);
        exchange.ordinal = ordinal;
        store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        let address = crate::storage::test::next_indexed_turn_address(store, &exchange)?;
        super::super::test::seed_event_turn_request(store, &address.scope, at - 1)?;
        let started = crate::exchange::fixture::start(
            &mut exchange,
            &address.scope.clone().into(),
            &ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(at)),
            },
        )?
        .context("missing native start")?;
        assert!(store.save_native_turn_start(&exchange, &started, &[])?);
        Ok((exchange, address))
    }

    fn close_indexed_compaction_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
        policy: TerminalCompactionPolicy,
    ) -> Result<()> {
        let result = forge_provider_api::TurnResult::new(
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            47,
            None,
            vec![],
            vec![],
            None,
        )?;
        let receipt = crate::provider::test_support::completed_turn(address.scope.clone(), result)?;
        let terminal = exchange
            .prepare_terminal_turn_with_compactions(address, &receipt, 47, policy)?
            .context("missing terminal evidence")?;
        store.save_terminal_turn(exchange, &terminal, &[])?;
        exchange.apply_terminal_turn(&terminal);
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, 48)?;
        store.save_event_exchange_close(exchange)
    }

    #[test]
    fn late_compaction_appends_to_its_admitted_turn_atomically() -> Result<()> {
        let root = tempfile::tempdir()?;
        let store = &mut SqliteStore::open(root.path())?;
        let session = "session";
        store.save_session(&super::super::test::session(session, "D:/work"))?;
        let (mut original, address) = indexed_compaction_turn(store, session, "original", 1, 40)?;
        let prior = Compaction {
            state: CompactionState::Completed,
            completed_at_ms: Some(46),
            ..running_compaction(&address, "prior", 45)
        };
        project_active_compaction(store, &mut original, &address, &prior, 46)?;
        let prior_node = original
            .source_node(0)
            .context("missing original compaction")?
            .id()
            .to_owned();
        close_indexed_compaction_turn(
            store,
            &mut original,
            &address,
            TerminalCompactionPolicy::UnconfirmThread { observed_at_ms: 47 },
        )?;
        let (current, current_address) = indexed_compaction_turn(store, session, "current", 2, 49)?;
        let late = Compaction {
            id: "late".into(),
            started_at_ms: None,
            completed_at_ms: None,
            ..prior
        };
        let mut unknown = address.clone();
        unknown.scope.turn_id = forge_provider_api::TurnId::new("99")?;
        unknown.turn_id.clone_from(&unknown.scope.turn_id);
        assert!(
            store
                .admit_late_exchange_compaction(&original.session_id, &unknown, &late, 54)?
                .is_none()
        );
        let mut wrong_native_turn = address.clone();
        wrong_native_turn.turn_id = forge_provider_api::TurnId::new("unrecognized")?;
        assert!(
            store
                .admit_late_exchange_compaction(session, &wrong_native_turn, &late, 50)?
                .is_none()
        );

        store.connection().execute_batch(
            "CREATE TEMP TRIGGER forbid_late_compaction_header_rewrite BEFORE UPDATE ON exchange
             BEGIN SELECT RAISE(ABORT,'late compaction rewrote its exchange header'); END;
             CREATE TEMP TRIGGER forbid_late_compaction_event BEFORE INSERT ON compaction
             WHEN NEW.provider_operation_id = 'late'
             BEGIN SELECT RAISE(ABORT,'late compaction append refused'); END;",
        )?;
        let error = store
            .admit_late_exchange_compaction(session, &address, &late, 50)
            .expect_err("the refused event must abort admission");
        assert!(
            crate::storage::distinct_cause_message(&error)
                .contains("late compaction append refused")
        );
        let restored = store
            .load_exchange(&original.id)?
            .context("missing original exchange")?;
        assert_eq!(restored.source_node_count(), 1);
        assert_eq!(
            restored.source_node(0).context("missing prior row")?.id(),
            prior_node
        );
        store
            .connection()
            .execute_batch("DROP TRIGGER forbid_late_compaction_event")?;

        let first = store
            .admit_late_exchange_compaction(session, &address, &late, 50)?
            .context("missing admitted late compaction")?;
        assert!(matches!(
            &first.predecessor,
            CompactionPredecessor::DetachedOpening
        ));
        let repeat = store
            .admit_late_exchange_compaction(session, &address, &late, 50)?
            .context("missing replayed late compaction")?;
        assert_eq!(repeat.node.id(), first.node.id());
        assert!(matches!(
            &repeat.predecessor,
            CompactionPredecessor::Existing(_)
        ));
        assert!(
            store
                .admit_late_exchange_compaction(session, &current_address, &late, 50)?
                .is_none()
        );
        let restored = store
            .load_exchange(&original.id)?
            .context("missing original exchange")?;
        assert_eq!(restored.state(), original.state());
        assert_eq!(restored.completed_at_ms(), original.completed_at_ms());
        assert_eq!(restored.source_node_count(), 2);
        assert_eq!(
            restored.source_node(0).context("missing prior row")?.id(),
            prior_node
        );
        assert_eq!(
            restored
                .compactions()
                .last()
                .context("missing late compaction")?
                .completed_at_ms,
            Some(50)
        );
        assert!(
            store
                .load_exchange(&current.id)?
                .context("missing current exchange")?
                .compactions()
                .next()
                .is_none()
        );
        Ok(())
    }

    #[test]
    fn recovery_unconfirms_exchange_owned_compaction() -> Result<()> {
        let root = tempfile::tempdir()?;
        let store = &mut SqliteStore::open(root.path())?;
        let session = "session";
        store.save_session(&super::super::test::session(session, "D:/work"))?;
        store.acquire_session_lease(session, "replacement")?;
        let (mut closed, closed_address) =
            indexed_compaction_turn(store, session, "closed", 1, 40)?;
        let background = running_compaction(&closed_address, "background", 45);
        project_active_compaction(store, &mut closed, &closed_address, &background, 45)?;
        close_indexed_compaction_turn(
            store,
            &mut closed,
            &closed_address,
            TerminalCompactionPolicy::Preserve,
        )?;

        let (mut exchange, address) = indexed_compaction_turn(store, session, "recovering", 2, 70)?;
        let compaction = Compaction {
            manual: true,
            ..running_compaction(&address, "running", 80)
        };
        project_active_compaction(store, &mut exchange, &address, &compaction, 80)?;
        let node_id = exchange
            .source_node(0)
            .context("missing active compaction")?
            .id()
            .to_owned();
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER forbid_compaction_recovery BEFORE UPDATE ON compaction
             WHEN OLD.state = 0 AND NEW.state = 3
             BEGIN SELECT RAISE(ABORT,'compaction recovery append refused'); END;",
        )?;
        let error = store
            .recover_event_work(session, 120)
            .expect_err("compaction write failure must abort recovery");
        assert!(
            crate::storage::distinct_cause_message(&error)
                .contains("compaction recovery append refused")
        );
        let previous = store
            .load_exchange(&exchange.id)?
            .context("missing unsettled exchange")?;
        assert_eq!(previous.turn[0].state(), crate::turn::TurnState::Running);
        assert_eq!(previous.compactions().next(), Some(&compaction));
        store
            .connection()
            .execute_batch("DROP TRIGGER forbid_compaction_recovery")?;

        store.recover_event_work(session, 120)?;
        store.recover_event_work(session, 140)?;
        let recovered = store
            .load_exchange(&exchange.id)?
            .context("missing recovered exchange")?;
        assert_eq!(
            recovered
                .source_node(0)
                .context("missing recovered compaction")?
                .id(),
            node_id
        );
        let retained = recovered
            .compactions()
            .next()
            .context("missing recovered compaction")?;
        assert_eq!(retained.state, CompactionState::Unconfirmed);
        assert_eq!(retained.completed_at_ms, Some(80));
        let mut revisions = store.connection().prepare(
            "SELECT turn_id, completed_at_ms FROM compaction WHERE exchange_id = ?1 AND state = 3",
        )?;
        let revisions = revisions
            .query_map([&exchange.id], |row| {
                Ok((
                    crate::storage::event_store::admission::read_id(row, 0)?,
                    row.get::<_, i64>(1)?,
                ))
            })?
            .collect::<rusqlite::Result<Vec<_>>>()?;
        assert_eq!(
            revisions,
            vec![(address.scope.turn_id.as_str().to_owned(), 80)]
        );
        let restored = store
            .load_exchange(&closed.id)?
            .context("missing previously closed exchange")?;
        assert_eq!(restored.state(), closed.state());
        assert_eq!(restored.compactions().next(), Some(&background));
        Ok(())
    }

    fn running_compaction(address: &TurnAddress, id: &str, at: i64) -> Compaction {
        Compaction {
            id: id.into(),
            thread_id: address.thread_id.as_str().into(),
            state: CompactionState::Running,
            manual: false,
            started_at_ms: Some(at),
            completed_at_ms: None,
            result: Default::default(),
        }
    }

    fn project_active_compaction(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
        compaction: &Compaction,
        at: i64,
    ) -> Result<()> {
        let edit = store.retain_active_exchange_compaction(
            &exchange.session_id,
            exchange,
            compaction,
            at,
            Some(address),
        )?;
        assert!(
            exchange
                .project_retained_compaction_edit(&edit.node, &edit.predecessor)?
                .is_some()
        );
        Ok(())
    }
}
