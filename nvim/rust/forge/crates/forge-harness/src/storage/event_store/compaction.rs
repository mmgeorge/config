use crate::{
    exchange::{Exchange, ExchangeState, HistoryDisposition},
    provider::ThreadOwner,
    storage::{AutomaticCompactionSource, RetainedCompaction, SqliteStore},
    timeline::SessionEventRecord,
};
use anyhow::{Result, ensure};
pub(super) use compaction::{Scope, settle_running, unconfirm_detached_session};
use forge_harness_storage::compaction::{self, DisplayFacts};
use forge_provider_api::{Compaction, TurnAddress};

/// Compute the same display fields for resident and saved compactions.
pub(super) fn capture(compaction: &Compaction) -> DisplayFacts {
    DisplayFacts {
        context_tokens: forge_transcript::compaction::compaction_context_tokens(compaction),
        detail: forge_transcript::compaction::compaction_detail(compaction),
    }
}

impl SqliteStore {
    /// Open a newly admitted session compaction from its resident record.
    pub(crate) fn open_resident_session_compaction(
        &mut self,
        event: &SessionEventRecord,
        compaction: &Compaction,
    ) -> Result<i64> {
        compaction::open_resident_session_compaction(
            &mut self.connection,
            capture,
            event,
            compaction,
        )
    }

    /// Commit progress from the broker's exact resident owned compaction.
    pub(crate) fn update_resident_compaction(
        &mut self,
        session_id: &str,
        exchange_id: Option<&str>,
        previous: &Compaction,
        compaction: &Compaction,
        observed_at_ms: i64,
    ) -> Result<Compaction> {
        compaction::update_resident_compaction(
            &mut self.connection,
            capture,
            session_id,
            exchange_id,
            previous,
            compaction,
            observed_at_ms,
        )
    }

    /// Commit the resident transition under its original exchange and timeline position.
    pub(in crate::storage) fn retain_indexed_active_compaction(
        &mut self,
        exchange: &Exchange,
        compaction: &Compaction,
        now: i64,
        address: Option<&TurnAddress>,
    ) -> Result<RetainedCompaction> {
        ensure!(
            exchange.agent_id == forge_thread_identity::primary_agent_id(&exchange.session_id)
                && compaction.thread_id
                    == ThreadOwner::root(&exchange.session_id).thread_id().as_str()
                && matches!(
                    exchange.state(),
                    ExchangeState::Running | ExchangeState::Finalizing
                )
                && exchange.disposition() == HistoryDisposition::Current,
            "compaction belongs to another execution owner"
        );
        compaction::retain_indexed_active_compaction(
            &mut self.connection,
            capture,
            exchange,
            compaction,
            now,
            address,
        )
    }

    /// Retain a first late observation under the exact admitted native turn.
    pub(in crate::storage) fn admit_indexed_late_exchange_compaction(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        compaction: &Compaction,
        now_ms: i64,
    ) -> Result<Option<RetainedCompaction>> {
        compaction::admit_indexed_late_exchange_compaction(
            &mut self.connection,
            capture,
            session_id,
            address,
            compaction,
            now_ms,
        )
    }

    /// Amend the addressed compaction without modifying its closed exchange.
    pub(in crate::storage) fn observe_indexed_retained_exchange_compaction(
        &mut self,
        session_id: &str,
        exchange_id: &str,
        compaction: &Compaction,
        now_ms: i64,
    ) -> Result<Option<RetainedCompaction>> {
        compaction::observe_indexed_retained_exchange_compaction(
            &mut self.connection,
            capture,
            session_id,
            exchange_id,
            compaction,
            now_ms,
        )
    }

    /// Open a host-owned restart attempt under the parked exchange.
    pub(crate) fn open_indexed_restart_compaction(
        &mut self,
        exchange: &Exchange,
        compaction: &Compaction,
        now: i64,
    ) -> Result<()> {
        compaction::open_indexed_restart_compaction(
            &mut self.connection,
            capture,
            exchange,
            compaction,
            now,
        )
    }

    /// Read the addressed host-owned restart attempt.
    pub(crate) fn load_indexed_restart_compaction(
        &self,
        session: &str,
        exchange: &str,
        compaction: &Compaction,
    ) -> Result<Option<Compaction>> {
        compaction::load_indexed_restart_compaction(&self.connection, session, exchange, compaction)
    }

    /// Apply native evidence to the pinned owner of the restart attempt.
    pub(crate) fn merge_indexed_restart_compaction(
        &mut self,
        session: &str,
        exchange: &str,
        compaction: &Compaction,
        now: i64,
    ) -> Result<bool> {
        compaction::merge_indexed_restart_compaction(
            &mut self.connection,
            capture,
            session,
            exchange,
            compaction,
            now,
        )
    }

    /// Mark root-owned compactions unconfirmed when the owner's worker loses evidence.
    pub(crate) fn unconfirm_indexed_root_compactions(
        &mut self,
        session: &str,
        thread: &str,
        now: i64,
    ) -> Result<()> {
        compaction::unconfirm_indexed_root_compactions(
            &mut self.connection,
            capture,
            session,
            thread,
            now,
        )
    }

    /// Load the newest exchange's started local turn and any retained native compaction.
    pub(crate) fn indexed_automatic_compaction_source(
        &self,
        session_id: &str,
    ) -> Result<Option<AutomaticCompactionSource>> {
        compaction::indexed_automatic_compaction_source(&self.connection, session_id)
    }

    /// Load the original exchange by the native operation identity.
    pub(in crate::storage) fn event_exchange_compaction_owner(
        &self,
        session_id: &str,
        thread_id: &str,
        operation_id: &str,
    ) -> Result<Option<String>> {
        compaction::event_exchange_compaction_owner(
            &self.connection,
            session_id,
            thread_id,
            operation_id,
        )
    }

    /// Save a standalone compaction under its original session timeline identity.
    pub(in crate::storage) fn save_event_session_compaction(
        &mut self,
        event: &SessionEventRecord,
        compaction: &Compaction,
    ) -> Result<()> {
        compaction::save_event_session_compaction(&mut self.connection, capture, event, compaction)
    }

    /// Resolve a standalone compaction by provider identity without opening its summary.
    pub(in crate::storage) fn load_event_session_compaction(
        &self,
        session_id: &str,
        thread_id: &str,
        operation_id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        compaction::load_event_session_compaction(
            &self.connection,
            session_id,
            thread_id,
            operation_id,
        )
    }

    /// Read the newest standalone compaction that may have replaced native history.
    pub(in crate::storage) fn event_newest_session_compaction(
        &self,
        session_id: &str,
    ) -> Result<Option<i64>> {
        compaction::event_newest_session_compaction(&self.connection, session_id)
    }

    /// Read a standalone compaction by its saved timeline identity.
    pub(in crate::storage) fn read_event_session_compaction_item(
        &self,
        session_id: &str,
        item_id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        compaction::read_event_session_compaction_item(&self.connection, session_id, item_id)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        session::SessionStore,
        timeline::{SessionEventKind, TimelineOwner},
    };
    use anyhow::Context;
    use forge_harness_storage::content;
    use forge_provider_api::CompactionState;
    #[test]
    fn session_compaction_uses_one_stable_item_and_retains_its_summary() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let mut store = SqliteStore::open(directory.path())?;
        let session_id = "session";
        store.save_session(&crate::storage::test::session(session_id, "/workspace"))?;
        let thread = crate::provider::ThreadOwner::root(session_id).thread_id();
        let mut compaction = Compaction {
            id: "native-operation".into(),
            thread_id: thread.as_str().into(),
            state: CompactionState::Running,
            manual: true,
            started_at_ms: Some(4),
            completed_at_ms: None,
            result: Default::default(),
        };
        let mut event = SessionEventRecord {
            id: "retained-compaction".into(),
            session_id: session_id.into(),
            owner: TimelineOwner::session(session_id),
            created_at_ms: 4,
            detail: SessionEventKind::Compaction {
                compaction: Box::new(compaction.clone()),
            },
        };
        store.save_session_event(&event)?;
        assert_eq!(store.latest_session_compaction_start(session_id)?, Some(4));
        compaction.state = CompactionState::Completed;
        compaction.completed_at_ms = Some(7);
        compaction.result.summary_content = Some("compact summary".into());
        event.detail = SessionEventKind::Compaction {
            compaction: Box::new(compaction),
        };
        store.save_session_event(&event)?;
        store.save_session_event(&event)?;
        assert_eq!(store.latest_session_compaction_start(session_id)?, None);

        let found = store
            .load_session_compaction(session_id, thread.as_str(), "native-operation")?
            .context("missing session compaction")?;
        assert_eq!(found.id, event.id);
        assert_eq!(found.created_at_ms, 4);
        let by_item = store
            .load_session_event(session_id, &event.id)?
            .context("missing compaction item")?;
        assert!(
            matches!(by_item.detail, SessionEventKind::Compaction { compaction }
            if compaction.state == CompactionState::Completed && compaction.result.summary_content.is_none())
        );
        let stream_id: String = store.connection().query_row(
            "SELECT summary_stream_id FROM compaction WHERE session_id = ?1 AND provider_thread_id = ?2 AND provider_operation_id = ?3",
            [session_id, thread.as_str(), "native-operation"], |row| row.get(0),
        )?;
        assert_eq!(
            content::read_bytes(store.connection(), &stream_id, 0, 20)?.content,
            b"compact summary"
        );
        Ok(())
    }
}
