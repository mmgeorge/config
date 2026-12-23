use crate::error::{Result, ensure};
use crate::{
    history::{AutomaticCompactionSource, RetainedCompaction, SqliteStore},
    session::provider::ThreadOwner,
    session::updates::SessionEventRecord,
    session::{Exchange, ExchangeState, HistoryDisposition},
};
pub(super) use compaction::Scope;
#[cfg(test)]
pub(super) use compaction::settle_running;
use forge_history::compaction::{self, DisplayFacts};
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
        .map_err(crate::HarnessError::from)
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
        .map_err(crate::HarnessError::from)
    }

    /// Commit the resident transition under its original exchange and timeline position.
    pub(in crate::history) fn retain_indexed_active_compaction(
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
        .map_err(crate::HarnessError::from)
    }

    /// Retain a first late observation under the exact admitted native turn.
    pub(in crate::history) fn admit_indexed_late_exchange_compaction(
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
        .map_err(crate::HarnessError::from)
    }

    /// Amend the addressed compaction without modifying its closed exchange.
    pub(in crate::history) fn observe_indexed_retained_exchange_compaction(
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
        .map_err(crate::HarnessError::from)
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
        .map_err(crate::HarnessError::from)
    }

    /// Read the addressed host-owned restart attempt.
    pub(crate) fn load_indexed_restart_compaction(
        &self,
        session: &str,
        exchange: &str,
        compaction: &Compaction,
    ) -> Result<Option<Compaction>> {
        compaction::load_indexed_restart_compaction(&self.connection, session, exchange, compaction)
            .map_err(crate::HarnessError::from)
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
        .map_err(crate::HarnessError::from)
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
        .map_err(crate::HarnessError::from)
    }

    /// Load the newest exchange's started local turn and any retained native compaction.
    pub(crate) fn indexed_automatic_compaction_source(
        &self,
        session_id: &str,
    ) -> Result<Option<AutomaticCompactionSource>> {
        compaction::indexed_automatic_compaction_source(&self.connection, session_id)
            .map_err(crate::HarnessError::from)
    }

    /// Load the original exchange by the native operation identity.
    pub(in crate::history) fn event_exchange_compaction_owner(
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
        .map_err(crate::HarnessError::from)
    }

    /// Save a standalone compaction under its original session timeline identity.
    pub(in crate::history) fn save_event_session_compaction(
        &mut self,
        event: &SessionEventRecord,
        compaction: &Compaction,
    ) -> Result<()> {
        compaction::save_event_session_compaction(&mut self.connection, capture, event, compaction)
            .map_err(crate::HarnessError::from)
    }

    /// Resolve a standalone compaction by provider identity without opening its summary.
    pub(in crate::history) fn load_event_session_compaction(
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
        .map_err(crate::HarnessError::from)
    }

    /// Read the newest standalone compaction that may have replaced native history.
    pub(in crate::history) fn event_newest_session_compaction(
        &self,
        session_id: &str,
    ) -> Result<Option<i64>> {
        compaction::event_newest_session_compaction(&self.connection, session_id)
            .map_err(crate::HarnessError::from)
    }

    /// Read a standalone compaction by its saved timeline identity.
    pub(in crate::history) fn read_event_session_compaction_item(
        &self,
        session_id: &str,
        item_id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        compaction::read_event_session_compaction_item(&self.connection, session_id, item_id)
            .map_err(crate::HarnessError::from)
    }
}
