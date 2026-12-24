use crate::error::{Result, ensure};
use crate::{
    history::{RetainedCompaction, HistoryStore},
    session::provider::ThreadIdentity,
    session::timeline::SessionEventRecord,
    session::{Exchange, ExchangeState, HistoryDisposition},
};
pub(super) use compaction::Scope;
use forge_history::compaction;
use forge_provider_api::{Compaction, TurnAddress};

impl HistoryStore {
    /// Identify the status root with the same precedence as session observation.
    pub(crate) fn compaction_status_root(
        &self,
        session_id: &str,
    ) -> Result<Option<(String, crate::session::ExchangeState)>> {
        let open = match self.existing_session_cache(session_id)? {
            Some(cache) => cache.open_exchange_ids()?,
            None => Vec::new(),
        };
        Ok(forge_history::compaction::status_root(
            &self.connection,
            session_id,
            &open,
        )?)
    }

    /// Open a newly admitted session compaction from its live record.
    pub(crate) fn open_session_compaction(
        &mut self,
        event: &SessionEventRecord,
        compaction: &Compaction,
    ) -> Result<i64> {
        compaction::open_session_compaction(
            &mut self.connection,
            event,
            compaction,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Commit progress from the session state's exact live owned compaction.
    pub(crate) fn save_compaction_progress(
        &mut self,
        session_id: &str,
        exchange_id: Option<&str>,
        previous: &Compaction,
        compaction: &Compaction,
        updated_at_ms: i64,
    ) -> Result<Compaction> {
        compaction::save_compaction_progress(
            &mut self.connection,
            session_id,
            exchange_id,
            previous,
            compaction,
            updated_at_ms,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Save the compaction at its original exchange and timeline position.
    pub(crate) fn retain_active_exchange_compaction(
        &mut self,
        session_id: &str,
        exchange: &Exchange,
        compaction: &Compaction,
        now: i64,
        address: Option<&TurnAddress>,
    ) -> Result<RetainedCompaction> {
        ensure!(
            exchange.session_id == session_id,
            "compaction belongs to another session"
        );
        if let Some(failure) = self.history_write_failure(session_id) {
            return Err(failure.into());
        }
        ensure!(
            exchange.agent_id == forge_thread_identity::primary_agent_id(&exchange.session_id)
                && compaction.thread_id
                    == ThreadIdentity::root(&exchange.session_id).thread_id().as_str()
                && matches!(
                    exchange.state(),
                    ExchangeState::Running | ExchangeState::Finalizing
                )
                && exchange.disposition() == HistoryDisposition::Current,
            "compaction belongs to another session or thread"
        );
        compaction::retain_indexed_active_compaction(
            &mut self.connection,
            exchange,
            compaction,
            now,
            address,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Retain a first late observation under the exact admitted native turn.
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
        compaction::admit_indexed_late_exchange_compaction(
            &mut self.connection,
            session_id,
            address,
            compaction,
            now_ms,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Amend the addressed compaction without modifying its closed exchange.
    pub(crate) fn update_exchange_compaction(
        &mut self,
        session_id: &str,
        exchange_id: &str,
        compaction: &Compaction,
        now_ms: i64,
    ) -> Result<Option<RetainedCompaction>> {
        if let Some(failure) = self.history_write_failure(session_id) {
            return Err(failure.into());
        }
        compaction::observe_indexed_retained_exchange_compaction(
            &mut self.connection,
            session_id,
            exchange_id,
            compaction,
            now_ms,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Open a host-owned restart attempt under the waiting exchange.
    pub(crate) fn open_indexed_restart_compaction(
        &mut self,
        exchange: &Exchange,
        compaction: &Compaction,
        now: i64,
    ) -> Result<()> {
        compaction::open_indexed_restart_compaction(
            &mut self.connection,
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
            session,
            thread,
            now,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Load the original exchange by the native operation identity.
    pub(crate) fn compaction_exchange_id(
        &self,
        session_id: &str,
        thread_id: &str,
        operation_id: &str,
    ) -> Result<Option<String>> {
        compaction::compaction_exchange_id(
            &self.connection,
            session_id,
            thread_id,
            operation_id,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Save a standalone compaction under its original session timeline identity.
    pub(super) fn save_session_compaction(
        &mut self,
        event: &SessionEventRecord,
        compaction: &Compaction,
    ) -> Result<()> {
        compaction::save_event_session_compaction(&mut self.connection, event, compaction)
            .map_err(crate::HarnessError::from)
    }

    /// Resolve a standalone compaction by provider identity without opening its summary.
    pub(crate) fn load_session_compaction(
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
    pub(crate) fn newest_session_compaction(
        &self,
        session_id: &str,
    ) -> Result<Option<i64>> {
        compaction::event_newest_session_compaction(&self.connection, session_id)
            .map_err(crate::HarnessError::from)
    }

    /// Read a standalone compaction by its saved timeline identity.
    pub(super) fn load_session_compaction_item(
        &self,
        session_id: &str,
        item_id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        compaction::read_event_session_compaction_item(&self.connection, session_id, item_id)
            .map_err(crate::HarnessError::from)
    }
}

#[cfg(test)]
mod tests;
