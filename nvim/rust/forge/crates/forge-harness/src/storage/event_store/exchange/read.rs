use crate::error::Result;
use crate::storage::{RetainedRead, SqliteStore};
use forge_exchange::{Exchange, ExchangeNode, ReadEvidence};
use forge_harness_storage::exchange::read;
use forge_provider_api::TurnAddress;

impl SqliteStore {
    /// Read the opening text of one evicted exchange owned by this session.
    pub(crate) fn exchange_opening_prompt(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<Option<String>> {
        self.read_snapshot(|| {
            Ok(super::read_opening(&self.connection, exchange_id)?
                .filter(|opening| opening.session_id == session_id)
                .map(|opening| opening.prompt))
        })
    }

    /// Inspect the latest committed read of each source kind and path in a session's visible history.
    ///
    /// Use a caller-owned read snapshot to keep lineage, openings, and reads consistent.
    pub(crate) fn context_reads(
        &self,
        session_id: &str,
    ) -> Result<Vec<crate::session::ContextRead>> {
        read::context_reads(&self.connection, session_id).map_err(crate::HarnessError::from)
    }

    /// Append late reads to their addressed turn even after it leaves the current timeline.
    pub(in crate::storage) fn save_event_retained_read_rows(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        evidence: ReadEvidence<'_>,
        settled_only: bool,
        now_ms: i64,
    ) -> Result<RetainedRead> {
        read::save_event_retained_read_rows(
            &mut self.connection,
            session_id,
            address,
            evidence,
            settled_only,
            now_ms,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Retain addressed read rows and elapsed time in their original source order.
    pub(in crate::storage) fn save_event_read_rows<'source>(
        &mut self,
        exchange: &Exchange,
        address: &TurnAddress,
        occurred_at_ms: i64,
        rows: impl Iterator<Item = &'source ExchangeNode>,
    ) -> Result<bool> {
        read::save_event_read_rows(
            &mut self.connection,
            exchange,
            address,
            occurred_at_ms,
            rows,
        )
        .map_err(crate::HarnessError::from)
    }
}
