use crate::error::Result;
use crate::storage::SqliteStore;
use forge_harness_storage::exchange::read;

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
}
