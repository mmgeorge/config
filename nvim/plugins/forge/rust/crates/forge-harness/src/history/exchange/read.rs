//! Load exchanges from the current history snapshot.
use crate::error::Result;
use crate::history::HistoryStore;
use forge_exchange::Exchange;
use forge_history::exchange::{self, load, read};

impl HistoryStore {
    /// Test whether this session has a settled summary for the exact exchange.
    pub fn has_exchange_summary(&self, session_id: &str, exchange_id: &str) -> Result<bool> {
        forge_history::exchange_summary::has_exchange_summary(&self.connection, session_id, exchange_id)
            .map_err(crate::HarnessError::from)
    }

    /// Load interactions in their admitted user-action order.
    pub fn list_exchange(&self, session: &str) -> Result<Vec<Exchange>> {
        self.read_snapshot(|| {
            exchange::list(&self.connection, session, &self.data_root)
                .map_err(crate::HarnessError::from)
        })
    }

    /// Load one exchange with its retained tool output.
    pub fn load_exchange(&self, id: &str) -> Result<Option<Exchange>> {
        self.read_snapshot(|| {
            load(&self.connection, id, Some(&self.data_root), true)
                .map_err(crate::HarnessError::from)
        })
    }

    /// Read lifecycle and tool facts without opening message bodies.
    pub(crate) fn load_exchange_metadata(&self, id: &str) -> Result<Option<Exchange>> {
        self.read_snapshot(|| {
            load(&self.connection, id, Some(&self.data_root), false)
                .map_err(crate::HarnessError::from)
        })
    }

    /// Read the saved exchange opened by the requested input.
    pub(crate) fn load_input_exchange(
        &self,
        session: &str,
        input: &str,
    ) -> Result<Option<Exchange>> {
        self.read_snapshot(|| {
            exchange::input_exchange(&self.connection, session, input, &self.data_root)
                .map_err(crate::HarnessError::from)
        })
    }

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
    ) -> Result<Vec<forge_history::exchange::read::ContextRead>> {
        read::context_reads(&self.connection, session_id).map_err(crate::HarnessError::from)
    }
}
