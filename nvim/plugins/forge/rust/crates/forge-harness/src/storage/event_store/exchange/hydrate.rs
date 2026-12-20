//! Bind saved exchange reads to the owner's current history snapshot.
use crate::error::Result;
use crate::storage::SqliteStore;
use forge_exchange::Exchange;
use forge_harness_storage::exchange::hydrate;
pub(in crate::storage) use forge_harness_storage::exchange::hydrate::load;

impl SqliteStore {
    /// List this session's own saved exchanges in their recorded order.
    pub(in crate::storage) fn list_event_exchanges(&self, session: &str) -> Result<Vec<Exchange>> {
        self.read_snapshot(|| {
            hydrate::list(&self.connection, session, &self.data_root)
                .map_err(crate::HarnessError::from)
        })
    }

    /// Read one saved exchange and its display data in a consistent snapshot.
    pub(in crate::storage) fn load_event_exchange(&self, id: &str) -> Result<Option<Exchange>> {
        self.read_snapshot(|| {
            load(&self.connection, id, Some(&self.data_root), true)
                .map_err(crate::HarnessError::from)
        })
    }

    /// Read lifecycle and tool facts without opening message bodies.
    pub(in crate::storage) fn load_event_exchange_metadata(
        &self,
        id: &str,
    ) -> Result<Option<Exchange>> {
        self.read_snapshot(|| {
            load(&self.connection, id, Some(&self.data_root), false)
                .map_err(crate::HarnessError::from)
        })
    }

    /// Read a saved exchange and its message bodies.
    pub(crate) fn load_event_exchange_with_message_nodes(
        &self,
        id: &str,
    ) -> Result<Option<Exchange>> {
        self.read_snapshot(|| {
            load(&self.connection, id, Some(&self.data_root), true)
                .map_err(crate::HarnessError::from)
        })
    }

    /// Read the saved exchange opened by the requested input.
    pub(in crate::storage) fn load_event_input_exchange(
        &self,
        session: &str,
        input: &str,
    ) -> Result<Option<Exchange>> {
        self.read_snapshot(|| {
            hydrate::input_exchange(&self.connection, session, input, &self.data_root)
                .map_err(crate::HarnessError::from)
        })
    }
}
