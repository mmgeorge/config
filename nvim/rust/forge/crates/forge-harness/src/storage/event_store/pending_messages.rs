use crate::input::InputMessage;
use crate::error::Result;
pub(crate) use forge_harness_storage::pending_messages::*;

impl crate::storage::SqliteStore {
    /// Restore the confirmed view inputs in their original submission order.
    pub(crate) fn load_view_inputs(&self, session_id: &str) -> Result<Vec<InputMessage>> {
        load_view_inputs(&self.connection, session_id).map_err(crate::HarnessError::from)
    }
}
