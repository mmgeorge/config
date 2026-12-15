//! Select the Harness task and settings records used for provider forks.
use super::session::{SessionRow, SessionSettings};
use crate::error::Result;
use crate::task::Task;
pub(super) use forge_harness_storage::fork::{Boundary, admit, newest_compaction};
use rusqlite::Connection;

pub(super) fn advance_waiting(
    transaction: &Connection,
    child_id: &str,
    now_ms: i64,
    stops_at_compaction: bool,
) -> Result<SessionRow> {
    forge_harness_storage::fork::advance_waiting(transaction, child_id, now_ms, stops_at_compaction)
        .map_err(crate::HarnessError::from)
}

impl crate::storage::SqliteStore {
    /// Get the pinned ancestor thread and checkpoint without copying a live head.
    pub(crate) fn inherited_agent_checkpoint(
        &self,
        session_id: &str,
        stops_at_compaction: bool,
    ) -> Result<Option<(String, String)>> {
        self.read_snapshot(|| {
            forge_harness_storage::fork::inherited_agent_checkpoint::<Task, SessionSettings>(
                &self.connection,
                session_id,
                stops_at_compaction,
            )
            .map_err(crate::HarnessError::from)
        })
    }
}
