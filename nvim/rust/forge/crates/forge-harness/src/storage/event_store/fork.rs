//! Select the Harness task and settings records used for provider forks.
use super::session::SessionRow;
use crate::error::Result;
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
