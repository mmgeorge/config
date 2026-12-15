use crate::buffer::tool_outcome::{timeout_line, timeout_notice_for};

/// Retain the same diagnostic and notice text shown for the resident tool.
pub(in crate::storage::event_store) fn retain(
    connection: &rusqlite::Connection,
    exchange: &forge_exchange::Exchange,
) -> crate::error::Result<()> {
    forge_harness_storage::tool::timeout::retain(
        connection,
        exchange,
        timeout_line,
        timeout_notice_for,
    )
    .map_err(crate::HarnessError::from)
}
