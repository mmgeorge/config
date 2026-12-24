use forge_transcript::tool_outcome::{timeout_line, timeout_notice_for};

/// Retain the same diagnostic and notice text shown for the cached tool.
pub(in crate::history) fn retain(
    connection: &rusqlite::Connection,
    exchange: &forge_exchange::Exchange,
) -> crate::error::Result<()> {
    forge_history::tool::timeout::retain(connection, exchange, timeout_line, timeout_notice_for)
        .map_err(crate::HarnessError::from)
}
