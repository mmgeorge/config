use super::ExchangeOwner;
use crate::exchange::ExchangeNode;
use crate::plan::implementation_report::{ImplementationReport, ReportStore};
use anyhow::{Context, Result};
#[cfg(test)]
use forge_harness_storage::exchange::report::ImplementationReportHistory;
pub(in crate::storage) use forge_harness_storage::exchange::report::{read_saved, record, visible};
#[cfg(test)]
use rusqlite::Connection;

#[cfg(test)]
mod tests;

impl crate::storage::SqliteStore {
    /// Resolve a report through its owning session's visible notice, including in saved history.
    pub(crate) fn execution_report(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<ImplementationReport> {
        let (_, node) = visible(
            &self.connection,
            ExchangeOwner {
                session_id,
                exchange_id,
            },
        )?
        .context("execution report is unavailable in this session")?;
        let ExchangeNode::ImplementationReport { reference, .. } = node else {
            anyhow::bail!("wrong report notice");
        };
        ImplementationReport::load(&self.objects, &reference)
    }
}
