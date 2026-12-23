use super::ExchangeOwner;
use crate::error::{Context, Result};
use crate::session::ExchangeNode;
use crate::session::planning::implementation_report::{ImplementationReport, ReportStore};
pub(in crate::history) use forge_history::exchange::report::{read_saved, record, visible};

impl crate::history::SqliteStore {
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
            crate::error::bail!("wrong report notice");
        };
        ImplementationReport::load(&self.objects, &reference)
    }
}
