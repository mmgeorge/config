use crate::error::Result;
use crate::storage::SqliteStore;
use forge_harness_storage::performance::{ModelPerformance, model_performance};
impl SqliteStore {
    /// Compare the selected session and subagents with the last day, week, and 30 days.
    pub(crate) fn model_performance(
        &self,
        session_id: &str,
        now_ms: i64,
    ) -> Result<Vec<ModelPerformance>> {
        model_performance(&self.connection, session_id, now_ms).map_err(crate::HarnessError::from)
    }
}
