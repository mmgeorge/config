use crate::error::Result;
use crate::history::HistoryStore;
use forge_history::performance::{ModelPerformance, model_performance};
impl HistoryStore {
    /// Compare the selected session and subagents with the last day, week, and 30 days.
    pub(crate) fn model_performance(
        &self,
        session_id: &str,
        now_ms: i64,
    ) -> Result<Vec<ModelPerformance>> {
        model_performance(&self.connection, session_id, now_ms).map_err(crate::HarnessError::from)
    }
}
