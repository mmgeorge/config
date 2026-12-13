//! Report diagnostic events to the owner without retaining live sessions or log files.

/// Deliver planning diagnostics without exposing a log writer to the model.
pub trait PlanTrace: Send + Sync {
    /// Check whether the owning session records diagnostic detail.
    fn is_enabled(&self) -> bool;
    /// Record a bounded diagnostic without authored source.
    fn record_ref(&self, session: &str, event: &str, payload: &serde_json::Value);
}
