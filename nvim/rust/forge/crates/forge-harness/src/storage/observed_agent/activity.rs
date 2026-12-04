use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};

use crate::exchange::{ExchangeMetrics, close_activity_interval};

/// Scalar occupancy coordinates for an observed turn and its indexed active tools.
#[derive(Deserialize, Serialize)]
pub(super) struct Activity {
    blocked_duration_ms: u64,
    blocked_started_ms: Option<u64>,
    timing_complete: bool,
    tool_duration_ms: u64,
    tool_started_ms: Option<u64>,
    active_tools: usize,
    blockers: usize,
}

impl Activity {
    pub(super) fn from_metrics(metrics: &ExchangeMetrics) -> Self {
        let (active_tools, blockers) = metrics.activity_counts();
        Self {
            blocked_duration_ms: metrics.blocked_duration_ms,
            blocked_started_ms: metrics.blocked_started_ms,
            timing_complete: metrics.timing_complete,
            tool_duration_ms: metrics.tool_duration_ms,
            tool_started_ms: metrics.tool_started_ms,
            active_tools,
            blockers,
        }
    }

    /// Apply one original tool's active interval without reading other tools or the usage ledger.
    pub(super) fn observe_tool(
        &mut self,
        prior: bool,
        active: bool,
        missing_start: bool,
        elapsed_ms: u64,
    ) -> Result<()> {
        if missing_start {
            self.timing_complete = false;
        }
        match (prior, active) {
            (false, true) => {
                self.active_tools = self
                    .active_tools
                    .checked_add(1)
                    .context("observed active tool count exhausted")?;
                self.blockers = self
                    .blockers
                    .checked_add(1)
                    .context("observed blocker count exhausted")?;
                if self.tool_started_ms.is_none() {
                    self.tool_started_ms = Some(elapsed_ms);
                }
                if self.blocked_started_ms.is_none() {
                    self.blocked_started_ms = Some(elapsed_ms);
                }
            }
            (true, false) => {
                self.active_tools = self
                    .active_tools
                    .checked_sub(1)
                    .context("observed active tool is absent")?;
                self.blockers = self
                    .blockers
                    .checked_sub(1)
                    .context("observed tool blocker is absent")?;
                if self.active_tools == 0 {
                    close_activity_interval(
                        &mut self.tool_started_ms,
                        &mut self.tool_duration_ms,
                        elapsed_ms,
                    );
                }
                if self.blockers == 0 {
                    close_activity_interval(
                        &mut self.blocked_started_ms,
                        &mut self.blocked_duration_ms,
                        elapsed_ms,
                    );
                }
            }
            _ => {}
        }
        Ok(())
    }

    pub(super) fn split_from_header(metrics: &mut Map<String, Value>) -> Result<()> {
        for key in [
            "observed_elapsed_ms",
            "blocked_duration_ms",
            "blocked_started_ms",
            "timing_complete",
            "tool_duration_ms",
            "tool_started_ms",
            "tool",
        ] {
            metrics.remove(key);
        }
        let blockers = metrics
            .get_mut("blocker")
            .and_then(Value::as_array_mut)
            .context("observed exchange has no blocker membership")?;
        blockers.retain(|id| id.as_str().is_none_or(|id| !id.starts_with("tool:")));
        Ok(())
    }

    pub(super) fn hydrate(
        self,
        metrics: &mut Map<String, Value>,
        elapsed_ms: u64,
        tools: Vec<Value>,
    ) -> Result<()> {
        let blockers = metrics
            .get_mut("blocker")
            .and_then(Value::as_array_mut)
            .context("observed exchange has no non-tool blockers")?;
        ensure!(
            self.active_tools == tools.len()
                && self.blockers == blockers.len().saturating_add(tools.len()),
            "observed occupancy counts changed"
        );
        blockers.extend(tools.iter().cloned());
        metrics.insert("tool".into(), Value::Array(tools));
        let timing = crate::codec::to_value(&self)?;
        let timing = timing
            .as_object()
            .context("observed timing record is not an object")?;
        for key in [
            "blocked_duration_ms",
            "blocked_started_ms",
            "timing_complete",
            "tool_duration_ms",
            "tool_started_ms",
        ] {
            metrics.insert(key.into(), timing[key].clone());
        }
        metrics.insert("observed_elapsed_ms".into(), elapsed_ms.into());
        Ok(())
    }
}
