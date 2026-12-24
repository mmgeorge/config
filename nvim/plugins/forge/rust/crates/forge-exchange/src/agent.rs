//! Recorded child assignments, messages and results.

use forge_provider_api::agent::{AgentActiveState, AgentOutcome};
use serde::{Deserialize, Serialize};

/// Track a child agent's lifecycle through provider events.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", content = "value", rename_all = "snake_case")]
pub enum AgentState {
    /// No lifecycle summary accompanied the registered conversation metadata.
    #[serde(rename = "not_observed")]
    Unknown,
    /// Native evidence reports live work or a resumable wait.
    Active(AgentActiveState),
    /// Native evidence reports an end without certifying host-managed cleanup.
    Finished(AgentOutcome),
}

impl AgentState {
    /// Format the current lifecycle state.
    pub fn label(self) -> &'static str {
        match self {
            Self::Unknown => "observed",
            Self::Active(AgentActiveState::Starting) => "starting",
            Self::Active(AgentActiveState::Running) => "running",
            Self::Active(AgentActiveState::Waiting) => "waiting",
            Self::Finished(AgentOutcome::Completed) => "completed",
            Self::Finished(AgentOutcome::Failed(_)) => "failed",
            Self::Finished(AgentOutcome::Interrupted) => "cancelled",
            Self::Finished(AgentOutcome::Closed) => "closed",
            Self::Finished(AgentOutcome::Unknown) => "unknown",
        }
    }
}

/// Identify a child in history independently of its native connection.
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub struct ChildHistoryKey(pub String);

/// Summarize a child's identity, lifecycle and work.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct ChildSummary {
    pub key: String,
    /// Live native identity used to match interaction targets.
    #[serde(skip)]
    pub native_id: Option<forge_provider_api::AgentId>,
    pub name: String,
    /// Native profile reported for the child.
    #[serde(default)]
    pub profile: Option<String>,
    /// Profile lookup still in progress for a live child.
    #[serde(skip)]
    pub profile_pending: bool,
    pub model: Option<String>,
    pub state: AgentState,
    pub started: i64,
    pub finished: Option<i64>,
    pub totals: AgentTotals,
    /// Cumulative workspace additions and deletions when both are known.
    #[serde(default)]
    pub line_counts: Option<(u64, u64)>,
    #[serde(default)]
    pub has_plan_edits: bool,
}

/// Persisted display totals for the latest finished child exchange of each agent.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct AgentTotals {
    /// Number of child exchanges completed successfully.
    pub agent_completed_count: Option<u64>,
    /// Number of child exchanges that failed.
    pub agent_failed_count: Option<u64>,
    /// Number of child exchanges cancelled by a user or parent.
    pub agent_cancelled_count: Option<u64>,
    /// Number of child exchanges interrupted.
    pub agent_interrupted_count: Option<u64>,
    /// Wall-clock span from the earliest start to the latest finish.
    pub agent_elapsed_ms: Option<u64>,
    /// Total tool calls across the child exchanges.
    pub agent_tool_count: Option<u64>,
    /// Successful tool calls across the child exchanges.
    pub agent_tool_success_count: Option<u64>,
    /// Denied tool calls across the child exchanges.
    pub agent_tool_denial_count: Option<u64>,
    /// Combined occupied time of child tools.
    pub agent_tool_duration_ms: Option<u64>,
    /// Input tokens across the child exchanges.
    pub agent_token_input_count: Option<u64>,
    /// Cached input tokens across the child exchanges.
    pub agent_token_cached_input_count: Option<u64>,
    /// Output tokens across the child exchanges.
    pub agent_token_output_count: Option<u64>,
    /// Distinct workspace paths changed across the child exchanges.
    pub agent_file_changed_count: Option<u64>,
}

impl AgentTotals {
    /// Calculate display totals from the latest finished child exchanges selected by the caller.
    ///
    /// Empty input leaves all fields absent. A field remains absent when any selected exchange
    /// lacks that measurement or when summing it overflows.
    pub fn from_exchanges<'a>(exchanges: impl IntoIterator<Item = &'a crate::Exchange>) -> Self {
        Self::measure_exchanges(exchanges).0
    }

    /// Measure exchanges and retain their distinct reported paths for incremental attribution.
    pub fn measure_exchanges<'a>(
        exchanges: impl IntoIterator<Item = &'a crate::Exchange>,
    ) -> (Self, crate::change::ProviderChangeIndex) {
        Self::measure(exchanges, true)
    }

    /// Measure exchange lifecycle and usage without revisiting their reported file operations.
    pub fn measure_without_paths<'a>(
        exchanges: impl IntoIterator<Item = &'a crate::Exchange>,
    ) -> Self {
        Self::measure(exchanges, false).0
    }

    fn measure<'a>(
        exchanges: impl IntoIterator<Item = &'a crate::Exchange>,
        include_paths: bool,
    ) -> (Self, crate::change::ProviderChangeIndex) {
        let mut totals = Self::default();
        let mut any_exchange = false;
        let mut completed_count = 0_u64;
        let mut failed_count = 0_u64;
        let mut cancelled_count = 0_u64;
        let mut interrupted_count = 0_u64;
        let mut earliest_start = None::<i64>;
        let mut latest_finish = None::<i64>;
        let mut elapsed_complete = true;
        let mut tool_count = OptionSum::default();
        let mut tool_success_count = OptionSum::default();
        let mut tool_denial_count = OptionSum::default();
        let mut tool_duration_ms = OptionSum::default();
        let mut token_input_count = OptionSum::default();
        let mut token_cached_input_count = OptionSum::default();
        let mut token_output_count = OptionSum::default();
        let mut changes = crate::change::ProviderChangeIndex::default();

        for exchange in exchanges {
            any_exchange = true;
            match exchange.state() {
                crate::ExchangeState::Complete => completed_count += 1,
                crate::ExchangeState::Failed => failed_count += 1,
                crate::ExchangeState::Cancelled => cancelled_count += 1,
                crate::ExchangeState::Interrupted => interrupted_count += 1,
                crate::ExchangeState::Unknown
                | crate::ExchangeState::Queued
                | crate::ExchangeState::Running
                | crate::ExchangeState::Finalizing => {}
            }

            // Finishing pauses the clock, so use the first turn's durable start.
            if let Some(started_at_ms) = exchange
                .turn
                .first()
                .map(|turn| turn.started_at_ms())
                .or_else(|| exchange.execution_started_at_ms())
            {
                earliest_start = Some(
                    earliest_start.map_or(started_at_ms, |earliest| earliest.min(started_at_ms)),
                );
            } else {
                elapsed_complete = false;
            }
            if let Some(completed_at_ms) = exchange.completed_at_ms() {
                latest_finish = Some(
                    latest_finish.map_or(completed_at_ms, |latest| latest.max(completed_at_ms)),
                );
            } else {
                elapsed_complete = false;
            }

            tool_count.add(u64::try_from(exchange.tool_counter.total).ok());
            tool_success_count.add(u64::try_from(exchange.tool_counter.completed).ok());
            tool_denial_count.add(u64::try_from(exchange.tool_counter.denied).ok());
            let display_at_ms = exchange.completed_at_ms().unwrap_or(exchange.created_at_ms);
            let tool_duration = if exchange.tool_counter.total == 0 {
                Some(0)
            } else {
                exchange.tool_duration(display_at_ms)
            };
            tool_duration_ms.add(tool_duration);
            let usage = exchange.usage();
            token_input_count.add(usage.input);
            token_cached_input_count.add(usage.cached_input);
            token_output_count.add(usage.output);

            if include_paths {
                changes.record(exchange);
            }
        }

        if !any_exchange {
            return (totals, changes);
        }

        totals.agent_completed_count = Some(completed_count);
        totals.agent_failed_count = Some(failed_count);
        totals.agent_cancelled_count = Some(cancelled_count);
        totals.agent_interrupted_count = Some(interrupted_count);
        totals.agent_elapsed_ms = match (elapsed_complete, earliest_start, latest_finish) {
            (true, Some(start), Some(finish)) => {
                u64::try_from(finish.saturating_sub(start).max(0)).ok()
            }
            _ => None,
        };
        totals.agent_tool_count = tool_count.finish();
        totals.agent_tool_success_count = tool_success_count.finish();
        totals.agent_tool_denial_count = tool_denial_count.finish();
        totals.agent_tool_duration_ms = tool_duration_ms.finish();
        totals.agent_token_input_count = token_input_count.finish();
        totals.agent_token_cached_input_count = token_cached_input_count.finish();
        totals.agent_token_output_count = token_output_count.finish();
        if include_paths {
            totals.agent_file_changed_count = u64::try_from(
                crate::change::workspace_paths(changes.paths().iter().cloned()).count(),
            )
            .ok();
        }
        (totals, changes)
    }
}

struct OptionSum(Option<u64>);

impl Default for OptionSum {
    fn default() -> Self {
        Self(Some(0))
    }
}

impl OptionSum {
    fn add(&mut self, value: Option<u64>) {
        self.0 = self
            .0
            .zip(value)
            .and_then(|(total, value)| total.checked_add(value));
    }

    fn finish(self) -> Option<u64> {
        self.0
    }
}

/// Count each child once regardless of how many turns its provider published.
pub fn aggregate_child_summaries<'a>(
    mut children: impl Iterator<Item = &'a ChildSummary> + Clone,
) -> (AgentTotals, u64, u64, u64) {
    let (mut completed, mut failed, mut interrupted) = (0, 0, 0);
    let (mut running, mut closed, mut incomplete, mut unknown) = (0, 0, 0, 0);
    for child in children.clone() {
        match child.state {
            AgentState::Finished(AgentOutcome::Completed) => completed += 1,
            AgentState::Finished(AgentOutcome::Failed(_)) => failed += 1,
            AgentState::Finished(AgentOutcome::Interrupted) => interrupted += 1,
            AgentState::Finished(AgentOutcome::Closed) => closed += 1,
            AgentState::Finished(AgentOutcome::Unknown) => unknown += 1,
            AgentState::Active(_) => running += 1,
            AgentState::Unknown => incomplete += 1,
        }
    }
    let start = children.clone().map(|child| child.started).min();
    let end = children.clone().map(|child| child.finished).max().flatten();
    let sum = |field: fn(&AgentTotals) -> Option<u64>| {
        children.clone().try_fold(0_u64, |total, child| {
            total.checked_add(field(&child.totals)?)
        })
    };
    let totals = AgentTotals {
        agent_completed_count: Some(completed),
        agent_failed_count: Some(failed),
        agent_cancelled_count: Some(0),
        agent_interrupted_count: Some(interrupted),
        agent_elapsed_ms: start
            .zip(end)
            .filter(|_| running + incomplete == 0)
            .and_then(|(start, end)| u64::try_from(end.saturating_sub(start)).ok()),
        agent_tool_count: sum(|t| t.agent_tool_count),
        agent_tool_success_count: sum(|t| t.agent_tool_success_count),
        agent_tool_denial_count: sum(|t| t.agent_tool_denial_count),
        agent_tool_duration_ms: sum(|t| t.agent_tool_duration_ms),
        agent_token_input_count: sum(|t| t.agent_token_input_count),
        agent_token_cached_input_count: sum(|t| t.agent_token_cached_input_count),
        agent_token_output_count: sum(|t| t.agent_token_output_count),
        // Counts from different children can refer to the same path.
        agent_file_changed_count: match (children.next(), children.next()) {
            (Some(only), None) => only.totals.agent_file_changed_count,
            _ => None,
        },
    };
    (totals, running, closed, incomplete + unknown)
}

/// Trim a task label and strip the native root path prefix.
pub fn task_label(label: &str) -> &str {
    let label = label.trim();
    label.strip_prefix("/root/").unwrap_or(label)
}
