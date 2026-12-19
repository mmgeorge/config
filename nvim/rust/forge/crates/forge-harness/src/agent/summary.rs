//! One row per native child, independently of the number of turns it reported.
use super::{ObservedAgent, ObservedAgentAvailability, ObservedAgentState};
use forge_exchange::agent::AgentTotals;
use forge_provider_api::agent::AgentOutcome;
use forge_transcript::agent::{AgentResultRow, summary_label};
use forge_transcript::heading::HeadingDisplay;
use serde::{Deserialize, Serialize};

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct ChildSummary {
    pub key: String,
    pub name: String,
    pub model: Option<String>,
    pub state: ObservedAgentState,
    pub started: i64,
    pub finished: Option<i64>,
    pub totals: AgentTotals,
    #[serde(default)]
    pub has_plan_edits: bool,
}

impl ChildSummary {
    pub fn observed(agent: &ObservedAgent) -> Self {
        let (totals, has_plan_edits, model) = agent.summary_measurements();
        let state = match (agent.availability(), agent.state()) {
            (_, state @ ObservedAgentState::Finished(_)) => state,
            (ObservedAgentAvailability::Unavailable, _) => ObservedAgentState::NotObserved,
            (_, state) => state,
        };
        Self {
            key: agent.history_key(),
            name: agent.label().to_owned(),
            model,
            state,
            started: agent.created_at_ms(),
            finished: matches!(state, ObservedAgentState::Finished(_))
                .then(|| agent.observation_boundary_ms()),
            totals,
            has_plan_edits,
        }
    }

    pub fn row(&self, number: usize, display: HeadingDisplay) -> AgentResultRow {
        let status = match self.state {
            ObservedAgentState::NotObserved => "incomplete",
            state => crate::buffer::projection::observed_state_label(state),
        };
        AgentResultRow::observed(
            number,
            &self.name,
            self.model.clone(),
            status,
            &self.totals,
            display,
        )
    }
}

pub(crate) fn labels(
    children: &[ChildSummary],
    display: HeadingDisplay,
    width: forge_buffer::width::LayoutWidth<'_>,
) -> crate::error::Result<Vec<String>> {
    let rows = children
        .iter()
        .enumerate()
        .map(|(index, child)| child.row(index + 1, display))
        .collect::<Vec<_>>();
    Ok(forge_transcript::agent::aligned_agent_results(
        &rows, width,
    )?)
}

/// Count lifecycle outcomes once and measure overlapping children by wall time.
pub(crate) fn heading(children: &[ChildSummary], display: HeadingDisplay) -> String {
    let (totals, running, closed, incomplete) = aggregate(children);
    summary_label(&totals, running, closed, incomplete, display)
}

/// Count each child once regardless of how many turns its provider published.
pub(crate) fn aggregate(children: &[ChildSummary]) -> (AgentTotals, u64, u64, u64) {
    let (mut completed, mut failed, mut interrupted) = (0, 0, 0);
    let (mut running, mut closed, mut incomplete) = (0, 0, 0);
    for child in children {
        match child.state {
            ObservedAgentState::Finished(AgentOutcome::Completed) => completed += 1,
            ObservedAgentState::Finished(AgentOutcome::Failed(_)) => failed += 1,
            ObservedAgentState::Finished(AgentOutcome::Interrupted) => interrupted += 1,
            ObservedAgentState::Finished(AgentOutcome::Closed) => closed += 1,
            ObservedAgentState::Active(_) => running += 1,
            ObservedAgentState::NotObserved => incomplete += 1,
        }
    }
    let start = children.iter().map(|child| child.started).min();
    let end = children.iter().map(|child| child.finished).max().flatten();
    let sum = |field: fn(&AgentTotals) -> Option<u64>| {
        children.iter().try_fold(0_u64, |total, child| {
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
        agent_file_changed_count: match children {
            [only] => only.totals.agent_file_changed_count,
            _ => None,
        },
    };
    (totals, running, closed, incomplete)
}
