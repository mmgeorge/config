//! Group native child results independently of the number of turns each child reported.
use super::{ObservedAgent, ObservedAgentAvailability, ObservedAgentState};
use forge_exchange::agent::AgentTotals;
use forge_provider_api::agent::AgentOutcome;
use forge_transcript::agent::{AgentResultRow, summary_label};
use forge_transcript::heading::HeadingDisplay;
use serde::{Deserialize, Serialize};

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
    pub state: ObservedAgentState,
    pub started: i64,
    pub finished: Option<i64>,
    pub totals: AgentTotals,
    /// Cumulative workspace additions and deletions when both are known.
    #[serde(default)]
    pub line_counts: Option<(u64, u64)>,
    #[serde(default)]
    pub has_plan_edits: bool,
}

impl ChildSummary {
    pub fn observed(agent: &ObservedAgent) -> Self {
        let measurements = agent.summary_measurements();
        let state = match (agent.availability(), agent.state()) {
            (_, state @ ObservedAgentState::Finished(_)) => state,
            (ObservedAgentAvailability::Unavailable, _) => ObservedAgentState::NotObserved,
            (_, state) => state,
        };
        Self {
            key: agent.history_key(),
            native_id: Some(agent.key().agent_id().clone()),
            name: agent.task_label().to_owned(),
            profile: agent.description().definition.as_deref().map(str::to_owned),
            profile_pending: matches!(state, ObservedAgentState::Active(_))
                && agent.description().definition.is_pending(),
            model: measurements.model,
            state,
            started: agent.created_at_ms(),
            finished: matches!(state, ObservedAgentState::Finished(_))
                .then(|| agent.observation_boundary_ms()),
            totals: measurements.totals,
            line_counts: measurements.line_counts,
            has_plan_edits: measurements.has_plan_edits,
        }
    }

    /// Format the child's spawn with known profile and model settings.
    pub(crate) fn spawn_label(&self) -> String {
        let metadata = metadata_label(self.distinct_profile(), self.model.as_deref());
        let mut label = format!("Spawned {}", self.name);
        if !metadata.is_empty() {
            label.push_str(" · ");
            label.push_str(&metadata);
        }
        label
    }

    /// Format the child identity used in interaction notices.
    pub(crate) fn interaction_label(&self) -> String {
        metadata_label(Some(&self.name), self.distinct_profile())
    }

    /// Format an interaction notice with the child's resolved metadata.
    pub(crate) fn interaction_heading(&self) -> String {
        format!("Interacted with {}", self.interaction_label())
    }

    fn distinct_profile(&self) -> Option<&str> {
        self.profile.as_deref().filter(|profile| *profile != self.name)
    }

    fn row(&self, metadata: Option<String>, display: HeadingDisplay) -> AgentResultRow {
        let status = match self.state {
            ObservedAgentState::NotObserved => "incomplete",
            state => crate::buffer::projection::observed_state_label(state),
        };
        AgentResultRow::observed(
            &self.name,
            metadata,
            status,
            &self.totals,
            self.line_counts,
            display,
        )
    }
}

/// One visible row in an expanded Agents fold.
pub(crate) struct SummaryRow<'child> {
    /// Stable portion of the block ID following the fold ID.
    pub suffix: String,
    /// Child inspection target, absent from group headings.
    pub child_key: Option<&'child str>,
    /// Rendered label.
    pub label: String,
}

/// Build group headings and individually selectable child rows in group creation order.
pub(crate) fn labels<'child>(
    children: &'child [ChildSummary],
    display: HeadingDisplay,
    width: forge_buffer::width::LayoutWidth<'_>,
) -> crate::error::Result<Vec<SummaryRow<'child>>> {
    let mut groups: Vec<Vec<&ChildSummary>> = Vec::new();
    for child in children.iter().filter(|child| !child.profile_pending) {
        let existing = groups.iter_mut().find(|members| {
            let first = members[0];
            (child.profile.is_some() || child.model.is_some())
                && child.profile == first.profile
                && child.model == first.model
        });
        match existing {
            Some(group) => group.push(child),
            None => groups.push(vec![child]),
        }
    }
    let mut rows = Vec::with_capacity(children.len());
    for group in groups {
        append_group(&mut rows, &group, display, width)?;
    }
    Ok(rows)
}

fn append_group<'child>(
    rows: &mut Vec<SummaryRow<'child>>,
    children: &[&'child ChildSummary],
    display: HeadingDisplay,
    width: forge_buffer::width::LayoutWidth<'_>,
) -> crate::error::Result<()> {
    let first = children[0];
    let grouped = children.len() > 1;
    if grouped {
        rows.push(SummaryRow {
            suffix: format!("group:{}", first.key),
            child_key: None,
            label: metadata_label(first.profile.as_deref(), first.model.as_deref()),
        });
    }
    let results = children
        .iter()
        .map(|child| {
            let metadata = (!grouped)
                .then(|| metadata_label(child.distinct_profile(), child.model.as_deref()))
                .filter(|label| !label.is_empty());
            child.row(metadata, display)
        })
        .collect::<Vec<_>>();
    let labels = forge_transcript::agent::aligned_agent_results(&results, width)?;
    for (child, label) in children.iter().zip(labels) {
        rows.push(SummaryRow {
            suffix: child.key.clone(),
            child_key: Some(&child.key),
            label: if grouped { format!("  {label}") } else { label },
        });
    }
    Ok(())
}

/// Join the reported profile and model settings without empty separators.
pub(crate) fn metadata_label(profile: Option<&str>, model: Option<&str>) -> String {
    match (profile, model) {
        (Some(profile), Some(model)) => format!("{profile} · {model}"),
        (profile, model) => profile.or(model).unwrap_or_default().to_owned(),
    }
}

/// Count lifecycle outcomes once and measure overlapping children by wall time.
pub(crate) fn heading(children: &[ChildSummary], display: HeadingDisplay) -> String {
    let (totals, running, closed, incomplete) = aggregate(children);
    summary_label(&totals, running, closed, incomplete, display)
}

/// Count each child once regardless of how many turns its provider published.
pub(crate) fn aggregate(children: &[ChildSummary]) -> (AgentTotals, u64, u64, u64) {
    let (mut completed, mut failed, mut interrupted) = (0, 0, 0);
    let (mut running, mut closed, mut incomplete, mut unknown) = (0, 0, 0, 0);
    for child in children {
        match child.state {
            ObservedAgentState::Finished(AgentOutcome::Completed) => completed += 1,
            ObservedAgentState::Finished(AgentOutcome::Failed(_)) => failed += 1,
            ObservedAgentState::Finished(AgentOutcome::Interrupted) => interrupted += 1,
            ObservedAgentState::Finished(AgentOutcome::Closed) => closed += 1,
            ObservedAgentState::Finished(AgentOutcome::Unknown) => unknown += 1,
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
    (totals, running, closed, incomplete + unknown)
}
