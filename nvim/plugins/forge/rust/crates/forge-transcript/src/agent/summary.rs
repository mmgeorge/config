//! Group native child results independently of the number of turns each child reported.

use super::{AgentResultRow, aligned_agent_results, summary_label};
use crate::action::TranscriptAction;
use crate::heading::HeadingDisplay;
use forge_buffer::identity::BlockId;
pub use forge_exchange::agent::ChildSummary;
use forge_exchange::agent::{AgentState, aggregate_child_summaries};
use forge_exchange::notice_text::{distinct_profile, metadata_label};

/// Format the child's spawn with known profile and model settings.
pub(crate) fn spawn_label(child: &ChildSummary) -> String {
    let metadata = metadata_label(distinct_profile(child), child.model.as_deref());
    let mut label = format!("Spawned {}", child.name);
    if !metadata.is_empty() {
        label.push_str(" · ");
        label.push_str(&metadata);
    }
    label
}

fn row(child: &ChildSummary, metadata: Option<String>, display: HeadingDisplay) -> AgentResultRow {
    let status = match child.state {
        AgentState::Unknown => "incomplete",
        state => state.label(),
    };
    AgentResultRow::new(
        &child.name,
        metadata,
        status,
        &child.totals,
        child.line_counts,
        display,
    )
}

/// One visible row in an expanded Agents fold.
pub(crate) struct SummaryRow<'child> {
    /// Stable portion of the block ID following the fold ID.
    suffix: String,
    /// Child inspection target, absent from group headings.
    child_key: Option<&'child str>,
    /// Rendered label.
    pub(crate) label: String,
}

impl SummaryRow<'_> {
    /// Identify the child or profile group for rendering and in-place refresh.
    pub(crate) fn block_id(&self, exchange_id: &str) -> BlockId {
        BlockId(format!("{exchange_id}:agents:{}", self.suffix))
    }

    /// Link individual children to their exchange while leaving group headings inert.
    pub(crate) fn action(&self, exchange_id: &str) -> Option<TranscriptAction> {
        self.child_key.map(|key| child_action(exchange_id, key))
    }
}

/// Address the same child transcript from a launch or its result.
pub(crate) fn child_action(exchange_id: &str, key: &str) -> TranscriptAction {
    TranscriptAction::AgentExchange {
        session_id: key.to_owned(),
        exchange_id: exchange_id.to_owned(),
    }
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

/// Count lifecycle outcomes once and measure overlapping children by wall time.
pub fn heading(children: &[ChildSummary], display: HeadingDisplay) -> String {
    let (totals, running, closed, incomplete) = aggregate_child_summaries(children.iter());
    summary_label(&totals, running, closed, incomplete, display)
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
                .then(|| metadata_label(distinct_profile(child), child.model.as_deref()))
                .filter(|label| !label.is_empty());
            row(child, metadata, display)
        })
        .collect::<Vec<_>>();
    let labels = aligned_agent_results(&results, width)?;
    for (child, label) in children.iter().zip(labels) {
        rows.push(SummaryRow {
            suffix: child.key.clone(),
            child_key: Some(&child.key),
            label: if grouped { format!("  {label}") } else { label },
        });
    }
    Ok(())
}
