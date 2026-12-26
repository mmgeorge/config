use forge_buffer::block::BufferBlock;
use forge_buffer::document::BufferDocument;
use forge_buffer::identity::BlockId;
use forge_buffer::width::WidthProfile;

use crate::action::TranscriptAction;
use crate::agent::summary::{ChildSummary, heading, labels};
use crate::error::Result;
use crate::heading::HeadingDisplay;
use crate::rows::{finalize, refresh_activity_label};

use super::EntryRenderer;

/// Refresh an existing Agents summary fold in place when only summary text changed.
///
/// Returns `Ok(None)` when the fold does not exist yet or its child set changed so the caller can
/// fall back to rebuilding the entry once.
pub(crate) fn refresh_agent_summary_blocks(
    entry_id: &str,
    summaries: &[ChildSummary],
    document: &BufferDocument,
    width: &WidthProfile,
    heading_display: HeadingDisplay,
) -> Result<Option<Vec<BufferBlock>>> {
    if summaries.is_empty() {
        return Ok(None);
    }
    let identity = format!("{entry_id}:agents");
    let heading_id = BlockId(identity.clone());
    let Some(previous_heading) = document.block(&heading_id) else {
        return Ok(None);
    };
    let Some(heading_node) = previous_heading.metadata.node.as_ref() else {
        return Ok(None);
    };
    let Some(heading_fold) = previous_heading
        .metadata
        .fold
        .iter()
        .find(|fold| fold.id == heading_node.id)
    else {
        return Ok(None);
    };
    let Some(start) = document.block_index(&heading_id) else {
        return Ok(None);
    };
    let Some(end) = document.block_index(&heading_fold.end.block) else {
        return Ok(None);
    };
    let labels = labels(summaries, heading_display, width.into())?;
    if end != start + labels.len() {
        return Ok(None);
    }
    let children = document.blocks(document.revision(), start + 1..end + 1)?;
    let mut previous_rows = Vec::with_capacity(labels.len());
    for (block, row) in children.zip(&labels) {
        if block.id.0 != format!("{identity}:{}", row.suffix) {
            return Ok(None);
        }
        previous_rows.push(block);
    }
    let heading_text = heading(summaries, heading_display);
    let mut updates = Vec::new();
    let mut last_row_count = 0;
    let last_id = previous_rows.last().map(|block| &block.id);
    for (previous, row) in previous_rows.into_iter().zip(labels) {
        let mut block = refresh_activity_label(previous, &row.label, width)?;
        for target in &mut block.metadata.target {
            target.range.end.row = block.text.row_count();
        }
        finalize(&mut block, width)?;
        last_row_count = block.text.row_count();
        if block != *previous {
            updates.push(block);
        }
    }
    let mut heading = refresh_activity_label(previous_heading, &heading_text, width)?;
    for fold in &mut heading.metadata.fold {
        if fold.id == heading_node.id && Some(&fold.end.block) == last_id {
            fold.end.position.row = last_row_count;
        }
    }
    finalize(&mut heading, width)?;
    if heading != *previous_heading {
        // Apply the last child before its fold can reference newly wrapped rows.
        updates.push(heading);
    }
    Ok(Some(updates))
}

/// Summarize native children for this exchange with clickable child links.
pub(super) fn render(
    renderer: &mut EntryRenderer<'_>,
    exchange_id: &str,
    agent_summaries: &[ChildSummary],
) -> Result<()> {
    if agent_summaries.is_empty() {
        return Ok(());
    }
    let identity = format!("{exchange_id}:agents");
    let title = heading(agent_summaries, renderer.heading_display);
    renderer.literal(&identity, &title, None)?;
    let group = renderer.blocks.begin_section(2);
    let labels = labels(
        agent_summaries,
        renderer.heading_display,
        renderer.blocks.width(),
    )?;
    for row in labels {
        renderer.literal(
            &format!("{identity}:{}", row.suffix),
            &row.label,
            row.child_key.map(|key| TranscriptAction::AgentExchange {
                session_id: key.to_owned(),
                exchange_id: exchange_id.to_owned(),
            }),
        )?;
    }
    renderer.blocks.finish_section(group, &identity, true);
    Ok(())
}
