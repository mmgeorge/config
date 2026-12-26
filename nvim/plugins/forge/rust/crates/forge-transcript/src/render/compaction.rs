use forge_exchange::timeline::compaction::compaction_detail;

use super::{EntryRenderer, MarkdownRole};
use crate::{compaction, error::Result};

/// Draw the compaction's heading and any expandable measurements or summary.
pub(super) fn render(
    timeline: &mut EntryRenderer<'_>,
    id: &str,
    compaction: &forge_provider_api::Compaction,
    restarted: bool,
) -> Result<()> {
    let Some(heading) = compaction::heading(compaction, restarted) else {
        return Ok(());
    };
    timeline.literal(id, &heading, None)?;
    let detail = compaction_detail(compaction);
    let summary = compaction
        .result
        .summary_content
        .as_deref()
        .filter(|summary| !summary.trim().is_empty());
    if detail.is_none() && summary.is_none() {
        return Ok(());
    }
    let section = timeline.blocks.begin_section(2);
    if let Some(detail) = detail {
        timeline
            .blocks
            .markdown(&format!("{id}:metrics"), &detail, MarkdownRole::Detail)?;
    }
    if let Some(summary) = summary {
        timeline
            .blocks
            .markdown(&format!("{id}:summary"), summary, MarkdownRole::Detail)?;
    }
    timeline.blocks.finish_section(section, id, true);
    Ok(())
}
