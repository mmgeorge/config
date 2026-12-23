use crate::error::Result;

use crate::session::ConversationSection;

use super::{MarkdownRole, TimelineRenderer};
use forge_transcript::compaction::{
    compaction_context_tokens, compaction_detail, compaction_heading_label,
};

/// Draw the compaction's heading and any expandable measurements or summary.
pub(super) fn render(
    timeline: &mut TimelineRenderer<'_>,
    id: &str,
    compaction: &crate::session::provider::Compaction,
    restarted: bool,
) -> Result<()> {
    let result = &compaction.result;
    let context_tokens = compaction_context_tokens(compaction);
    let Some(heading) = compaction_heading_label(
        compaction.state,
        result
            .provider_explanation
            .as_ref()
            .map(|explanation| explanation.as_str()),
        context_tokens,
        compaction.started_at_ms.zip(compaction.completed_at_ms),
        restarted,
    ) else {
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
    let section = timeline.begin_section(2);
    if let Some(detail) = detail {
        timeline.markdown(&format!("{id}:metrics"), &detail, MarkdownRole::Detail)?;
    }
    if let Some(summary) = summary {
        timeline.markdown(&format!("{id}:summary"), summary, MarkdownRole::Detail)?;
    }
    timeline.finish_section(section, id, true);
    Ok(())
}

/// Report whether a manual compaction stopped this exchange's turn, which then ran again.
///
/// `/compact` during a turn records the attempt inside the exchange it stopped; every turn that
/// started after the compaction began is the replay on the compacted context.
pub(super) fn compaction_restarted(
    exchange: ConversationSection<'_>,
    compaction: &crate::session::provider::Compaction,
) -> bool {
    compaction.manual
        && compaction.state == crate::session::provider::CompactionState::Completed
        && compaction.started_at_ms.is_some_and(|started_at_ms| {
            exchange
                .turns()
                .iter()
                .any(|turn| turn.started_at_ms() >= started_at_ms)
        })
}
