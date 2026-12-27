//! Render committed compaction headings in the timeline and Thought fold.

use forge_buffer::identity::BlockId;
use forge_buffer::width::WidthProfile;
use forge_history::activity::{Activity, ActivityRow, Compaction};

use crate::{
    blocks, compaction, error::Result, render::RenderedEntry, saved::DocumentBodyPage,
    sections::PAGE_BYTES,
};

use super::super::rows as saved_rows;

/// Render the saved row for a standalone compaction.
pub fn compaction_row(width: &WidthProfile, row: &ActivityRow) -> Result<Option<RenderedEntry>> {
    let Activity::Compaction(compaction) = &row.activity else {
        unreachable!("standalone compaction rows use the compaction decoder");
    };
    let mut entry = render_compaction(width, None, row.id, compaction)?;
    if let Some(entry) = &mut entry {
        entry.order = Some(row.display_order());
    }
    Ok(entry)
}

/// Render a settled compaction at its saved standalone or Thought position.
pub(crate) fn render_compaction(
    width: &WidthProfile,
    exchange_id: Option<&str>,
    compaction_id: i64,
    compaction: &Compaction,
) -> Result<Option<RenderedEntry>> {
    let heading = compaction::heading_label(
        compaction.state,
        compaction.provider_explanation.as_deref(),
        compaction
            .context_tokens
            .map(|counts| (counts.before, counts.after)),
        compaction.started_at_ms.zip(compaction.completed_at_ms),
        compaction.turn_restarted,
    );
    render_compaction_heading(
        width,
        exchange_id,
        compaction_id,
        heading,
        compaction.detail.is_some() || compaction.summary.is_some(),
    )
}

pub(crate) fn render_committed_compaction(
    width: &WidthProfile,
    compaction_id: i64,
    compaction: &forge_provider_api::Compaction,
    has_body: bool,
) -> Result<Option<RenderedEntry>> {
    let heading = compaction::heading(compaction, false);
    render_compaction_heading(width, None, compaction_id, heading, has_body)
}

pub(crate) fn summary_page(detail: &[u8], summary: &[u8]) -> DocumentBodyPage {
    let separator: &[u8] = if detail.is_empty() || summary.is_empty() {
        b""
    } else {
        b"\n\n"
    };
    let total = detail.len() + separator.len() + summary.len();
    let bytes = [detail, separator, summary]
        .into_iter()
        .flatten()
        .copied()
        .take(PAGE_BYTES)
        .collect();
    DocumentBodyPage {
        bytes,
        next_offset: (total > PAGE_BYTES).then_some(PAGE_BYTES),
    }
}

fn render_compaction_heading(
    width: &WidthProfile,
    exchange_id: Option<&str>,
    compaction_id: i64,
    heading: Option<String>,
    has_body: bool,
) -> Result<Option<RenderedEntry>> {
    let Some(heading) = heading else {
        return Ok(None);
    };
    let id = BlockId(format!("compaction:{compaction_id}"));
    let mut block = blocks::literal(width, id.clone(), &heading, 0)?;
    block.metadata.transcript_exchange = exchange_id.map(str::to_owned);
    let mut entry = RenderedEntry::saved_block(block, width, false)?;
    if has_body {
        saved_rows::defer_summary(&mut entry.entry.block, &id.0)?;
        blocks::fold_marker(&mut entry.entry.block[0]);
        blocks::resolve_marker(&mut entry.entry.block[0])?;
    }
    Ok(Some(entry))
}
