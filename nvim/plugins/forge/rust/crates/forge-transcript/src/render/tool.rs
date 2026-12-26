//! Render tool calls in a group and append new calls to an open transcript.

use std::collections::HashMap;

use forge_buffer::block::BufferBlock;
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::node::{NodeKind, NodeLifecycle};
use forge_buffer::width::WidthProfile;
use forge_exchange::turn::{ToolAddress, ToolInstant, ToolState};
use forge_exchange::{Exchange, ThoughtCall, ThoughtGroup};

use crate::blocks::{self, ToolHeading};
use crate::error::{Context, Result};
use crate::heading::heading_width;
use crate::identity::{DisplayId, DisplayRegistry};
use crate::inline::{lifecycle, placeholder};
use crate::rows::{block_end, entry::block_layout, fold_heading};
use crate::tool_group::ToolGroupSummary;
use crate::tool_outcome;

use super::{EntryRenderer, ToolOutputView, TranscriptAction};

/// Rendered call and the output retained for fold expansion.
pub(crate) struct RenderedToolAppend {
    pub(crate) block: Vec<BufferBlock>,
    pub(crate) action: HashMap<TargetId, TranscriptAction>,
    pub(crate) call: DisplayId,
    pub(crate) output: ToolOutputView,
}

/// Render one admitted call in a retained Tools group.
#[allow(clippy::too_many_arguments)]
pub(crate) fn tool_append_blocks(
    exchange: &Exchange,
    call: &ThoughtCall<'_>,
    entry_id: &str,
    group: &str,
    previous: &BufferBlock,
    width: &WidthProfile,
    now_ms: i64,
    display: &mut DisplayRegistry,
) -> Result<RenderedToolAppend> {
    let call_id = display
        .for_entry(entry_id.to_owned())
        .tool(tool_address(call), None);
    let clock = exchange.tool_clock();
    let instant = clock.instant(now_ms);
    let output = retain_output(call_id, exchange, call, instant, group);
    let heading = ToolHeading::of(call.tool, instant, false)
        .with_live_clock(instant.wall_ms, clock.is_ticking());
    let block = append_collapsed(previous, width, call_id, heading)?;
    let action = HashMap::from([(
        TargetId(format!("{call_id}:tool")),
        TranscriptAction::Tool { call_id },
    )]);
    Ok(RenderedToolAppend {
        block,
        action,
        call: call_id,
        output,
    })
}

/// Place the new heading and placeholders immediately after the previous tool.
fn append_collapsed(
    previous: &BufferBlock,
    width: &WidthProfile,
    id: DisplayId,
    heading: ToolHeading<'_>,
) -> Result<Vec<BufferBlock>> {
    let before = previous
        .metadata
        .node
        .as_ref()
        .context("tool predecessor has no node")?;
    let identity = format!("{id}:tool");
    let mut heading = blocks::tool_header(
        heading_width(width, previous),
        BlockId(identity.clone()),
        TargetId(identity.clone()),
        heading,
    )?;
    let preview = placeholder(BlockId(format!("{id}:preview")));
    let hidden = placeholder(BlockId(format!("{id}:hidden")));
    let node = fold_heading(
        &mut heading,
        &identity,
        true,
        NodeKind::Tool,
        Some(block_end(&hidden)),
    );
    node.lifecycle = NodeLifecycle::Live;
    node.resolve(None);
    let mut blocks = vec![heading, preview, hidden];
    crate::nodes::link(&mut blocks);
    let node = blocks[0]
        .metadata
        .node
        .as_mut()
        .expect("tool heading has a node");
    node.parent.clone_from(&before.parent);
    node.order = before.order + 1;
    let offset = previous
        .metadata
        .layout
        .as_ref()
        .map_or(0, |layout| layout.indent.saturating_sub(2));
    for block in &mut blocks {
        block_layout(block).indent += offset;
        block
            .metadata
            .transcript_exchange
            .clone_from(&previous.metadata.transcript_exchange);
        blocks::resolve_marker(block)?;
    }
    Ok(blocks)
}

/// Render the group's summary, visible calls and nested folds in source order.
pub(super) fn render_group(
    timeline: &mut EntryRenderer<'_>,
    group: &ThoughtGroup<'_>,
    exchange: &Exchange,
) -> Result<()> {
    let Some(first) = group.call.first() else {
        return Ok(());
    };
    let start = timeline.blocks.len();
    let settled = !group.live;
    if group.live
        && let Some(heading) = timeline.exchange_headings.get_mut(exchange.id.as_str())
    {
        heading.clock_sensitive_fold = true;
    }
    let lifecycle = if settled {
        NodeLifecycle::Settled
    } else {
        NodeLifecycle::Live
    };
    let group_id = format!("{}:tools", first.id);
    let summary = ToolGroupSummary::new(group);
    let clock = exchange.tool_clock();
    let ticking = clock.is_ticking();
    let instant = clock.instant(timeline.now_ms);
    let (group_label, group_clock) = summary.label_and_clock(instant, ticking);
    timeline.literal(&group_id, &group_label, None)?;
    if group_clock.is_some()
        && let Some(block) = timeline.blocks.last_mut()
    {
        crate::tool_group::attach_group_clock(block, group_clock);
    }
    for call in &group.call {
        let tool_start = timeline.blocks.len();
        let (call_id, more) =
            render_call(timeline, call, None, &group_id, exchange, instant, ticking)?;
        let node_id = format!("{call_id}:tool");
        let expansion = timeline.expansion.get(&node_id).copied();
        let node = timeline
            .blocks
            .fold(tool_start, &node_id, true, NodeKind::Tool);
        node.lifecycle = self::lifecycle(call.tool);
        if expansion == Some(true) {
            node.more = more;
        }
        node.resolve(expansion);
    }
    let expansion = timeline.expansion.get(&group_id).copied();
    let node = timeline
        .blocks
        .fold(start, &group_id, true, NodeKind::ToolGroup);
    node.lifecycle = lifecycle;
    node.resolve(expansion);
    timeline.tool_groups.insert(group_id, summary);
    Ok(())
}

/// Retain output on every call and materialize it only for an open fold.
pub(super) fn render_call(
    timeline: &mut EntryRenderer<'_>,
    call: &ThoughtCall<'_>,
    scope: Option<&str>,
    group: &str,
    exchange: &Exchange,
    instant: ToolInstant,
    ticking: bool,
) -> Result<(DisplayId, bool)> {
    let tool = call.tool;
    let call_id = timeline.display.tool(tool_address(call), scope);
    let output = retain_output(call_id, exchange, call, instant, group);
    let id = format!("{call_id}:tool");
    let target = TargetId(id.clone());
    let width = timeline.blocks.content_width();
    let choice = timeline.expansion.get(&id).copied();
    let expanded = !group.is_empty() && choice == Some(true);
    let heading =
        ToolHeading::of(tool, instant, expanded).with_live_clock(instant.wall_ms, ticking);
    let block = blocks::tool_header(width, BlockId(id), target, heading)?;
    timeline.push_tool_block(block, call_id);
    let more = timeline.push_tool_output(call_id, &output, expanded)?;
    timeline.tool.insert(call_id, output);
    Ok((call_id, more))
}

fn tool_address(call: &ThoughtCall<'_>) -> ToolAddress {
    ToolAddress {
        turn: call.turn.provider().clone(),
        item_id: forge_provider_api::ItemId::new(call.tool.id.clone())
            .expect("retained tool has a validated item identity"),
    }
}

/// Keep the call output and its final state available for fold expansion.
fn retain_output(
    id: DisplayId,
    exchange: &Exchange,
    call: &ThoughtCall<'_>,
    instant: ToolInstant,
    group: &str,
) -> ToolOutputView {
    let tool = call.tool;
    let outcome = tool_outcome::outcome_line(exchange, call);
    let denied = tool.state() == ToolState::Denied;
    let mut output = if denied {
        ToolOutputView::new(id, outcome.as_deref().unwrap_or("Permission denied"))
    } else {
        ToolOutputView::from_stream(id, tool.output.clone())
    };
    output.heading(tool, instant);
    output.conclude(outcome.filter(|_| !denied));
    output.group = group.to_owned();
    output
}
