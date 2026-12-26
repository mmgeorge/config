//! Update retained tool rows and output within their owning exchange.
use std::collections::HashMap;

use forge_buffer::block::BufferBlock;
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::width::WidthProfile;
use forge_exchange::Exchange;

use super::TimelineView;
use crate::action::TranscriptAction;
use crate::entry::EntryState;
use crate::entry_document::TranscriptChange;
use crate::error::{Context, Result};
use crate::heading::HeadingDisplay;
use crate::identity::DisplayId;
use crate::nodes::NodeMap;
use crate::render::tool::RenderedToolAppend;
use crate::{InlineOutputChange, Transcript};

/// Refresh a displayed call or append one to its visible group.
/// Report false when the caller must render the whole entry.
pub(super) fn refresh_tool(
    open: &mut Transcript,
    timeline: &TimelineView<'_>,
    exchange: &Exchange,
    call: &forge_exchange::turn::ToolAddress,
    width: &WidthProfile,
    changed: &mut Vec<TranscriptChange>,
) -> Result<bool> {
    let now_ms = timeline.now_ms;
    let heading_display = timeline.heading_display;
    if let Some(blocks) =
        refresh_tool_lifecycle(open, exchange, call, width, now_ms, heading_display)?
    {
        changed.extend(blocks.map(|block| TranscriptChange::Block {
            block: Box::new(block),
        }));
        return Ok(true);
    }
    if let Some(changes) =
        append_visible_tool(open, exchange, call, width, now_ms, heading_display)?
    {
        changed.extend(changes);
        return Ok(true);
    }
    Ok(false)
}

/// Replace retained output and refresh an expanded tool body.
pub(super) fn replace_tool_output(
    open: &mut Transcript,
    entry_id: &str,
    call: &forge_exchange::turn::ToolAddress,
    output: &forge_exchange::turn::ToolOutputText,
    now_ms: i64,
) -> Result<()> {
    let Some(call_id) = open.display.tool(entry_id, call) else {
        return Ok(());
    };
    let Some(source) = open.sections.nodes.tool.get_mut(&call_id) else {
        return Ok(());
    };
    source.replace_committed(output);
    if source.group.is_empty() {
        return Ok(());
    }
    let node_id = format!("{call_id}:tool");
    if open.sections.expansion(&node_id) != Some(true) {
        return Ok(());
    }
    let limit = open
        .sections
        .nodes
        .tool_limit
        .get(&node_id)
        .copied()
        .unwrap_or(crate::tool_output::INITIAL_INLINE_BYTES);
    open.render_inline_output(&call_id, InlineOutputChange::Replacement, limit, now_ms)
}

/// Append output and update only the changed chunks of an expanded tool body.
pub(super) fn append_tool_output(
    open: &mut Transcript,
    entry_id: &str,
    output: &forge_exchange::ToolOutputAppend,
    width: &WidthProfile,
    changed: &mut Vec<TranscriptChange>,
) -> Result<()> {
    let Some(call_id) = open.display.tool(entry_id, &output.call) else {
        return Ok(());
    };
    let node_id = format!("{call_id}:tool");
    let expanded = open.sections.expansion(&node_id) == Some(true);
    let limit = open
        .sections
        .nodes
        .tool_limit
        .get(&node_id)
        .copied()
        .unwrap_or(crate::tool_output::INITIAL_INLINE_BYTES);
    let Some(source) = open.sections.nodes.tool.get_mut(&call_id) else {
        return Ok(());
    };
    let old_chunks = if expanded {
        source.inline_prefix_chunks(limit)?
    } else {
        1
    };
    let first_chunk = if expanded { source.inline_tail()? } else { 0 };
    if !source.apply_append(output.offset, &output.delta)? {
        return Ok(());
    }
    if source.group.is_empty() || !expanded {
        return Ok(());
    }
    let block_id = BlockId(node_id);
    let previous = open
        .transcript
        .document
        .block(&block_id)
        .context("streamed tool block is missing")?;
    let output =
        crate::inline::InlineOutput::new(width, previous, call_id, source, expanded, limit)?;
    let chunks = output.chunks();
    if let Some(heading) = output.paging_change()? {
        changed.push(TranscriptChange::Block {
            block: heading.into(),
        });
    }
    let mut entry = open.entry.get_mut(entry_id);
    let mut block = Vec::new();
    for chunk in first_chunk..chunks {
        let replacement = materialize_output(output.body(chunk)?)?;
        let previous = open.transcript.document.block(&replacement.id);
        refresh_output_targets(
            &mut open.action,
            entry.as_deref_mut(),
            call_id,
            previous,
            &replacement,
        );
        block.push(replacement);
    }
    let hidden = materialize_output(output.hidden()?)?;
    let previous_hidden = open
        .transcript
        .document
        .block(&hidden.id)
        .context("tool hidden counter is missing")?;
    refresh_output_targets(
        &mut open.action,
        entry,
        call_id,
        Some(previous_hidden),
        &hidden,
    );
    if first_chunk < chunks {
        changed.push(TranscriptChange::ToolBody {
            entry_id: entry_id.to_owned(),
            node: forge_buffer::identity::FoldId(block_id.0),
            anchor: if first_chunk < old_chunks {
                output.identity(first_chunk)
            } else {
                hidden.id.clone()
            },
            removed: old_chunks.saturating_sub(first_chunk),
            block,
        });
    }
    changed.push(TranscriptChange::Block {
        block: (hidden).into(),
    });
    Ok(())
}

fn materialize_output(mut block: BufferBlock) -> Result<BufferBlock> {
    if let Some(layout) = &mut block.metadata.layout {
        layout.source_indent = 0;
    }
    crate::exchange_layout::materialize(&mut block)?;
    Ok(block)
}

fn refresh_output_targets(
    actions: &mut HashMap<TargetId, TranscriptAction>,
    entry: Option<&mut EntryState>,
    call_id: DisplayId,
    previous: Option<&BufferBlock>,
    replacement: &BufferBlock,
) {
    if let Some(previous) = previous {
        for target in &previous.metadata.target {
            actions.remove(&target.id);
        }
    }
    if previous.is_none_or(|block| block.metadata.target.is_empty())
        && let Some(entry) = entry
    {
        entry.target.extend(
            replacement
                .metadata
                .target
                .iter()
                .map(|target| target.id.clone()),
        );
    }
    actions.extend(
        replacement
            .metadata
            .target
            .iter()
            .map(|target| (target.id.clone(), TranscriptAction::Tool { call_id })),
    );
}

/// Update a tool, its group and the exchange heading after the tool ends.
fn refresh_tool_lifecycle(
    open: &mut Transcript,
    exchange: &Exchange,
    call: &forge_exchange::turn::ToolAddress,
    width: &WidthProfile,
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<Option<[forge_buffer::block::BufferBlock; 3]>> {
    use forge_buffer::identity::BlockId;
    use forge_exchange::turn::ToolState;

    let entry_id = exchange.id.as_str();
    let Some(call_id) = open.display.tool(entry_id, call) else {
        return Ok(None);
    };
    let Some(output) = open.sections.nodes.tool.get_mut(&call_id) else {
        return Ok(None);
    };
    let Some((before, _)) = output.header() else {
        return Ok(None);
    };
    let Some((turn_id, after, execution)) = exchange.tool_history_record(call) else {
        return Ok(None);
    };
    if before.state() != ToolState::Running || before.id != after.id || before.kind != after.kind {
        return Ok(None);
    }
    let name = after.title.split('(').next().unwrap_or_default().trim();
    if after.state() != ToolState::Running
        && (name.ends_with("agent_spawn") || name.ends_with("question_ask"))
    {
        return Ok(None);
    }
    let Some(turn) = exchange.turn_by_address(&call.turn) else {
        return Ok(None);
    };
    let thought_call_id = format!("{turn_id}:content:{}", call.item_id);
    if !exchange.has_content_node(&thought_call_id) {
        return Ok(None);
    }
    let section_id = exchange.id.as_str();
    let Some(entry) = open.entry.get_mut(entry_id) else {
        return Ok(None);
    };
    let Some(group) = entry.activity.tool_group.get_mut(&output.group) else {
        return Ok(None);
    };
    let Some(summary) = entry.activity.exchange.get_mut(section_id) else {
        return Ok(None);
    };
    let document = &open.transcript.document;
    let Some(previous_tool) = document.block(&BlockId(format!("{call_id}:tool"))) else {
        return Ok(None);
    };
    let Some(previous_group) = document.block(&BlockId(output.group.clone())) else {
        return Ok(None);
    };
    let Some(previous_summary) = document.block(&BlockId(format!("{section_id}:summary"))) else {
        return Ok(None);
    };
    if previous_tool.metadata.target.is_empty() {
        return Ok(None);
    }
    let expanded = previous_tool
        .metadata
        .node
        .as_ref()
        .is_some_and(|node| node.expansion == Some(true));
    let thought_call = forge_exchange::ThoughtCall {
        id: &thought_call_id,
        turn,
        tool: after,
    };
    let outcome = crate::tool_outcome::outcome_line(exchange, &thought_call);
    if after.state() != ToolState::Running
        && expanded
        && (after.state() == ToolState::Denied
            || execution.has_output_snapshot()
            || outcome.is_some())
    {
        return Ok(None);
    }
    let clock = exchange.tool_clock();
    let executing = !exchange.is_finished()
        && (clock.clock.started_at_ms().is_some() || exchange.collection.is_some());
    if !group.replace(before, after, executing) {
        return Ok(None);
    }
    let instant = clock.instant(now_ms);
    let ticking = clock.is_ticking();
    if after.state() != ToolState::Running {
        if after.state() == ToolState::Denied {
            let mut replacement = crate::tool_output::ToolOutputView::new(
                call_id,
                outcome.as_deref().unwrap_or("Permission denied"),
            );
            replacement.set_entry(entry_id);
            replacement.group = output.group.clone();
            *output = replacement;
        } else if execution.has_output_snapshot() {
            let mut replacement =
                crate::tool_output::ToolOutputView::from_stream(call_id, after.output.clone());
            replacement.set_entry(entry_id);
            replacement.group = output.group.clone();
            *output = replacement;
        }
        output.conclude(outcome.filter(|_| after.state() != ToolState::Denied));
    }
    let tool = crate::inline::refresh_call(previous_tool, width, after, instant, ticking)?;
    let group = group.refresh_with_clock(previous_group, width, instant, ticking)?;
    let summary = summary.refresh(exchange, previous_summary, width, now_ms, heading_display)?;
    output.heading(after, instant);
    Ok(Some([tool, group, summary]))
}

/// Insert an ordinary call after the previous child of an already visible Tools group.
fn append_visible_tool(
    open: &mut Transcript,
    exchange: &Exchange,
    call: &forge_exchange::turn::ToolAddress,
    width: &WidthProfile,
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<Option<[TranscriptChange; 3]>> {
    use forge_buffer::identity::BlockId;
    use forge_buffer::node::NodeKind;

    let entry_id = exchange.id.as_str();
    if open.display.tool(entry_id, call).is_some() {
        return Ok(None);
    }
    let Some((turn_id, tool, _)) = exchange.tool_history_record(call) else {
        return Ok(None);
    };
    if tool.state() != forge_exchange::turn::ToolState::Running || tool.kind == "file_change" {
        return Ok(None);
    }
    let Some(turn) = exchange.turn_by_address(&call.turn) else {
        return Ok(None);
    };
    let Some(previous) = exchange.tool_predecessor_in_group(call) else {
        return Ok(None);
    };
    let tail = format!("{turn_id}:content:{}", call.item_id);
    let preceding = format!("{turn_id}:content:{}", previous.item_id);
    if !exchange.has_content_node(&tail) {
        return Ok(None);
    }
    let mut source_tail = exchange.node_list.iter().rev();
    if turn.state() != forge_exchange::turn::TurnState::Running
        || source_tail.next().is_none_or(|node| node.id() != tail)
        || source_tail.next().is_none_or(|node| node.id() != preceding)
    {
        return Ok(None);
    }
    let Some(previous_id) = open.display.tool(entry_id, &previous) else {
        return Ok(None);
    };
    let Some(previous_output) = open.sections.nodes.tool.get(&previous_id) else {
        return Ok(None);
    };
    let group_id = previous_output.group.clone();
    let document = &open.transcript.document;
    let Some(group) = document.block(&BlockId(group_id.clone())) else {
        return Ok(None);
    };
    let Some(previous_tool) = document.block(&BlockId(format!("{previous_id}:tool"))) else {
        return Ok(None);
    };
    let section_id = exchange.id.as_str();
    let owns = |id: &BlockId| open.transcript.entry_for_block(id) == Some(entry_id);
    if !owns(&group.id) || !owns(&previous_tool.id) {
        return Ok(None);
    }
    let (Some(group_node), Some(previous_node)) =
        (&group.metadata.node, &previous_tool.metadata.node)
    else {
        return Ok(None);
    };
    if group_node.kind != NodeKind::ToolGroup
        || previous_node.parent.as_ref() != Some(&group_node.id)
    {
        return Ok(None);
    }
    let (Some(group_fold), Some(previous_fold)) = (
        group
            .metadata
            .fold
            .iter()
            .find(|fold| fold.id == group_node.id),
        previous_tool
            .metadata
            .fold
            .iter()
            .find(|fold| fold.id == previous_node.id),
    ) else {
        return Ok(None);
    };
    if group_fold.end != previous_fold.end {
        return Ok(None);
    }
    let anchor = group_fold.end.block.clone();
    if !owns(&anchor) {
        return Ok(None);
    }
    let mut parent = vec![group.id.clone()];
    let mut current = group_node;
    while let Some(id) = &current.parent {
        let Some(block) = open
            .sections
            .nodes
            .anchor(&id.0)
            .and_then(|id| document.block(id))
        else {
            return Ok(None);
        };
        if !owns(&block.id) {
            return Ok(None);
        }
        let Some(node) = &block.metadata.node else {
            return Ok(None);
        };
        parent.push(block.id.clone());
        current = node;
    }
    let Some(summary) = document
        .block(&BlockId(format!("{section_id}:summary")))
        .filter(|block| {
            owns(&block.id)
                && (parent.contains(&block.id)
                    || parent
                        .last()
                        .and_then(|id| document.block(id))
                        .is_some_and(is_progress))
                && block.metadata.transcript_exchange == previous_tool.metadata.transcript_exchange
        })
    else {
        return Ok(None);
    };
    let Some(entry) = open.entry.get_mut(entry_id) else {
        return Ok(None);
    };
    let (Some(group_heading), Some(exchange_heading)) = (
        entry.activity.tool_group.get_mut(&group_id),
        entry.activity.exchange.get_mut(section_id),
    ) else {
        return Ok(None);
    };
    if !group_heading.accepts_append() {
        return Ok(None);
    }
    let tool = forge_exchange::ThoughtCall {
        id: &tail,
        turn,
        tool,
    };
    let rendered = crate::render::tool_append_blocks(
        exchange,
        &tool,
        entry_id,
        &group_id,
        previous_tool,
        width,
        now_ms,
        &mut open.display,
    )?;
    group_heading.append(tool.tool);
    let clock = exchange.tool_clock();
    let instant = clock.instant(now_ms);
    let ticking = clock.is_ticking();
    let group = group_heading.refresh_with_clock(group, width, instant, ticking)?;
    let summary = exchange_heading.refresh(exchange, summary, width, now_ms, heading_display)?;
    let block = retain_tool_append(
        entry_id,
        entry,
        &mut open.sections.nodes,
        &mut open.action,
        rendered,
    );
    Ok(Some([
        TranscriptChange::Block {
            block: Box::new(summary),
        },
        TranscriptChange::Block {
            block: Box::new(group),
        },
        TranscriptChange::AppendFoldChild {
            entry_id: entry_id.to_owned(),
            anchor,
            parent,
            block,
        },
    ]))
}

fn retain_tool_append(
    entry_id: &str,
    entry: &mut EntryState,
    nodes: &mut NodeMap,
    actions: &mut HashMap<TargetId, TranscriptAction>,
    mut rendered: RenderedToolAppend,
) -> Vec<BufferBlock> {
    rendered.output.set_entry(entry_id);
    nodes.tool.insert(rendered.call, rendered.output);
    entry.tool.push(rendered.call);
    entry.target.extend(rendered.action.keys().cloned());
    actions.extend(rendered.action);
    rendered.block
}

fn is_progress(block: &forge_buffer::block::BufferBlock) -> bool {
    use forge_buffer::node::{NodeKind, NodeLifecycle};
    block.metadata.node.as_ref().is_some_and(|node| {
        node.kind == NodeKind::Thought
            && node.parent.is_none()
            && node.lifecycle == NodeLifecycle::Live
    })
}
