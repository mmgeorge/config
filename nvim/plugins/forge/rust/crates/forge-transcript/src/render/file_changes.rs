//! Render file-change tool groups and refresh their retained leaves.
use std::collections::HashMap;

use forge_buffer::block::BufferBlock;
use forge_buffer::identity::BlockId;
use forge_buffer::node::NodeKind;
use forge_buffer::width::{LayoutWidth, WidthProfile};
use forge_exchange::Exchange;
use forge_exchange::turn::{ToolCall, ToolState};

use super::{MarkdownRole, EntryRenderer, heading_width, tool};
use crate::blocks;
use crate::error::Result;
use crate::rows::{changes::ChangeTree, entry::block_layout};
use crate::tool_group::refresh_tool_group_heading;

/// Locate the live file change row within its exchange.
pub struct FileChangeTail {
    pub anchor: BlockId,
    pub order: usize,
}

/// Render the changed leaf of a retained file-change group.
pub fn file_change_blocks(
    tool: &ToolCall,
    session_id: &str,
    previous: &BufferBlock,
    group: &BufferBlock,
    order: usize,
    width: &WidthProfile,
) -> Result<Option<ChangeTree>> {
    let row_width = LayoutWidth::from(heading_width(width, previous));
    let mut tree = match tool.state() {
        ToolState::Running => {
            let mut block = blocks::literal(
                row_width,
                previous.id.clone(),
                &format!("◇ {}", changing_files_label(tool)),
                2,
            )?;
            if block.text.row_count() != 1 {
                return Ok(None);
            }
            blocks::heading_marker(&mut block, "ForgeText");
            block.metadata.content_node = previous.metadata.content_node.clone();
            ChangeTree {
                block: vec![block],
                action: HashMap::new(),
            }
        }
        ToolState::Completed if !tool.failed => {
            let Some(tree) = edit_tree(row_width, &previous.id.0, tool, session_id)?
            else {
                return Ok(None);
            };
            tree
        }
        _ => return Ok(None),
    };
    let offset = previous
        .metadata
        .layout
        .as_ref()
        .map_or(0, |layout| layout.indent.saturating_sub(2));
    for block in &mut tree.block {
        block_layout(block).indent += offset;
        block
            .metadata
            .transcript_exchange
            .clone_from(&previous.metadata.transcript_exchange);
        blocks::prepare_event(block, 1);
    }
    if tool.state() == ToolState::Completed {
        if tree.block.len() < 2 || tree.block[0].metadata.node.is_none() {
            return Ok(None);
        }
        crate::nodes::link(&mut tree.block);
        let root = tree.block[0]
            .metadata
            .node
            .as_mut()
            .expect("diff root checked");
        root.parent = group.metadata.node.as_ref().map(|node| node.id.clone());
        root.order = order;
    }
    for block in &mut tree.block {
        blocks::resolve_marker(block)?;
        crate::exchange_layout::materialize(block)?;
    }
    Ok(Some(tree))
}

/// Refresh a group heading after its last running operation completes successfully.
pub fn settle_file_change_group(
    previous: &BufferBlock,
    width: &WidthProfile,
    operations: usize,
) -> Result<BufferBlock> {
    refresh_tool_group_heading(previous, width, &file_change_group_label(operations))
        .map_err(crate::TranscriptError::from)
}

/// Render the visible file changes and locate the current replaceable leaf.
pub(super) fn file_change_group(
    renderer: &mut EntryRenderer<'_>,
    id: &str,
    calls: &[forge_exchange::ThoughtCall<'_>],
    exchange: &Exchange,
) -> Result<Option<FileChangeTail>> {
    let identity = format!("{id}:changes");
    renderer.literal(&identity, &file_change_group_status(calls), None)?;
    let fold = renderer.blocks.begin_section(2);
    let instant = exchange.tool_clock().instant(renderer.now_ms);
    let mut stable_prefix = true;
    let mut tail = None;
    for call in calls {
        let start = renderer.blocks.len();
        let state = call.tool.state();
        if state != ToolState::Running
            && (call.tool.failed
                || state != ToolState::Completed
                || call.tool.change.is_empty())
        {
            tail = None;
            let tool_start = renderer.blocks.len();
            let (call_id, _) = tool::render_call(
                renderer,
                call,
                Some(&identity),
                &identity,
                exchange,
                instant,
                false,
            )?;
            renderer.blocks.fold(tool_start, &format!("{call_id}:tool"), true, NodeKind::Tool);
        } else {
            let operation = BlockId(format!("{}:operation:changes", call.id));
            file_change(renderer, &operation.0, call.tool, &exchange.session_id)?;
            tail = (stable_prefix && state == ToolState::Running).then_some(FileChangeTail {
                anchor: operation,
                order: calls.len() - 1,
            });
        }
        stable_prefix &= state == ToolState::Completed
            && !call.tool.failed
            && renderer
                .blocks
                .block(start)
                .and_then(|block| block.metadata.node.as_ref())
                .is_some_and(|node| node.kind == NodeKind::Changes);
    }
    renderer.blocks.finish_section(fold, &identity, true).kind = NodeKind::Changes;
    Ok(tail)
}

fn file_change(
    renderer: &mut EntryRenderer<'_>,
    identity: &str,
    tool: &ToolCall,
    session_id: &str,
) -> Result<()> {
    let width = LayoutWidth::from(renderer.blocks.content_width());
    if let Some(tree) = edit_tree(width, identity, tool, session_id)? {
        renderer.push_change_tree(tree);
        return Ok(());
    }
    let label = match tool.state() {
        ToolState::Running => changing_files_label(tool),
        ToolState::Completed if !tool.failed => "Changed files · details unavailable".into(),
        ToolState::Completed | ToolState::Failed => "File changes failed".into(),
        ToolState::Cancelled => "File changes cancelled".into(),
        ToolState::Denied => "File changes denied".into(),
        ToolState::Interrupted => "File changes interrupted".into(),
        ToolState::Unknown => "File change outcome unknown".into(),
    };
    let details = tool.state() != ToolState::Running && !tool.output.trim().is_empty();
    renderer.literal(
        identity,
        &format!("{} {label}", if details { "▸" } else { "◇" }),
        None,
    )?;
    if details {
        let section = renderer.blocks.begin_section(2);
        renderer.blocks.markdown(
            &format!("{identity}:details"),
            &tool.output,
            MarkdownRole::Detail,
        )?;
        renderer.blocks.finish_section(section, identity, true);
    }
    Ok(())
}

fn edit_tree(
    width: LayoutWidth<'_>,
    id: &str,
    call: &ToolCall,
    session_id: &str,
) -> Result<Option<ChangeTree>> {
    forge_exchange::change::ProviderDiffBuilder::build(std::slice::from_ref(call))
        .map(|diff| ChangeTree::render_edit(width, id, &diff, session_id))
        .transpose()
}

fn file_change_group_status(calls: &[forge_exchange::ThoughtCall<'_>]) -> String {
    let (mut running, mut denied, mut unsuccessful, mut unknown) = (0, 0, 0, 0);
    for call in calls {
        match call.tool.state() {
            ToolState::Running => running += 1,
            ToolState::Denied => denied += 1,
            ToolState::Unknown => unknown += 1,
            ToolState::Completed if !call.tool.failed => {}
            ToolState::Completed | ToolState::Failed | ToolState::Cancelled | ToolState::Interrupted => {
                unsuccessful += 1;
            }
        }
    }
    let mut label = file_change_group_label(calls.len());
    for (count, name) in [
        (running, "running"),
        (denied, "denied"),
        (unsuccessful, "unsuccessful"),
        (unknown, "unknown"),
    ] {
        if count > 0 {
            label.push_str(&format!(" · {count} {name}"));
        }
    }
    label
}

fn file_change_group_label(count: usize) -> String {
    let noun = if count == 1 { "operation" } else { "operations" };
    format!("▸ Edits · {count} {noun}")
}

fn changing_files_label(tool: &ToolCall) -> String {
    let count = tool.change.files().len();
    if count == 0 {
        "Changing files".into()
    } else {
        format!(
            "Changing {count} {}",
            if count == 1 { "file" } else { "files" }
        )
    }
}
