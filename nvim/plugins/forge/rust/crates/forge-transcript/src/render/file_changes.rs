//! Render file-change tool groups.
use forge_buffer::node::NodeKind;
use forge_buffer::width::LayoutWidth;
use forge_exchange::Exchange;
use forge_exchange::turn::{ToolCall, ToolState};

use super::{EntryRenderer, MarkdownRole, tool};
use crate::error::Result;
use crate::rows::changes::ChangeTree;

/// Render the visible file changes under one Edits heading.
pub(super) fn file_change_group(
    renderer: &mut EntryRenderer<'_>,
    id: &str,
    calls: &[forge_exchange::ThoughtCall<'_>],
    exchange: &Exchange,
) -> Result<()> {
    let identity = format!("{id}:changes");
    renderer.literal(&identity, &file_change_group_status(calls), None)?;
    let fold = renderer.blocks.begin_section(2);
    let instant = exchange.tool_clock().instant(renderer.now_ms);
    for call in calls {
        let state = call.tool.state();
        if state != ToolState::Running
            && (call.tool.failed || state != ToolState::Completed || call.tool.change.is_empty())
        {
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
            renderer
                .blocks
                .fold(tool_start, &format!("{call_id}:tool"), true, NodeKind::Tool);
        } else {
            let operation = format!("{}:operation:changes", call.id);
            file_change(renderer, &operation, call.tool)?;
        }
    }
    renderer.blocks.finish_section(fold, &identity, true).kind = NodeKind::Changes;
    Ok(())
}

fn file_change(renderer: &mut EntryRenderer<'_>, identity: &str, tool: &ToolCall) -> Result<()> {
    let width = LayoutWidth::from(renderer.blocks.content_width());
    if let Some(tree) = edit_tree(width, identity, tool)? {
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

fn edit_tree(width: LayoutWidth<'_>, id: &str, call: &ToolCall) -> Result<Option<ChangeTree>> {
    forge_exchange::change::ProviderDiffBuilder::build(std::slice::from_ref(call))
        .map(|diff| ChangeTree::from_patch(width, id, "Changed", "file", &diff))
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
            ToolState::Completed
            | ToolState::Failed
            | ToolState::Cancelled
            | ToolState::Interrupted => {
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
    let noun = if count == 1 {
        "operation"
    } else {
        "operations"
    };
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
