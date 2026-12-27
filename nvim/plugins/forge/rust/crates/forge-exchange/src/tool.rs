use crate::error::{Result, ensure};
use forge_provider_api::{ItemEvent, TextUpdate, ToolItemEvent};

use super::{
    Exchange, ExchangeChange, ExchangeNode, ToolEdit, ToolLifecycleUpdate, ToolOutputAppend,
};
use crate::turn::{ToolAddress, ToolLifecycle, ToolStore, TurnItem, TurnState};

/// Apply a tool event after validating its turn and lifecycle.
pub(super) fn apply(
    record: &mut Exchange,
    call: &ToolAddress,
    event: &ItemEvent,
    now_ms: i64,
) -> Result<ExchangeChange> {
    let Some(index) = record.turn_position(&call.turn) else {
        return Ok(ExchangeChange::Unchanged);
    };
    let turn = &record.turn[index];
    let turn_id = turn.id().to_owned();
    let item = &call.item_id;
    let elapsed_ms = record.elapsed(now_ms);
    let edit = if turn.has_tool(item.as_str()) {
        let Some(edit) = update_tool(record, &turn_id, call, event, now_ms)? else {
            return Ok(ExchangeChange::Unchanged);
        };
        edit
    } else {
        if turn.state() != TurnState::Running {
            return Ok(ExchangeChange::Unchanged);
        }
        admit_tool(record, index, &turn_id, call, event, now_ms)?;
        lifecycle(call, ToolLifecycle::Admitted)
    };
    if !matches!(edit, ToolEdit::Append(_) | ToolEdit::Replace(_)) {
        record.refresh_tool_timing(&turn_id, item, elapsed_ms);
    }
    record.metrics.record_elapsed(elapsed_ms);
    Ok(ExchangeChange::Tool(edit))
}

fn update_tool(
    record: &mut Exchange,
    turn_id: &str,
    call: &ToolAddress,
    event: &ItemEvent,
    now_ms: i64,
) -> Result<Option<ToolEdit>> {
    let item = &call.item_id;
    let edit = match event {
        ItemEvent::Started(_) => {
            // Replayed starts still check the original descriptor and family.
            record.record_tool_event(turn_id, &call.turn, item, event, now_ms)?;
            return Ok(None);
        }
        ItemEvent::Completed(_) => lifecycle(call, ToolLifecycle::Completed),
        ItemEvent::Tool { event: tool_event } => match tool_event {
            ToolItemEvent::ExecutionStarted => lifecycle(call, ToolLifecycle::ExecutionStarted),
            ToolItemEvent::Backgrounded => lifecycle(call, ToolLifecycle::Backgrounded),
            ToolItemEvent::Output(TextUpdate::Append(_)) => {
                let offset = record.tool(turn_id, item).expect("admitted tool").output.len();
                if !record.record_tool_event(turn_id, &call.turn, item, event, now_ms)? {
                    return Ok(None);
                }
                let tool = record.tool(turn_id, item).expect("admitted tool");
                return Ok(Some(ToolEdit::Append(ToolOutputAppend {
                    call: call.clone(),
                    offset,
                    output: tool.output.clone(),
                })));
            }
            ToolItemEvent::Output(TextUpdate::Replace(_)) => ToolEdit::Replace(call.clone()),
            ToolItemEvent::Input(_) => ToolEdit::Input,
            ToolItemEvent::Changes(_) => ToolEdit::FileChanges(call.clone()),
            ToolItemEvent::DescriptorUpdated(_) => ToolEdit::Details(call.clone()),
            ToolItemEvent::OutcomeUnconfirmed => {
                let (_, _, execution) = record.tool_history_record(call).expect("admitted tool");
                ensure!(
                    execution.outcome.is_some(),
                    "tool outcome correction requires a completed tool"
                );
                ToolEdit::Details(call.clone())
            }
        },
        ItemEvent::Message { .. } => crate::error::bail!("item cannot change content family"),
    };
    Ok(record
        .record_tool_event(turn_id, &call.turn, item, event, now_ms)?
        .then_some(edit))
}

fn admit_tool(
    record: &mut Exchange,
    index: usize,
    turn_id: &str,
    call: &ToolAddress,
    event: &ItemEvent,
    now_ms: i64,
) -> Result<()> {
    let item = &call.item_id;
    ensure!(
        record.turn[index].provider_message(item).is_none(),
        "item cannot change content family"
    );
    let mut tool = ToolStore::default();
    tool.record_item(&call.turn, item, event, record.tool_instant(now_ms))?;
    record.turn[index].admit_tool(item.as_str())?;
    record.append_content_node(ExchangeNode::TurnContent {
        id: format!("{turn_id}:content:{item}"),
        turn_id: turn_id.to_owned(),
        item: TurnItem::Tool {
            id: item.to_string(),
        },
    });
    record.install_tool(turn_id, item, tool);
    Ok(())
}

fn lifecycle(call: &ToolAddress, lifecycle: ToolLifecycle) -> ToolEdit {
    ToolEdit::Lifecycle(ToolLifecycleUpdate {
        call: call.clone(),
        lifecycle,
    })
}
