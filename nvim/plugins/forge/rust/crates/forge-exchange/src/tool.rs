use crate::error::{Result, ensure};
use forge_provider_api::{ItemEvent, TextUpdate, ToolItemEvent};

use super::{
    Exchange, ExchangeNode, ToolEdit, ToolLifecycleUpdate, ToolMetadataUpdate, ToolOutputAppend,
    ToolOutputReplacement, ToolUndo,
};
use crate::turn::{ToolAddress, ToolLifecycle, ToolMetadataChange, ToolStore, TurnItem, TurnState};

/// Validate an item against its original owner and stage the addressed tool transition.
pub(super) fn stage(
    record: &mut Exchange,
    call: &ToolAddress,
    event: &ItemEvent,
    now_ms: i64,
) -> Result<Option<(ToolEdit, ToolUndo)>> {
    let Some(index) = record.turn_position(&call.turn) else {
        return Ok(None);
    };
    let turn = &record.turn[index];
    let item = &call.item_id;
    let admitted = turn.has_tool(item.as_str());
    if !admitted && turn.state() != TurnState::Running {
        return Ok(None);
    }
    let turn_id = turn.id().to_owned();
    let undo = record.stage_tool_update(call, event);
    let elapsed_ms = record.elapsed(now_ms);
    let lifecycle = |lifecycle| {
        ToolEdit::Lifecycle(ToolLifecycleUpdate {
            call: call.clone(),
            lifecycle,
            observed_at_ms: now_ms,
            elapsed_ms,
        })
    };
    let edit = if admitted {
        let edit = match event {
            ItemEvent::Started(_) => {
                // Replayed starts must still pass the original descriptor and family checks.
                record.record_tool_event(&turn_id, &call.turn, item, event, now_ms)?;
                return Ok(None);
            }
            ItemEvent::Completed(_) => lifecycle(ToolLifecycle::Completed),
            ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            } => lifecycle(ToolLifecycle::ExecutionStarted),
            ItemEvent::Tool {
                event: ToolItemEvent::Backgrounded,
            } => lifecycle(ToolLifecycle::Backgrounded),
            ItemEvent::Tool {
                event: ToolItemEvent::Output(output),
            } => {
                let tool = record.tool(&turn_id, item).expect("admitted tool");
                match output {
                    TextUpdate::Append(delta) => ToolEdit::Append(ToolOutputAppend {
                        call: call.clone(),
                        turn_id: turn_id.clone(),
                        offset: tool.output.len(),
                        delta: delta.clone(),
                    }),
                    TextUpdate::Replace(_) => ToolEdit::Replace(ToolOutputReplacement {
                        call: call.clone(),
                        preceding_bytes: tool.output.len(),
                        preceding_digest: tool.output.digest().to_owned(),
                    }),
                }
            }
            ItemEvent::Tool {
                event:
                    ToolItemEvent::DescriptorUpdated(_)
                    | ToolItemEvent::TitleChanged(_)
                    | ToolItemEvent::Input(_)
                    | ToolItemEvent::Changes(_)
                    | ToolItemEvent::OutcomeUnconfirmed,
            } => {
                let (_, tool, execution) = record.tool_history_record(call).expect("admitted tool");
                let Some(change) = ToolMetadataChange::prepare(tool, execution, event) else {
                    crate::error::bail!("tool outcome correction requires a completed tool");
                };
                ToolEdit::Metadata(ToolMetadataUpdate {
                    call: call.clone(),
                    change,
                    elapsed_ms,
                    previous_elapsed_ms: record.metrics.observed_elapsed_ms,
                })
            }
            ItemEvent::Message { .. } => crate::error::bail!("item cannot change content family"),
        };
        if !record.record_tool_event(&turn_id, &call.turn, item, event, now_ms)? {
            return Ok(None);
        }
        edit
    } else {
        ensure!(
            turn.provider_message(item).is_none(),
            "item cannot change content family"
        );
        let mut prepared = ToolStore::default();
        prepared.record_item(&call.turn, item, event, record.tool_instant(now_ms))?;
        record.turn[index].admit_tool(item.as_str())?;
        record.append_content_node(ExchangeNode::TurnContent {
            id: format!("{turn_id}:content:{item}"),
            turn_id: turn_id.clone(),
            item: TurnItem::Tool {
                id: item.to_string(),
            },
        });
        record.install_tool(&turn_id, item, prepared);
        lifecycle(ToolLifecycle::Admitted)
    };
    if matches!(edit, ToolEdit::Lifecycle(_) | ToolEdit::Metadata(_)) {
        record.refresh_tool_timing(&turn_id, item, elapsed_ms);
    }
    record.metrics.observe_elapsed(elapsed_ms);
    Ok(Some((edit, undo.expect("accepted tool has a predecessor"))))
}
