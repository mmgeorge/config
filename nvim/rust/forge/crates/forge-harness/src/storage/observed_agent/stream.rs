use std::sync::Arc;

use anyhow::{Context, Result, ensure};
use forge_provider_api::{
    ItemEvent, ItemId, MessageItemEvent, ProviderEvent, TextUpdate, ToolItemEvent,
};
use rusqlite::{Connection, OptionalExtension, params};
use serde_json::Value;

use crate::exchange::{MessageAppend, MessageUpdate, ToolOutputAppend};
use crate::provider::TurnAddress;
use crate::turn::{
    Message, MessageKind, MessageState, ToolAddress, ToolCall, ToolExecution, ToolOutputText,
};

use super::super::decode;
use super::exchange::{self, TurnOwner};
use super::{ObservedAgentContent, read_count, source, user};

struct ItemSummary {
    local_id: String,
    kind: String,
    projection: String,
    execution: Option<String>,
    bytes: usize,
    characters: usize,
    sequence: u64,
    digest: Option<String>,
    hash_state: Option<Vec<u8>>,
}

/// Apply an ordinary append or replacement without reading any existing body bytes.
pub(super) fn apply(
    connection: &Connection,
    owner: &TurnOwner,
    address: &TurnAddress,
    event: &ProviderEvent,
    now_ms: i64,
) -> Result<Option<ObservedAgentContent>> {
    let ProviderEvent::Item { item_id, event, .. } = event else {
        return Ok(None);
    };
    let text = match event {
        ItemEvent::Message {
            event: MessageItemEvent::Delta(text),
        } => text,
        ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Append(text) | TextUpdate::Replace(text)),
        } => text,
        _ => return Ok(None),
    };
    let boundary = || ObservedAgentContent::Boundary {
        exchange_id: owner.id.clone(),
    };
    if matches!(event, ItemEvent::Message { .. }) && !owner.running {
        return Ok(Some(boundary()));
    }
    let Some(summary) = load(connection, &owner.id, item_id)? else {
        return Ok(None);
    };
    let elapsed_ms = owner.elapsed_ms.max(owner.clock.elapsed(now_ms));
    let effect = match event {
        ItemEvent::Message { .. } if summary.kind == "message" => {
            let mut projection: Value = decode(&summary.projection)?;
            let visible = projection["has_visible_text"]
                .as_bool()
                .context("observed message has no visibility summary")?;
            projection["text"] = "".into();
            let mut message: Message = crate::codec::from_value(projection)?;
            ensure!(
                message.id() == summary.local_id && message.provider_id() == item_id,
                "observed message changed its original durable owner"
            );
            if message.state() != MessageState::Streaming {
                return Err(Message::provider_protocol_error().into());
            }
            if text.is_empty() {
                return Ok(Some(boundary()));
            }
            message.has_visible_text = visible || text.chars().any(|ch| !ch.is_whitespace());
            let sequence = summary
                .sequence
                .checked_add(1)
                .context("observed message sequence exhausted")?;
            message.append_sequence = sequence;
            let (bytes, characters) = extended_counts(&summary, text)?;
            exchange::append_chunk(connection, &owner.id, item_id.as_str(), summary.bytes, text)?;
            let changed = connection.execute(
                "UPDATE observed_item_record SET projection=json_set(projection,'$.has_visible_text',json(?4)),
                    bytes=?5,characters=?6,sequence=?7
                 WHERE exchange_id=?1 AND item_id=?2 AND kind='message' AND bytes=?3 AND sequence=?8",
                params![owner.id, item_id.as_str(), i64::try_from(summary.bytes)?,
                    if message.has_visible_text { "true" } else { "false" }, i64::try_from(bytes)?,
                    i64::try_from(characters)?, i64::try_from(sequence)?, i64::try_from(summary.sequence)?],
            )?;
            ensure!(
                changed == 1,
                "observed message append changed its committed prefix"
            );
            if !visible && let Some(boundary) = source::message_boundary(&message) {
                let changed = connection.execute(
                    "UPDATE observed_source_node SET boundary=?3
                     WHERE exchange_id=?1 AND native_item_id=?2 AND (boundary IS NULL OR boundary=?3)",
                    params![owner.id, item_id.as_str(), boundary],
                )?;
                ensure!(
                    changed == 1,
                    "observed message visibility changed its original source"
                );
            }
            let is_user = message.kind() == MessageKind::User;
            let update = MessageUpdate::Appended(Arc::new(MessageAppend {
                turn: address.clone(),
                item: item_id.clone(),
                turn_id: owner.turn_id.clone(),
                message_id: summary.local_id,
                offset: summary.bytes,
                sequence,
                text: text.clone(),
                elapsed_ms,
                may_change_input_ownership: is_user,
            }));
            if is_user {
                ObservedAgentContent::UserMessage(Box::new(user::commit(
                    connection, owner, update, message, visible, now_ms,
                )?))
            } else {
                ObservedAgentContent::Message {
                    exchange_id: owner.id.clone(),
                    elapsed_ms,
                    update,
                    message: Box::new(message),
                }
            }
        }
        ItemEvent::Tool {
            event: ToolItemEvent::Output(output),
        } if summary.kind == "tool" => {
            let tool: ToolCall = decode(&summary.projection)?;
            let execution: ToolExecution = decode(
                summary
                    .execution
                    .as_deref()
                    .context("observed tool has no durable execution")?,
            )?;
            ensure!(
                execution.address == *address
                    && execution.item_id == *item_id
                    && tool.id == summary.local_id
                    && tool.id == item_id.as_str(),
                "observed tool changed its original durable owner"
            );
            ensure!(
                owner.running || execution.is_running_background(&tool),
                "completed turn rejects tool events"
            );
            let call = ToolAddress {
                turn: address.clone(),
                item_id: item_id.clone(),
            };
            let previous_digest = summary
                .digest
                .as_deref()
                .context("observed tool has no digest")?;
            match output {
                TextUpdate::Append(_) => {
                    if text.is_empty() {
                        return Ok(Some(boundary()));
                    }
                    let (bytes, characters) = extended_counts(&summary, text)?;
                    let (hash_state, digest) = ToolOutputText::extend_digest(
                        summary
                            .hash_state
                            .as_deref()
                            .context("observed tool has no digest checkpoint")?,
                        text,
                    )?;
                    exchange::append_chunk(
                        connection,
                        &owner.id,
                        item_id.as_str(),
                        summary.bytes,
                        text,
                    )?;
                    write_tool_summary(
                        connection,
                        owner,
                        item_id,
                        &summary,
                        bytes,
                        characters,
                        &digest,
                        &hash_state,
                    )?;
                    ObservedAgentContent::ToolOutput {
                        exchange_id: owner.id.clone(),
                        elapsed_ms,
                        output: ToolOutputAppend {
                            call,
                            turn_id: owner.turn_id.clone(),
                            offset: summary.bytes,
                            delta: text.clone(),
                            bytes,
                            characters,
                            digest,
                            hash_state,
                        },
                    }
                }
                TextUpdate::Replace(_) => {
                    let output = ToolOutputText::from(text.as_str());
                    if output.len() != summary.bytes || output.digest() != previous_digest {
                        exchange::replace_chunks(connection, &owner.id, item_id.as_str(), text)?;
                        write_tool_summary(
                            connection,
                            owner,
                            item_id,
                            &summary,
                            output.len(),
                            output.characters(),
                            output.digest(),
                            &output.hash_state(),
                        )?;
                    }
                    ObservedAgentContent::ToolReplacement {
                        exchange_id: owner.id.clone(),
                        elapsed_ms,
                        call,
                        previous_bytes: summary.bytes,
                        previous_digest: previous_digest.to_owned(),
                        output,
                    }
                }
            }
        }
        _ => return Ok(None),
    };
    exchange::advance_elapsed(connection, owner, elapsed_ms)?;
    Ok(Some(effect))
}

fn load(connection: &Connection, exchange_id: &str, item: &ItemId) -> Result<Option<ItemSummary>> {
    Ok(connection
        .query_row(
            "SELECT local_id,kind,projection,execution,bytes,characters,sequence,digest,hash_state
         FROM observed_item_record WHERE exchange_id=?1 AND item_id=?2",
            params![exchange_id, item.as_str()],
            |row| {
                Ok(ItemSummary {
                    local_id: row.get(0)?,
                    kind: row.get(1)?,
                    projection: row.get(2)?,
                    execution: row.get(3)?,
                    bytes: read_count(row, 4)?,
                    characters: read_count(row, 5)?,
                    sequence: read_count(row, 6)?,
                    digest: row.get(7)?,
                    hash_state: row.get(8)?,
                })
            },
        )
        .optional()?)
}

fn extended_counts(previous: &ItemSummary, text: &str) -> Result<(usize, usize)> {
    Ok((
        previous
            .bytes
            .checked_add(text.len())
            .context("observed stream byte coordinate exhausted")?,
        previous
            .characters
            .checked_add(text.chars().count())
            .context("observed stream character coordinate exhausted")?,
    ))
}

#[allow(clippy::too_many_arguments)]
fn write_tool_summary(
    connection: &Connection,
    owner: &TurnOwner,
    item: &ItemId,
    previous: &ItemSummary,
    bytes: usize,
    characters: usize,
    digest: &str,
    hash_state: &[u8],
) -> Result<()> {
    let changed = connection.execute(
        "UPDATE observed_item_record SET bytes=?4,characters=?5,digest=?6,hash_state=?7
         WHERE exchange_id=?1 AND item_id=?2 AND kind='tool' AND bytes=?3 AND digest=?8",
        params![
            owner.id,
            item.as_str(),
            i64::try_from(previous.bytes)?,
            i64::try_from(bytes)?,
            i64::try_from(characters)?,
            digest,
            hash_state,
            previous.digest
        ],
    )?;
    ensure!(
        changed == 1,
        "observed tool output changed its committed prefix"
    );
    Ok(())
}
