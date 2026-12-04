use anyhow::{Context, Result, ensure};
use forge_provider_api::{ItemEvent, ItemStart, ProviderEvent};
use rusqlite::{Connection, OptionalExtension, params};

use crate::agent::ObservedAgentKey;
use crate::exchange::MessageUpdate;
use crate::provider::TurnAddress;
use crate::turn::{Message, MessageKind, ToolAddress, ToolExecution, ToolStore};

use super::super::{decode, encode};
use super::exchange::{TurnOwner, append_chunk};
use super::{ObservedAgentContent, load_history, pending_file_changes, read_count, source, user};

pub(super) fn apply(
    connection: &Connection,
    key: &ObservedAgentKey,
    owner: &TurnOwner,
    address: &TurnAddress,
    event: &ProviderEvent,
    now_ms: i64,
) -> Result<Option<ObservedAgentContent>> {
    let ProviderEvent::Item {
        item_id,
        event: item_event @ ItemEvent::Started(start),
        ..
    } = event
    else {
        return Ok(None);
    };
    let retained: Option<(String, String, String, Option<String>)> = connection.query_row(
        "SELECT kind,local_id,projection,execution FROM observed_item_record WHERE exchange_id=?1 AND item_id=?2",
        params![owner.id, item_id.as_str()],
        |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
    ).optional()?;
    let is_message = matches!(
        start,
        ItemStart::AgentMessage(_) | ItemStart::Reasoning(_) | ItemStart::UserMessage(_)
    );
    let boundary = || {
        Some(ObservedAgentContent::Boundary {
            exchange_id: owner.id.clone(),
        })
    };
    if !owner.running {
        ensure!(
            is_message || retained.as_ref().is_none_or(|(kind, ..)| kind != "tool"),
            "completed turn rejects tool events"
        );
        return Ok(boundary());
    }
    if let Some((kind, local, projection, execution)) = retained {
        if is_message {
            if kind != "message" {
                return Err(Message::provider_protocol_error().into());
            }
            let mut projection: serde_json::Value = decode(&projection)?;
            projection["text"] = "".into();
            let message: Message = crate::codec::from_value(projection)?;
            ensure!(
                message.id() == local && message.provider_id() == item_id,
                "observed message replay changed its original item owner"
            );
            message.replay_provider_start(start)?;
        } else {
            ensure!(kind == "tool", "item cannot change content family");
            let execution: ToolExecution = decode(
                execution
                    .as_deref()
                    .context("observed tool has no execution")?,
            )?;
            ensure!(
                execution.address == *address
                    && execution.item_id == *item_id
                    && local == item_id.as_str(),
                "observed tool replay changed its original item owner"
            );
            execution.replay_provider_start(start)?;
        }
        return Ok(boundary());
    }
    if !is_message
        && pending_file_changes(connection, key)? > 0
        && load_history(connection, key)?.could_apply_file_change_to(&address.scope, item_id)
    {
        return Ok(None);
    }
    let previous: Option<usize> = connection.query_row(
        "SELECT ordinal FROM observed_item_record WHERE exchange_id=?1 ORDER BY ordinal DESC LIMIT 1",
        [&owner.id], |row| read_count(row, 0),
    ).optional()?;
    ensure!(
        previous.map_or(0, |ordinal| ordinal + 1) == owner.item_count,
        "observed item tail disagrees with its committed count"
    );
    let elapsed_ms = owner.elapsed_ms.max(owner.clock.elapsed(now_ms));
    let effect = if is_message {
        let message = Message::from_provider_start(
            &owner.turn_id,
            owner
                .message_count
                .checked_add(1)
                .context("observed message ordinal exhausted")?,
            item_id,
            start,
            Vec::new(),
        )?;
        let mut projection = crate::codec::to_value(message.metadata())?;
        projection["has_visible_text"] = message.has_visible_text.into();
        connection.execute(
            "INSERT INTO observed_item_record(exchange_id,item_id,local_id,ordinal,kind,projection,execution,
                bytes,characters,sequence,digest,hash_state) VALUES(?1,?2,?3,?4,'message',?5,NULL,?6,?7,0,NULL,NULL)",
            params![owner.id, item_id.as_str(), message.id(), i64::try_from(owner.item_count)?, encode(&projection)?,
                i64::try_from(message.text().len())?, i64::try_from(message.text().chars().count())?],
        )?;
        append_chunk(connection, &owner.id, item_id.as_str(), 0, message.text())?;
        let update = MessageUpdate::started(address.clone(), item_id.clone());
        if message.kind() == MessageKind::User {
            advance_counts(connection, owner, elapsed_ms, true, false)?;
            let committed = user::commit(connection, owner, update, message, false, now_ms)?;
            return Ok(Some(ObservedAgentContent::UserMessage(Box::new(committed))));
        }
        let source_predecessor = source::predecessor(connection, &owner.id, owner.source_count)?;
        let boundary = source::message_boundary(&message);
        let node = format!("{}:content:{}", owner.turn_id, message.id());
        source::write_node(
            connection,
            &owner.id,
            owner.source_count,
            &node,
            Some(item_id.as_str()),
            None,
            boundary,
        )?;
        ObservedAgentContent::MessageAdmission {
            exchange_id: owner.id.clone(),
            elapsed_ms,
            source_predecessor,
            source_count: owner.source_count,
            item_count: owner.item_count,
            update,
            message: Box::new(message),
        }
    } else {
        let source_predecessor = source::predecessor(connection, &owner.id, owner.source_count)?;
        let mut prepared = ToolStore::default();
        prepared.record_item(address, item_id, item_event, owner.clock.instant(now_ms))?;
        let (tool, execution) = prepared
            .history_records()
            .next()
            .context("observed tool was not admitted")?;
        connection.execute(
            "INSERT INTO observed_item_record(exchange_id,item_id,local_id,ordinal,kind,projection,execution,
                bytes,characters,sequence,digest,hash_state) VALUES(?1,?2,?2,?3,'tool',?4,?5,0,0,0,?6,?7)",
            params![owner.id, item_id.as_str(), i64::try_from(owner.item_count)?, encode(&tool.history_metadata())?,
                encode(execution)?, tool.output.digest(), tool.output.hash_state()],
        )?;
        let node = format!("{}:content:{item_id}", owner.turn_id);
        let prior = source::last_boundary(connection, &owner.id)?;
        let (anchor, kind, commentary_anchor, boundary) = match prior
            .as_ref()
            .map(|(node, kind)| (node.as_str(), kind.as_str()))
        {
            Some((node, "commentary")) => (node, "provider", Some(node.to_owned()), None),
            Some((node, "initial")) => (node, "initial", Some(format!("{node}:initial")), None),
            _ => (node.as_str(), "initial", None, Some("initial")),
        };
        let position = source::next_tool_position(connection, &owner.id, anchor)?;
        source::write_node(
            connection,
            &owner.id,
            owner.source_count,
            &node,
            Some(item_id.as_str()),
            None,
            boundary,
        )?;
        source::write_location(
            connection,
            &owner.id,
            item_id.as_str(),
            anchor,
            kind,
            0,
            position,
        )?;
        ObservedAgentContent::ToolAdmission {
            exchange_id: owner.id.clone(),
            elapsed_ms,
            source_predecessor,
            source_count: owner.source_count,
            item_count: owner.item_count,
            turn_id: owner.turn_id.clone(),
            call: ToolAddress {
                turn: address.clone(),
                item_id: item_id.clone(),
            },
            commentary_anchor,
            tool: prepared,
        }
    };
    advance_counts(connection, owner, elapsed_ms, is_message, true)?;
    Ok(Some(effect))
}

fn advance_counts(
    connection: &Connection,
    owner: &TurnOwner,
    elapsed_ms: u64,
    is_message: bool,
    advances_source: bool,
) -> Result<()> {
    let changed = connection.execute(
        "UPDATE observed_exchange_record SET elapsed_ms=?2,item_count=item_count+1,
             message_count=message_count+?3,source_count=source_count+?8
         WHERE id=?1 AND turn_running=1 AND elapsed_ms=?4 AND item_count=?5 AND message_count=?6 AND source_count=?7",
        params![owner.id, i64::try_from(elapsed_ms)?, i64::from(is_message), i64::try_from(owner.elapsed_ms)?,
            i64::try_from(owner.item_count)?, i64::try_from(owner.message_count)?, i64::try_from(owner.source_count)?,
            i64::from(advances_source)],
    )?;
    ensure!(
        changed == 1,
        "observed native start changed its committed predecessor"
    );
    Ok(())
}
