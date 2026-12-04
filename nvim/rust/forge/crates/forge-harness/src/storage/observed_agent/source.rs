use anyhow::{Context, Result, ensure};
use forge_provider_api::AgentMessageRole;
use rusqlite::{Connection, OptionalExtension, params};
use serde_json::{Map, Value, json};

use crate::exchange::{CommentarySource, Exchange, ExchangeEntry, ExchangeNode};
use crate::turn::{Message, Turn, TurnItem};

use super::super::{decode, encode};
use super::read_count;

pub(super) fn message_boundary(message: &Message) -> Option<&'static str> {
    message
        .has_visible_text
        .then(|| message.role())
        .flatten()
        .map(|role| match role {
            AgentMessageRole::Commentary => "commentary",
            AgentMessageRole::Response => "barrier",
        })
}

pub(super) fn save(connection: &Connection, exchange: &Exchange, turn: &Turn) -> Result<()> {
    for ordinal in 0..exchange.source_node_count() {
        let node = exchange
            .source_node(ordinal)
            .context("observed source ordinal is missing")?;
        let (item, payload) = match node {
            ExchangeNode::TurnContent { turn_id, item, .. } => {
                ensure!(
                    turn_id == turn.id(),
                    "observed source crosses its native turn"
                );
                let native = match item {
                    TurnItem::Message { id } => turn
                        .message(id)
                        .context("observed source message is missing")?
                        .provider_id()
                        .as_str(),
                    TurnItem::Tool { id } => id,
                };
                (Some(native), None)
            }
            _ => (None, Some(encode(node)?)),
        };
        write_node(
            connection,
            &exchange.id,
            ordinal,
            node.id(),
            item,
            payload.as_deref(),
            exchange.tool_boundary_at_source(node.id()),
        )?;
    }
    for entry in exchange.entry.iter() {
        let ExchangeEntry::Commentary { commentary } = entry else {
            continue;
        };
        let kind = match &commentary.source {
            CommentarySource::Provider { .. } => "provider",
            CommentarySource::Initial { .. } => "initial",
        };
        for (group, owner) in commentary.tool.iter().enumerate() {
            ensure!(
                owner.turn_id == turn.id(),
                "observed tool location crosses a turn"
            );
            for (position, item) in owner.store.item_order().iter().enumerate() {
                write_location(
                    connection,
                    &exchange.id,
                    item.as_str(),
                    entry.anchor(),
                    kind,
                    group,
                    position,
                )?;
            }
        }
    }
    Ok(())
}

pub(super) fn write_node(
    connection: &Connection,
    exchange: &str,
    ordinal: usize,
    id: &str,
    item: Option<&str>,
    payload: Option<&str>,
    boundary: Option<&str>,
) -> Result<()> {
    let changed = connection.execute(
        "INSERT INTO observed_source_node(exchange_id,ordinal,node_id,native_item_id,payload,boundary)
         VALUES(?1,?2,?3,?4,?5,?6)
         ON CONFLICT(exchange_id,ordinal) DO UPDATE SET payload=excluded.payload,boundary=excluded.boundary
         WHERE observed_source_node.node_id=excluded.node_id
           AND observed_source_node.native_item_id IS excluded.native_item_id
           AND (observed_source_node.payload IS NOT excluded.payload
                OR observed_source_node.boundary IS NOT excluded.boundary)",
        params![exchange, i64::try_from(ordinal)?, id, item, payload, boundary],
    )?;
    if changed == 0 {
        let existing: bool = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM observed_source_node WHERE exchange_id=?1 AND ordinal=?2
              AND node_id=?3 AND native_item_id IS ?4 AND payload IS ?5 AND boundary IS ?6)",
            params![
                exchange,
                i64::try_from(ordinal)?,
                id,
                item,
                payload,
                boundary
            ],
            |row| row.get(0),
        )?;
        ensure!(
            existing,
            "observed source changed its original position or owner"
        );
    }
    Ok(())
}

pub(super) fn write_location(
    connection: &Connection,
    exchange: &str,
    item: &str,
    anchor: &str,
    kind: &str,
    group: usize,
    position: usize,
) -> Result<()> {
    let changed = connection.execute(
        "INSERT INTO observed_tool_location(exchange_id,item_id,anchor_node_id,kind,group_ordinal,item_ordinal)
         VALUES(?1,?2,?3,?4,?5,?6)
         ON CONFLICT(exchange_id,item_id) DO NOTHING",
        params![exchange, item, anchor, kind, i64::try_from(group)?, i64::try_from(position)?],
    )?;
    if changed == 0 {
        let existing: bool = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM observed_tool_location WHERE exchange_id=?1 AND item_id=?2
              AND anchor_node_id=?3 AND kind=?4 AND group_ordinal=?5 AND item_ordinal=?6)",
            params![
                exchange,
                item,
                anchor,
                kind,
                i64::try_from(group)?,
                i64::try_from(position)?
            ],
            |row| row.get(0),
        )?;
        ensure!(
            existing,
            "observed tool changed its original commentary placement"
        );
    }
    Ok(())
}

pub(super) fn predecessor(
    connection: &Connection,
    exchange: &str,
    count: usize,
) -> Result<Option<String>> {
    let prior: Option<(usize, String)> = connection.query_row(
        "SELECT ordinal,node_id FROM observed_source_node WHERE exchange_id=?1 ORDER BY ordinal DESC LIMIT 1",
        [exchange], |row| Ok((read_count(row, 0)?, row.get(1)?)),
    ).optional()?;
    ensure!(
        prior.as_ref().map_or(0, |(ordinal, _)| ordinal + 1) == count,
        "observed source tail disagrees with its committed count"
    );
    Ok(prior.map(|(_, id)| id))
}

pub(super) fn last_boundary(
    connection: &Connection,
    exchange: &str,
) -> Result<Option<(String, String)>> {
    Ok(connection.query_row(
        "SELECT node_id,boundary FROM observed_source_node WHERE exchange_id=?1 AND boundary IS NOT NULL
         ORDER BY ordinal DESC LIMIT 1",
        [exchange], |row| Ok((row.get(0)?, row.get(1)?)),
    ).optional()?)
}

pub(super) fn next_tool_position(
    connection: &Connection,
    exchange: &str,
    anchor: &str,
) -> Result<usize> {
    let previous: Option<usize> = connection.query_row(
        "SELECT item_ordinal FROM observed_tool_location WHERE exchange_id=?1 AND anchor_node_id=?2
         AND group_ordinal=0 ORDER BY item_ordinal DESC LIMIT 1",
        params![exchange, anchor], |row| read_count(row, 0),
    ).optional()?;
    previous.map_or(Ok(0), |previous| {
        previous
            .checked_add(1)
            .context("observed tool placement exhausted")
    })
}

pub(super) fn hydrate(
    connection: &Connection,
    exchange: &str,
    turn: &str,
    source_count: usize,
    header: &mut Value,
    mut tools: Map<String, Value>,
    mut executions: Map<String, Value>,
) -> Result<Vec<(String, Option<String>)>> {
    let mut source = connection.prepare(
        "SELECT source.ordinal,source.node_id,source.payload,source.boundary,item.kind,item.local_id
         FROM observed_source_node AS source LEFT JOIN observed_item_record AS item
          ON item.exchange_id=source.exchange_id AND item.item_id=source.native_item_id
         WHERE source.exchange_id=?1 ORDER BY source.ordinal",
    )?;
    let mut rows = source.query([exchange])?;
    let mut nodes = Vec::new();
    let mut boundaries = Vec::new();
    while let Some(row) = rows.next()? {
        ensure!(
            read_count::<usize>(row, 0)? == nodes.len(),
            "observed source order is discontinuous"
        );
        let id: String = row.get(1)?;
        let payload: Option<String> = row.get(2)?;
        let boundary = row.get(3)?;
        let node = if let Some(payload) = payload {
            let node: ExchangeNode = decode(&payload)?;
            ensure!(
                node.id() == id && !matches!(node, ExchangeNode::TurnContent { .. }),
                "observed non-native source disagrees with its durable identity"
            );
            crate::codec::to_value(&node)?
        } else {
            let item_kind: String = row.get(4)?;
            let local: String = row.get(5)?;
            ensure!(
                id == format!("{turn}:content:{local}"),
                "observed item source disagrees with its durable identity"
            );
            json!({"kind":"turn_content", "id":id, "turn_id":turn, "item":{"kind":item_kind,"id":local}})
        };
        nodes.push(node);
        boundaries.push((id, boundary));
    }
    ensure!(nodes.len() == source_count, "observed source count changed");
    header["node_list"] = Value::Array(nodes);

    let entries = header["entry"]
        .as_array_mut()
        .context("observed exchange has no commentary metadata")?;
    let mut by_commentary: std::collections::HashMap<String, usize> = entries
        .iter()
        .enumerate()
        .map(|(index, entry)| {
            Ok((
                entry["commentary"]["id"]
                    .as_str()
                    .context("missing commentary id")?
                    .to_owned(),
                index,
            ))
        })
        .collect::<Result<_>>()?;
    let mut placements = connection.prepare(
        "SELECT location.item_id,location.anchor_node_id,location.kind,location.group_ordinal,location.item_ordinal,item.local_id
         FROM observed_tool_location AS location JOIN observed_source_node AS source
          ON source.exchange_id=location.exchange_id AND source.node_id=location.anchor_node_id
         LEFT JOIN observed_item_record AS item
          ON item.exchange_id=source.exchange_id AND item.item_id=source.native_item_id
         WHERE location.exchange_id=?1 ORDER BY location.anchor_node_id,location.group_ordinal,location.item_ordinal",
    )?;
    let mut rows = placements.query([exchange])?;
    while let Some(row) = rows.next()? {
        let item: String = row.get(0)?;
        let anchor: String = row.get(1)?;
        let kind: String = row.get(2)?;
        let group: usize = read_count(row, 3)?;
        let position: usize = read_count(row, 4)?;
        let (id, source) = if kind == "initial" {
            (
                format!("{anchor}:initial"),
                json!({"kind":"initial", "anchor":anchor}),
            )
        } else {
            let message_id: String = row.get(5)?;
            (
                anchor,
                json!({"kind":"provider", "turn_id":turn, "message_id":message_id}),
            )
        };
        let &mut index = by_commentary.entry(id.clone()).or_insert_with(|| {
            let index = entries.len();
            entries.push(json!({"kind":"commentary", "commentary":{"id":id,"source":source,"tool":[],"check":[]}}));
            index
        });
        let groups = entries[index]["commentary"]["tool"]
            .as_array_mut()
            .context("missing observed commentary groups")?;
        if groups.len() == group {
            groups.push(json!({"turn_id":turn, "store":{"order":[], "item":{}, "execution":{}}}));
        }
        let store = &mut groups
            .get_mut(group)
            .context("observed tool group order is discontinuous")?["store"];
        let order = store["order"]
            .as_array_mut()
            .context("missing observed tool order")?;
        ensure!(
            position == order.len(),
            "observed group tool order is discontinuous"
        );
        order.push(json!(&item));
        store["item"][&item] = tools
            .remove(&item)
            .context("observed tool projection missing")?;
        store["execution"][&item] = executions
            .remove(&item)
            .context("observed tool execution missing")?;
    }
    ensure!(
        tools.is_empty() && executions.is_empty(),
        "observed tool has no original commentary"
    );
    Ok(boundaries)
}
