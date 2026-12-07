use std::collections::{BTreeMap, HashMap, HashSet};

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde_json::{Value, json};

use crate::exchange::{Exchange, ExchangeEntry, ExchangeNode, ToolClock};
use crate::session::{ContextRead, ContextReadKind, HarnessSession};
use crate::turn::{Turn, TurnItem};

pub(crate) enum ReadEvidence<'event> {
    Instruction(&'event forge_provider_api::InstructionRead),
    Skills(&'event [crate::skill::SkillRead]),
}

pub(crate) enum RetainedRead {
    Unresolved,
    Unchanged,
    Committed(CommittedReadRows),
}

/// Holds the exact durable append for the historical timeline owner.
pub(crate) struct CommittedReadRows {
    pub(crate) exchange_id: String,
    pub(crate) turn_id: String,
    pub(crate) turn_settled: bool,
    pub(crate) clock: ToolClock,
    pub(crate) predecessor: Option<String>,
    pub(crate) rows: Vec<ExchangeNode>,
    pub(crate) elapsed_ms: u64,
}

/// Read file observations in timeline order from the normalized source chain and frozen fork entries.
pub(super) fn context_reads(connection: &Connection, session_id: &str) -> Result<Vec<ContextRead>> {
    let mut statement = connection.prepare_cached(
        "WITH RECURSIVE
         visible(exchange_id, ordinal, first_node) AS (
             SELECT exchange.id, exchange.ordinal, source.first_node
             FROM exchange_record AS exchange
             JOIN exchange_source_order AS source ON source.exchange_id = exchange.id
             WHERE exchange.session_id = ?1 AND exchange.agent_id = ?2
               AND coalesce(json_extract(exchange.payload, '$.disposition'), 'current') = 'current'
         ),
         source_order(exchange_id, ordinal, node_id, position) AS (
             SELECT exchange_id, ordinal, first_node, 0 FROM visible WHERE first_node IS NOT NULL
             UNION ALL
             SELECT ordered.exchange_id, ordered.ordinal, node.next_node, ordered.position + 1
             FROM source_order AS ordered
             JOIN exchange_source_node AS node
               ON node.exchange_id = ordered.exchange_id AND node.node_id = ordered.node_id
             WHERE node.next_node IS NOT NULL
         ),
         read_nodes AS (
             SELECT 0 AS own, fork.ordinal AS exchange_order, node.key AS position,
                    json_extract(fork.payload, '$.entry.exchange.ordinal') AS exchange_ordinal,
                    node.value AS payload,
                    (SELECT json_extract(turn.value, '$.provider.turn_id')
                     FROM json_each(fork.payload, '$.entry.exchange.turn') AS turn
                     WHERE json_extract(turn.value, '$.id') = json_extract(node.value, '$.turn_id'))
                       AS native_turn
             FROM fork_history_record AS fork
             JOIN json_each(fork.payload, '$.entry.exchange.node_list') AS node
             WHERE fork.session_id = ?1 AND json_extract(fork.payload, '$.entry.kind') = 'exchange'
               AND coalesce(json_extract(fork.payload, '$.entry.exchange.disposition'), 'current') = 'current'
             UNION ALL
             SELECT 1, ordered.ordinal, ordered.position, ordered.ordinal, node.payload, turn.native_turn
             FROM source_order AS ordered
             JOIN exchange_source_node AS node
               ON node.exchange_id = ordered.exchange_id AND node.node_id = ordered.node_id
             LEFT JOIN exchange_turn_address AS turn
               ON turn.exchange_id = ordered.exchange_id
              AND turn.turn_id = json_extract(node.payload, '$.turn_id')
             WHERE node.kind = 'source'
         )
         SELECT exchange_ordinal, payload, native_turn FROM read_nodes
         WHERE json_extract(payload, '$.kind') IN ('instruction_read', 'skill_read')
         ORDER BY own, exchange_order, position",
    )?;
    let primary = HarnessSession::primary_agent_id(session_id);
    let mut rows = statement.query(params![session_id, primary])?;
    let mut latest = BTreeMap::new();
    while let Some(row) = rows.next()? {
        let payload: String = row.get(1)?;
        let (kind, label, path, local_turn) = match super::decode(&payload)? {
            ExchangeNode::InstructionRead { read, turn_id, .. } => (
                ContextReadKind::Instruction,
                read.file_name,
                read.path,
                turn_id,
            ),
            ExchangeNode::SkillRead { read, turn_id, .. } => {
                (ContextReadKind::Skill, read.name, read.path, turn_id)
            }
            _ => unreachable!("query selects only read nodes"),
        };
        let turn_id = row
            .get::<_, Option<String>>(2)?
            .filter(|id| !id.is_empty())
            .unwrap_or(local_turn);
        latest.insert(
            (kind, path.clone()),
            ContextRead {
                kind,
                label,
                path,
                exchange_ordinal: u64::try_from(row.get::<_, i64>(0)?)?,
                turn_id,
            },
        );
    }
    Ok(latest.into_values().collect())
}

/// Initialize the native item order, source chain, and durable tool ownership.
pub(super) fn initialize(connection: &Connection) -> Result<()> {
    connection.execute_batch(
        "CREATE TABLE exchange_turn_item (
            exchange_id TEXT NOT NULL, turn_id TEXT NOT NULL, native_id TEXT NOT NULL,
            ordinal INTEGER NOT NULL CHECK(ordinal >= 0),
            kind TEXT NOT NULL CHECK(kind IN ('message','tool')), local_id TEXT NOT NULL,
            PRIMARY KEY(exchange_id,turn_id,native_id),
            UNIQUE(exchange_id,turn_id,ordinal), UNIQUE(exchange_id,turn_id,kind,local_id),
            FOREIGN KEY(exchange_id,turn_id) REFERENCES exchange_turn_address(exchange_id,turn_id) ON DELETE CASCADE
        );
        CREATE TABLE exchange_source_order (
            exchange_id TEXT PRIMARY KEY NOT NULL REFERENCES exchange_record(id) ON DELETE CASCADE,
            first_node TEXT, last_node TEXT, revision INTEGER NOT NULL CHECK(revision >= 0),
            CHECK((first_node IS NULL) = (last_node IS NULL))
        );
        CREATE TABLE exchange_source_node (
            exchange_id TEXT NOT NULL REFERENCES exchange_record(id) ON DELETE CASCADE,
            node_id TEXT NOT NULL, next_node TEXT,
            kind TEXT NOT NULL CHECK(kind IN ('item','source','question_withdrawn','compaction')),
            turn_id TEXT, native_id TEXT, payload TEXT, related_id TEXT, related_thread TEXT,
            PRIMARY KEY(exchange_id,node_id),
            CHECK((kind='item' AND turn_id IS NOT NULL AND native_id IS NOT NULL AND payload IS NULL)
               OR (kind<>'item' AND turn_id IS NULL AND native_id IS NULL AND payload IS NOT NULL)),
            CHECK((kind='compaction' AND related_id IS NOT NULL AND related_thread IS NOT NULL)
               OR (kind<>'compaction' AND related_id IS NULL AND related_thread IS NULL)),
            FOREIGN KEY(exchange_id,turn_id,native_id)
                REFERENCES exchange_turn_item(exchange_id,turn_id,native_id) DEFERRABLE INITIALLY DEFERRED
        );
        CREATE INDEX exchange_source_previous ON exchange_source_node(exchange_id,next_node);
        CREATE INDEX exchange_source_compaction ON exchange_source_node(related_thread,related_id,exchange_id)
            WHERE kind='compaction';
        CREATE INDEX exchange_source_withdrawal ON exchange_source_node(exchange_id,node_id) WHERE kind='question_withdrawn';
        CREATE TABLE exchange_tool_location (
            exchange_id TEXT NOT NULL, turn_id TEXT NOT NULL, tool_id TEXT NOT NULL,
            commentary_id TEXT NOT NULL,
            group_ordinal INTEGER NOT NULL CHECK(group_ordinal >= 0),
            item_ordinal INTEGER NOT NULL CHECK(item_ordinal >= 0),
            PRIMARY KEY(exchange_id,turn_id,tool_id),
            UNIQUE(exchange_id,commentary_id,group_ordinal,item_ordinal),
            FOREIGN KEY(exchange_id,turn_id,tool_id)
                REFERENCES tool_output_owner(exchange_id,turn_id,tool_id) ON DELETE CASCADE
        );",
    )?;
    Ok(())
}

struct TurnItemIdentity<'item> {
    kind: &'static str,
    local: &'item str,
    native: &'item str,
}

fn item_identity<'item>(
    turn: &'item Turn,
    item: &'item TurnItem,
) -> Result<TurnItemIdentity<'item>> {
    Ok(match item {
        TurnItem::Message { id } => TurnItemIdentity {
            kind: "message",
            local: id,
            native: turn
                .message(id)
                .context("turn item has no admitted message")?
                .provider_id()
                .as_str(),
        },
        TurnItem::Tool { id } => TurnItemIdentity {
            kind: "tool",
            local: id,
            native: id,
        },
    })
}

struct SourceNode<'node> {
    id: &'node str,
    kind: &'static str,
    native: Option<(&'node str, &'node str)>,
    payload: Option<String>,
    compaction: Option<(&'node str, &'node str)>,
}

fn source_node<'node>(
    exchange: &'node Exchange,
    node: &'node ExchangeNode,
) -> Result<SourceNode<'node>> {
    let (kind, native, compaction) = match node {
        ExchangeNode::TurnContent { turn_id, item, .. } => {
            let turn = exchange
                .turn_by_id(turn_id)
                .context("source item has no turn")?;
            (
                "item",
                Some((turn_id.as_str(), item_identity(turn, item)?.native)),
                None,
            )
        }
        ExchangeNode::QuestionWithdrawn { .. } => ("question_withdrawn", None, None),
        ExchangeNode::Compaction { compaction, .. } => (
            "compaction",
            None,
            Some((compaction.id.as_str(), compaction.thread_id.as_str())),
        ),
        _ => ("source", None, None),
    };
    Ok(SourceNode {
        id: node.id(),
        kind,
        native,
        payload: if native.is_none() {
            Some(super::encode(node)?)
        } else {
            None
        },
        compaction,
    })
}

fn write_node(
    connection: &Connection,
    exchange: &str,
    node: SourceNode<'_>,
    next: Option<&str>,
) -> Result<bool> {
    let (turn, item) = node.native.unzip();
    let (related, thread) = node.compaction.unzip();
    let written = connection.execute(
        "INSERT INTO exchange_source_node VALUES(?1,?2,?3,?4,?5,?6,?7,?8,?9)
         ON CONFLICT(exchange_id,node_id) DO UPDATE SET next_node=excluded.next_node,
             kind=excluded.kind,turn_id=excluded.turn_id,native_id=excluded.native_id,payload=excluded.payload,
             related_id=excluded.related_id,related_thread=excluded.related_thread
         WHERE next_node IS NOT excluded.next_node OR kind IS NOT excluded.kind
            OR turn_id IS NOT excluded.turn_id OR native_id IS NOT excluded.native_id
            OR payload IS NOT excluded.payload OR related_id IS NOT excluded.related_id
            OR related_thread IS NOT excluded.related_thread",
        params![exchange, node.id, next, node.kind, turn, item, node.payload, related, thread],
    )?;
    Ok(written != 0)
}

/// Read question withdrawals owned by the source chain, without loading exchange content.
pub(super) fn withdrawals(connection: &Connection, exchange: &str) -> Result<Vec<Value>> {
    let mut statement = connection.prepare_cached(
        "SELECT payload FROM exchange_source_node WHERE exchange_id=?1 AND kind='question_withdrawn' ORDER BY node_id",
    )?;
    let mut withdrawals = Vec::new();
    for payload in statement.query_map([exchange], |row| row.get::<_, String>(0))? {
        withdrawals.push(super::decode(&payload?)?);
    }
    Ok(withdrawals)
}

/// Reconcile canonical source and turn order during a full structural write.
pub(super) fn synchronize(connection: &Connection, exchange: &Exchange) -> Result<()> {
    let mut changed = synchronize_items(connection, exchange)?;

    // Durable question retirement can have appended a withdrawal outside the foreground owner.
    let mut retained = withdrawals(connection, &exchange.id)?
        .into_iter()
        .map(crate::codec::from_value::<ExchangeNode>)
        .collect::<std::result::Result<Vec<_>, _>>()?;
    if !retained.is_empty() {
        let known: HashSet<_> = exchange.node_list.iter().map(ExchangeNode::id).collect();
        retained.retain(|node| !known.contains(node.id()));
    }
    let mut previous = connection
        .prepare_cached("SELECT node_id,next_node FROM exchange_source_node WHERE exchange_id=?1")?
        .query_map([&exchange.id], |row| {
            Ok((row.get::<_, String>(0)?, row.get::<_, Option<String>>(1)?))
        })?
        .collect::<rusqlite::Result<HashMap<_, _>>>()?;
    if retained.len() > 1 {
        let (first, _) = ends(connection, &exchange.id)?;
        let mut rank = HashMap::new();
        let mut next = first.as_deref();
        while let Some(id) = next {
            let position = rank.len();
            ensure!(
                rank.insert(id, position).is_none(),
                "stored source order is cyclic"
            );
            next = previous
                .get(id)
                .context("stored source order is broken")?
                .as_deref();
        }
        ensure!(
            retained.iter().all(|node| rank.contains_key(node.id())),
            "withdrawal is unreachable in source order"
        );
        retained.sort_by_key(|node| rank[node.id()]);
    }
    let mut nodes = exchange
        .node_list
        .iter()
        .filter(|node| !node.is_derived())
        .chain(&retained)
        .peekable();
    let first = nodes.peek().map(|node| node.id());
    let mut last = None;
    while let Some(node) = nodes.next() {
        previous.remove(node.id());
        changed |= write_node(
            connection,
            &exchange.id,
            source_node(exchange, node)?,
            nodes.peek().map(|node| node.id()),
        )?;
        last = Some(node.id());
    }
    for id in previous.into_keys() {
        connection.execute(
            "DELETE FROM exchange_source_node WHERE exchange_id=?1 AND node_id=?2",
            params![exchange.id, id],
        )?;
        changed = true;
    }
    changed |= synchronize_tool_locations(connection, exchange)?;
    connection.execute(
        "INSERT INTO exchange_source_order VALUES(?1,?2,?3,0)
         ON CONFLICT(exchange_id) DO UPDATE SET first_node=excluded.first_node,last_node=excluded.last_node,revision=revision+1
         WHERE ?4 OR first_node IS NOT excluded.first_node OR last_node IS NOT excluded.last_node",
        params![exchange.id, first, last, changed],
    )?;
    Ok(())
}

fn synchronize_items(connection: &Connection, exchange: &Exchange) -> Result<bool> {
    let mut changed = false;
    for turn in &exchange.turn {
        let mut previous = connection.prepare_cached(
            "SELECT native_id,ordinal,kind,local_id FROM exchange_turn_item WHERE exchange_id=?1 AND turn_id=?2",
        )?.query_map(params![exchange.id, turn.id()], |row| {
            Ok((row.get::<_, String>(0)?, (row.get::<_, i64>(1)?, row.get::<_, String>(2)?, row.get::<_, String>(3)?)))
        })?.collect::<rusqlite::Result<HashMap<_, _>>>()?;
        let mut inserts = Vec::new();
        for (position, item) in turn.items().iter().enumerate() {
            let item = item_identity(turn, item)?;
            let ordinal = i64::try_from(position)?;
            if previous.get(item.native).is_some_and(|stored| {
                stored.0 == ordinal && stored.1 == item.kind && stored.2 == item.local
            }) {
                previous.remove(item.native);
            } else {
                inserts.push((item, ordinal));
            }
        }
        changed |= !previous.is_empty() || !inserts.is_empty();
        for native in previous.into_keys() {
            connection.execute("DELETE FROM exchange_turn_item WHERE exchange_id=?1 AND turn_id=?2 AND native_id=?3", params![exchange.id, turn.id(), native])?;
        }
        for (item, ordinal) in inserts {
            insert_item(connection, &exchange.id, turn.id(), item, ordinal)?;
        }
    }
    Ok(changed)
}

fn insert_item(
    connection: &Connection,
    exchange: &str,
    turn: &str,
    item: TurnItemIdentity<'_>,
    ordinal: i64,
) -> Result<()> {
    connection.execute(
        "INSERT INTO exchange_turn_item VALUES(?1,?2,?3,?4,?5,?6)",
        params![exchange, turn, item.native, ordinal, item.kind, item.local],
    )?;
    Ok(())
}

/// Verify the original running provider turn and get its next durable item ordinal.
pub(super) fn next_native_item_ordinal(
    connection: &Connection,
    exchange: &Exchange,
    turn: &Turn,
) -> Result<i64> {
    let address = turn.provider();
    connection
        .query_row(
            "SELECT (SELECT coalesce(max(item.ordinal)+1,0) FROM exchange_turn_item AS item
                 WHERE item.exchange_id=owner.exchange_id AND item.turn_id=owner.turn_id)
         FROM exchange_turn_address AS owner
         WHERE exchange_id=?1 AND turn_id=?2 AND session_id=?3 AND agent_id=?4 AND settled=0
           AND invocation_thread=?5 AND invocation_exchange=?6 AND invocation_turn=?7
           AND native_thread=?8 AND native_turn=?9",
            params![
                exchange.id,
                turn.id(),
                exchange.session_id,
                exchange.agent_id,
                address.scope.thread_id.as_str(),
                address.scope.exchange_id.as_str(),
                address.scope.turn_id.as_str(),
                address.thread_id.as_str(),
                address.turn_id.as_str(),
            ],
            |row| row.get(0),
        )
        .context("native item has no original running durable turn")
}

/// Admit a native message to its turn even when it has no source node.
pub(super) fn insert_native_message(
    connection: &Connection,
    exchange: &Exchange,
    turn: &Turn,
    message: &crate::turn::Message,
    ordinal: i64,
) -> Result<()> {
    let position = turn
        .items()
        .len()
        .checked_sub(1)
        .context("admitted turn has no item")?;
    let item = item_identity(turn, &turn.items()[position])?;
    ensure!(
        i64::try_from(position)? == ordinal
            && item.local == message.id()
            && item.native == message.provider_id().as_str(),
        "message admission disagrees with its turn predecessor"
    );
    insert_item(connection, &exchange.id, turn.id(), item, ordinal)?;
    let message_position = turn
        .messages()
        .len()
        .checked_sub(1)
        .context("admitted turn has no message")?;
    super::history_message::insert_admitted(
        connection,
        exchange,
        turn.id(),
        message_position,
        message,
    )
}

fn synchronize_tool_locations(connection: &Connection, exchange: &Exchange) -> Result<bool> {
    let mut changed = false;
    for entry in exchange.entry.iter() {
        let ExchangeEntry::Commentary { commentary } = entry else {
            continue;
        };
        for (group_ordinal, group) in commentary.tool.iter().enumerate() {
            for (item_ordinal, item) in group.store.item_order().iter().enumerate() {
                changed |= write_tool_location(
                    connection,
                    &exchange.id,
                    &group.turn_id,
                    item.as_str(),
                    &commentary.id,
                    group_ordinal,
                    item_ordinal,
                )?;
            }
        }
    }
    Ok(changed)
}

fn write_tool_location(
    connection: &Connection,
    exchange: &str,
    turn: &str,
    item: &str,
    owner: &str,
    group: usize,
    position: usize,
) -> Result<bool> {
    let written = connection.execute(
        "INSERT INTO exchange_tool_location VALUES(?1,?2,?3,?4,?5,?6)
         ON CONFLICT(exchange_id,turn_id,tool_id) DO UPDATE SET commentary_id=excluded.commentary_id,
             group_ordinal=excluded.group_ordinal,item_ordinal=excluded.item_ordinal
         WHERE commentary_id<>excluded.commentary_id OR group_ordinal<>excluded.group_ordinal
             OR item_ordinal<>excluded.item_ordinal",
        params![exchange, turn, item, owner, i64::try_from(group)?, i64::try_from(position)?],
    )?;
    Ok(written != 0)
}

/// Restore source and item references before loading the addressed bodies.
pub(super) fn hydrate(connection: &Connection, exchange: &mut Value) -> Result<()> {
    let object = exchange
        .as_object_mut()
        .context("exchange history is not an object")?;
    let Some(format) = object.remove("order_format") else {
        return Ok(());
    };
    ensure!(format == 1, "incompatible durable history order format");
    let id = object["id"]
        .as_str()
        .context("exchange history has no identity")?
        .to_owned();
    let mut item_refs = HashMap::new();
    let mut items = connection.prepare_cached(
        "SELECT item.native_id,item.ordinal,item.kind,item.local_id,message.item_id,tool.tool_id
         FROM exchange_turn_item AS item
         LEFT JOIN exchange_message AS message ON item.kind='message' AND message.exchange_id=item.exchange_id
             AND message.turn_id=item.turn_id AND message.message_id=item.local_id
         LEFT JOIN tool_output_owner AS tool ON item.kind='tool' AND tool.exchange_id=item.exchange_id
             AND tool.turn_id=item.turn_id AND tool.tool_id=item.local_id
         WHERE item.exchange_id=?1 AND item.turn_id=?2 ORDER BY item.ordinal",
    )?;
    for turn in object
        .get_mut("turn")
        .and_then(Value::as_array_mut)
        .into_iter()
        .flatten()
    {
        let turn_id = turn["id"]
            .as_str()
            .context("stored turn has no identity")?
            .to_owned();
        let mut order = Vec::new();
        let mut rows = items.query(params![id, turn_id])?;
        while let Some(row) = rows.next()? {
            ensure!(
                row.get::<_, i64>(1)? == i64::try_from(order.len())?,
                "stored native item order is discontinuous"
            );
            let native: String = row.get(0)?;
            let kind: String = row.get(2)?;
            let local: String = row.get(3)?;
            let owner: Option<String> = row.get(if kind == "message" { 4 } else { 5 })?;
            ensure!(
                owner.as_deref() == Some(native.as_str()),
                "stored native item has no matching body"
            );
            let item = json!({"kind":kind,"id":local});
            item_refs.insert((turn_id.clone(), native), item.clone());
            order.push(item);
        }
        turn["item"] = Value::Array(order);
    }
    let nodes = hydrate_nodes(connection, &id, item_refs)?;
    hydrate_tool_locations(connection, &id, &nodes, object)?;
    object.insert("node_list".into(), Value::Array(nodes));
    Ok(())
}

fn hydrate_nodes(
    connection: &Connection,
    exchange: &str,
    mut item_refs: HashMap<(String, String), Value>,
) -> Result<Vec<Value>> {
    let (mut next, last) = ends(connection, exchange)?;
    let mut statement = connection.prepare_cached(
        "SELECT node_id,next_node,kind,turn_id,native_id,payload,related_id,related_thread
         FROM exchange_source_node WHERE exchange_id=?1",
    )?;
    let mut rows = statement.query([exchange])?;
    let mut sources = HashMap::new();
    while let Some(row) = rows.next()? {
        let id: String = row.get(0)?;
        let next: Option<String> = row.get(1)?;
        let kind: String = row.get(2)?;
        let node = if kind == "item" {
            let turn: String = row.get(3)?;
            let native: String = row.get(4)?;
            let item = item_refs
                .remove(&(turn.clone(), native))
                .context("source references a missing or repeated native item")?;
            json!({"kind":"turn_content","id":id,"turn_id":turn,"item":item})
        } else {
            let payload: String = row.get(5)?;
            let node: ExchangeNode = super::decode(&payload)?;
            ensure!(
                node.id() == id && !node.is_derived(),
                "stored source node identity or kind changed"
            );
            match &node {
                ExchangeNode::Compaction { compaction, .. } => ensure!(
                    kind == "compaction"
                        && row.get::<_, String>(6)? == compaction.id
                        && row.get::<_, String>(7)? == compaction.thread_id,
                    "stored compaction source index disagrees with its payload"
                ),
                ExchangeNode::QuestionWithdrawn { .. } => ensure!(
                    kind == "question_withdrawn",
                    "stored withdrawal has the wrong source kind"
                ),
                ExchangeNode::TurnContent { .. } => {
                    anyhow::bail!("stored native source has an inline payload")
                }
                _ => ensure!(
                    kind == "source",
                    "stored source kind disagrees with its payload"
                ),
            }
            crate::codec::to_value(&node)?
        };
        sources.insert(id, (next, node));
    }
    let mut nodes = Vec::with_capacity(sources.len());
    while let Some(id) = next {
        let (following, node) = sources
            .remove(&id)
            .context("stored source order is broken or cyclic")?;
        if following.is_none() {
            ensure!(
                last.as_deref() == Some(id.as_str()),
                "stored source tail disagrees with its order"
            );
        }
        nodes.push(node);
        next = following;
    }
    ensure!(
        sources.is_empty(),
        "stored source order has unreachable nodes"
    );
    Ok(nodes)
}

fn ends(connection: &Connection, exchange: &str) -> Result<(Option<String>, Option<String>)> {
    connection
        .query_row(
            "SELECT first_node,last_node FROM exchange_source_order WHERE exchange_id=?1",
            [exchange],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .context("exchange has no durable source order")
}

fn append_node(
    connection: &Connection,
    exchange: &str,
    node: SourceNode<'_>,
    predecessor: Option<&str>,
) -> Result<()> {
    let (turn, item) = node.native.unzip();
    let (related, thread) = node.compaction.unzip();
    connection.execute(
        "INSERT INTO exchange_source_node VALUES(?1,?2,NULL,?3,?4,?5,?6,?7,?8)",
        params![
            exchange,
            node.id,
            node.kind,
            turn,
            item,
            node.payload,
            related,
            thread
        ],
    )?;
    if let Some(previous) = predecessor {
        let updated = connection.execute(
            "UPDATE exchange_source_node SET next_node=?3 WHERE exchange_id=?1 AND node_id=?2 AND next_node IS NULL",
            params![exchange, previous, node.id],
        )?;
        ensure!(updated == 1, "source predecessor already has a successor");
    }
    let updated = connection.execute(
        "UPDATE exchange_source_order SET first_node=coalesce(first_node,?2),last_node=?2,revision=revision+1
         WHERE exchange_id=?1 AND last_node IS ?3",
        params![exchange, node.id, predecessor],
    )?;
    ensure!(
        updated == 1,
        "source append disagrees with the durable tail"
    );
    Ok(())
}

/// Append a source item at the exact predecessor already committed to history.
pub(super) fn append_exchange_source(
    connection: &Connection,
    exchange: &Exchange,
    node: &ExchangeNode,
    predecessor: Option<&str>,
) -> Result<()> {
    append_node(
        connection,
        &exchange.id,
        source_node(exchange, node)?,
        predecessor,
    )
}

pub(super) fn advance_observed_elapsed(
    connection: &Connection,
    exchange_id: &str,
    elapsed_ms: u64,
) -> Result<()> {
    let updated = connection.execute(
        "UPDATE exchange_tool_timing
         SET payload=json_set(payload,'$.observed_elapsed_ms',max(json_extract(payload,'$.observed_elapsed_ms'),?2))
         WHERE exchange_id=?1 AND json_type(payload,'$.observed_elapsed_ms')='integer'
           AND json_extract(payload,'$.observed_elapsed_ms')>=0",
        params![exchange_id, i64::try_from(elapsed_ms)?],
    )?;
    ensure!(updated == 1, "exchange has no valid durable timing");
    Ok(())
}

/// Append the first observed compaction after the admitted exchange's current source tail.
pub(super) fn append_compaction(
    connection: &Connection,
    exchange: &str,
    compaction: crate::provider::Compaction,
    now_ms: i64,
) -> Result<(ExchangeNode, Option<String>)> {
    let (_, tail) = ends(connection, exchange)?;
    let node = ExchangeNode::observed_compaction(exchange, compaction, now_ms);
    let ExchangeNode::Compaction { id, compaction } = &node else {
        unreachable!("created a compaction source node");
    };
    append_node(
        connection,
        exchange,
        SourceNode {
            id,
            kind: "compaction",
            native: None,
            payload: Some(super::encode(&node)?),
            compaction: Some((&compaction.id, &compaction.thread_id)),
        },
        tail.as_deref(),
    )?;
    Ok((node, tail))
}

/// Append an externally retired question after its current durable source predecessor.
pub(super) fn append_withdrawal(
    connection: &Connection,
    exchange: &str,
    id: &str,
    withdrawal: &Value,
) -> Result<()> {
    let existing = connection.query_row(
        "SELECT 1 FROM exchange_source_node WHERE exchange_id=?1 AND node_id=?2 AND kind='question_withdrawn'",
        params![exchange, id],
        |row| row.get::<_, i64>(0),
    ).optional()?;
    if existing.is_none() {
        let (_, tail) = ends(connection, exchange)?;
        append_node(
            connection,
            exchange,
            SourceNode {
                id,
                kind: "question_withdrawn",
                native: None,
                payload: Some(super::encode(withdrawal)?),
                compaction: None,
            },
            tail.as_deref(),
        )?;
    }
    Ok(())
}

/// Commit a tail delegation under its already stored parent, or defer a structural save.
pub(super) fn append_delegation<'exchange>(
    connection: &Connection,
    parent: &'exchange Exchange,
    task: &crate::agent::AgentTask,
) -> Result<Option<&'exchange crate::agent::Delegation>> {
    let count = parent.source_node_count();
    let Some(node @ ExchangeNode::AgentReference { agent: delegation }) = count
        .checked_sub(1)
        .and_then(|index| parent.source_node(index))
    else {
        return Ok(None);
    };
    if delegation.child_agent_id != task.agent_id || delegation.child_exchange_id != task.id {
        return Ok(None);
    }
    let tail: Option<Option<String>> = connection
        .query_row(
            "SELECT source.last_node FROM exchange_source_order AS source
         JOIN exchange_record AS owner ON owner.id=source.exchange_id
         WHERE owner.id=?1 AND owner.session_id=?2 AND owner.agent_id=?3",
            params![parent.id, parent.session_id, parent.agent_id],
            |row| row.get(0),
        )
        .optional()?;
    let Some(tail) = tail else {
        return Ok(None);
    };
    let source = source_node(parent, node)?;
    if tail.as_deref() == Some(node.id()) {
        let payload: String = connection.query_row(
            "SELECT payload FROM exchange_source_node WHERE exchange_id=?1 AND node_id=?2 AND kind='source'",
            params![parent.id, node.id()],
            |row| row.get(0),
        )?;
        ensure!(
            source.payload.as_deref() == Some(payload.as_str()),
            "delegation admission conflicts with its durable predecessor"
        );
        return Ok(Some(delegation));
    }
    let predecessor = count
        .checked_sub(2)
        .and_then(|index| parent.source_node(index))
        .map(ExchangeNode::id);
    if tail.as_deref() != predecessor {
        return Ok(None);
    }
    append_node(connection, &parent.id, source, predecessor)?;
    Ok(Some(delegation))
}

enum Admission<'item> {
    Message(&'item crate::turn::Message),
    Tool {
        projection: &'item crate::turn::ToolCall,
        execution: &'item crate::turn::ToolExecution,
        owner: &'item str,
        group: usize,
        position: usize,
    },
}

impl super::SqliteStore {
    /// Resolve the original read owner and append only its new source rows.
    pub(crate) fn save_retained_read_rows(
        &mut self,
        session_id: &str,
        address: &crate::provider::TurnAddress,
        evidence: ReadEvidence<'_>,
        settled_only: bool,
        now_ms: i64,
    ) -> Result<RetainedRead> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
            return Err(failure.into());
        }
        if self.uses_event_history() {
            return self.save_event_retained_read_rows(
                session_id,
                address,
                evidence,
                settled_only,
                now_ms,
            );
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let Some(owner) =
            super::history_turn_metadata::load_owner(&transaction, session_id, address)?
        else {
            return Ok(RetainedRead::Unchanged);
        };
        if owner.exchange_id != address.scope.exchange_id.as_str()
            || (settled_only && !owner.settled)
        {
            return Ok(RetainedRead::Unresolved);
        }
        let instruction = matches!(&evidence, ReadEvidence::Instruction(_));
        let candidates: Vec<_> = match evidence {
            ReadEvidence::Instruction(read) => {
                let native_completed: bool = transaction.query_row(
                    "SELECT coalesce(json_type(payload,'$.completed'),'null') <> 'null'
                     FROM exchange_turn_header WHERE exchange_id=?1 AND turn_id=?2",
                    params![owner.exchange_id, owner.turn_id],
                    |row| row.get(0),
                )?;
                ensure!(
                    !native_completed,
                    "completed turn rejects instruction reads"
                );
                vec![ExchangeNode::instruction_read(&owner.turn_id, read.clone())]
            }
            ReadEvidence::Skills(reads) => reads
                .iter()
                .cloned()
                .map(|read| ExchangeNode::skill_read(&owner.turn_id, read))
                .collect(),
        };
        let (_, predecessor) = ends(&transaction, &owner.exchange_id)?;
        let mut rows: Vec<ExchangeNode> = Vec::new();
        for node in candidates {
            let exists: bool = transaction.query_row(
                "SELECT EXISTS(SELECT 1 FROM exchange_source_node WHERE exchange_id=?1 AND node_id=?2)",
                params![owner.exchange_id, node.id()],
                |row| row.get(0),
            )?;
            if exists {
                continue;
            }
            let previous = rows.last().map(ExchangeNode::id).or(predecessor.as_deref());
            append_node(
                &transaction,
                &owner.exchange_id,
                SourceNode {
                    id: node.id(),
                    kind: "source",
                    native: None,
                    payload: Some(super::encode(&node)?),
                    compaction: None,
                },
                previous,
            )?;
            rows.push(node);
        }
        if instruction && rows.is_empty() {
            return Ok(RetainedRead::Unchanged);
        }
        let clock: ToolClock =
            super::decode(owner.clock.as_deref().context("read owner has no clock")?)?;
        let elapsed_ms = clock.elapsed(now_ms);
        advance_observed_elapsed(&transaction, &owner.exchange_id, elapsed_ms)?;
        transaction.commit()?;
        Ok(RetainedRead::Committed(CommittedReadRows {
            exchange_id: owner.exchange_id,
            turn_id: owner.turn_id,
            turn_settled: owner.settled,
            clock,
            predecessor,
            rows,
            elapsed_ms,
        }))
    }

    /// Append accepted reads after their committed source predecessor and advance elapsed time.
    pub(crate) fn save_addressed_read_rows(
        &mut self,
        exchange: &Exchange,
        address: &crate::provider::TurnAddress,
        source_start: usize,
    ) -> Result<bool> {
        let turn = exchange
            .turn_by_address(address)
            .context("accepted read has no original turn")?;
        let source_end = exchange.source_node_count();
        if source_start > source_end {
            return Ok(false);
        }
        let predecessor = source_start
            .checked_sub(1)
            .and_then(|position| exchange.source_node(position));
        let rows = (source_start..source_end)
            .map(|position| exchange.source_node(position).expect("indexed read row"));
        if rows.clone().any(|node| {
            !matches!(node,
            ExchangeNode::InstructionRead { turn_id, .. } | ExchangeNode::SkillRead { turn_id, .. }
                if turn_id == turn.id())
        }) {
            return Ok(false);
        }
        if self.uses_event_history() {
            return self.save_event_read_rows(exchange, address, predecessor, rows);
        }
        let mut previous = predecessor.map(ExchangeNode::id);

        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let tail: Option<String> = transaction.query_row(
            "SELECT source.last_node
             FROM exchange_turn_address AS owner
             JOIN exchange_record AS exchange ON exchange.id=owner.exchange_id
                 AND exchange.session_id=owner.session_id AND exchange.agent_id=owner.agent_id
             JOIN exchange_source_order AS source ON source.exchange_id=owner.exchange_id
             WHERE owner.exchange_id=?1 AND owner.turn_id=?2 AND owner.session_id=?3 AND owner.agent_id=?4
               AND owner.invocation_thread=?5 AND owner.invocation_exchange=?6 AND owner.invocation_turn=?7
               AND owner.native_thread=?8 AND owner.native_turn=?9",
            params![
                exchange.id, turn.id(), exchange.session_id, exchange.agent_id,
                address.scope.thread_id.as_str(), address.scope.exchange_id.as_str(),
                address.scope.turn_id.as_str(), address.thread_id.as_str(), address.turn_id.as_str(),
            ],
            |row| row.get(0),
        ).context("accepted read has no durable turn owner")?;
        ensure!(
            tail.as_deref() == previous,
            "read append disagrees with the durable source tail"
        );
        for node in rows {
            append_exchange_source(&transaction, exchange, node, previous)?;
            previous = Some(node.id());
        }
        advance_observed_elapsed(
            &transaction,
            &exchange.id,
            exchange.metrics.observed_elapsed_ms,
        )?;
        transaction.commit()?;
        Ok(true)
    }

    /// Commit a new native item, its source link, and its stream under the admitted turn.
    pub(crate) fn save_addressed_item_admission(
        &mut self,
        exchange: &Exchange,
        message: Option<&crate::exchange::MessageUpdate>,
        tool: Option<&crate::exchange::ToolLifecycleUpdate>,
    ) -> Result<bool> {
        self.save_item_admission(exchange, message, tool, None)
    }

    /// Commit a newly admitted tool and its first checklist attribution together.
    pub(crate) fn save_checklist_tool_admission(
        &mut self,
        exchange: &Exchange,
        tool: &crate::exchange::ToolLifecycleUpdate,
        attribution: &crate::exchange::ChecklistAttribution,
    ) -> Result<bool> {
        ensure!(
            tool.call == attribution.call,
            "checklist attribution changed tool owner"
        );
        self.save_item_admission(exchange, None, Some(tool), Some(attribution))
    }

    fn save_item_admission(
        &mut self,
        exchange: &Exchange,
        message: Option<&crate::exchange::MessageUpdate>,
        tool: Option<&crate::exchange::ToolLifecycleUpdate>,
        checklist: Option<&crate::exchange::ChecklistAttribution>,
    ) -> Result<bool> {
        let (address, native) = match (message, tool) {
            (Some(update @ crate::exchange::MessageUpdate::Started(_)), None) => update.address(),
            (None, Some(update)) if !update.updates_existing_tool() => {
                (&update.call.turn, &update.call.item_id)
            }
            _ => return Ok(false),
        };
        let turn = exchange
            .turn_by_address(address)
            .context("admitted item has no original turn")?;
        let Some(position) = turn.items().len().checked_sub(1) else {
            return Ok(false);
        };
        let item = item_identity(turn, &turn.items()[position])?;
        if item.native != native.as_str() {
            return Ok(false);
        }
        let source_count = exchange.source_node_count();
        let Some(
            node @ ExchangeNode::TurnContent {
                turn_id,
                item: source_item,
                ..
            },
        ) = source_count
            .checked_sub(1)
            .and_then(|index| exchange.source_node(index))
        else {
            return Ok(false);
        };
        if turn_id != turn.id() || source_item != &turn.items()[position] {
            return Ok(false);
        }
        let previous = source_count
            .checked_sub(2)
            .and_then(|index| exchange.source_node(index))
            .map(ExchangeNode::id);
        let admission = if let Some(tool) = tool {
            let (_, projection, execution) = exchange
                .tool_history_record(&tool.call)
                .context("admitted tool has no durable projection")?;
            let (owner, group, position) = exchange
                .tool_history_location(turn_id, native)
                .context("admitted tool has no commentary owner")?;
            Admission::Tool {
                projection,
                execution,
                owner,
                group,
                position,
            }
        } else {
            let message = turn
                .provider_message(native)
                .context("admitted message is missing")?;
            if message.kind() == crate::turn::MessageKind::User {
                return Ok(false);
            }
            Admission::Message(message)
        };

        self.settle_write_behind();
        if self.uses_event_history()
            && let Some(message) = message
        {
            self.event_save_message(exchange, message)?;
            return Ok(true);
        }
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        if self.uses_event_history()
            && let Some(tool) = tool
        {
            self.event_admit_tool(exchange, &tool.call, checklist)?;
            return Ok(true);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let ordinal = i64::try_from(position)?;
        let stored = next_native_item_ordinal(&transaction, exchange, turn)?;
        match admission {
            Admission::Message(message) => {
                insert_native_message(&transaction, exchange, turn, message, stored)?;
            }
            Admission::Tool {
                projection,
                execution,
                owner,
                group,
                position,
            } => {
                ensure!(
                    stored == ordinal,
                    "tool admission disagrees with its turn predecessor"
                );
                insert_item(&transaction, &exchange.id, turn_id, item, ordinal)?;
                super::tool_output::insert_admitted(
                    &transaction,
                    exchange,
                    turn_id,
                    projection,
                    execution,
                )?;
                write_tool_location(
                    &transaction,
                    &exchange.id,
                    turn_id,
                    native.as_str(),
                    owner,
                    group,
                    position,
                )?;
            }
        }
        append_exchange_source(&transaction, exchange, node, previous)?;
        if let Some(attribution) = checklist {
            super::history_checklist::write_attribution(&transaction, exchange, attribution)?;
        }
        transaction.commit()?;
        Ok(true)
    }
}

fn hydrate_tool_locations(
    connection: &Connection,
    exchange: &str,
    nodes: &[Value],
    header: &mut serde_json::Map<String, Value>,
) -> Result<()> {
    let anchors: HashMap<_, _> = nodes
        .iter()
        .filter_map(|node| node_id(node).map(|id| (id, node)))
        .collect();
    let entries = header
        .get_mut("entry")
        .and_then(Value::as_array_mut)
        .context("exchange history has no commentary entries")?;
    let mut owners: HashMap<String, usize> = entries
        .iter()
        .enumerate()
        .filter_map(|(position, entry)| {
            entry["commentary"]["id"]
                .as_str()
                .map(|id| (id.into(), position))
        })
        .collect();
    let mut statement = connection.prepare_cached(
        "SELECT commentary_id,group_ordinal,item_ordinal,turn_id,tool_id FROM exchange_tool_location
         WHERE exchange_id=?1 ORDER BY commentary_id,group_ordinal,item_ordinal",
    )?;
    let mut rows = statement.query([exchange])?;
    while let Some(row) = rows.next()? {
        let owner: String = row.get(0)?;
        let group_ordinal = usize::try_from(row.get::<_, i64>(1)?)?;
        let item_ordinal = usize::try_from(row.get::<_, i64>(2)?)?;
        let turn: String = row.get(3)?;
        let item: String = row.get(4)?;
        let position = if let Some(&position) = owners.get(&owner) {
            position
        } else {
            let source = if let Some(node) = anchors.get(owner.as_str()) {
                ensure!(
                    node["kind"] == "turn_content" && node["item"]["kind"] == "message",
                    "tool commentary does not own a message"
                );
                json!({"kind":"provider","turn_id":node["turn_id"],"message_id":node["item"]["id"]})
            } else if let Some(anchor) = owner.strip_suffix(":initial")
                && (anchor == exchange || anchors.contains_key(anchor))
            {
                json!({"kind":"initial","anchor":anchor})
            } else {
                anyhow::bail!("tool commentary has no durable source anchor");
            };
            let position = entries.len();
            entries.push(json!({"kind":"commentary","commentary":{"id":owner,"source":source,"tool":[],"check":[]}}));
            owners.insert(owner, position);
            position
        };
        let groups = entries[position]["commentary"]["tool"]
            .as_array_mut()
            .context("tool owner has no group list")?;
        if group_ordinal == groups.len() {
            groups.push(json!({"turn_id":turn,"store":{"order":[]}}));
        }
        let group = groups
            .get_mut(group_ordinal)
            .context("stored tool group positions are discontinuous")?;
        ensure!(
            group["turn_id"] == turn,
            "stored tool group changed turn ownership"
        );
        let items = group["store"]["order"]
            .as_array_mut()
            .context("stored tool group has no order")?;
        ensure!(
            item_ordinal == items.len(),
            "stored tool positions are discontinuous"
        );
        items.push(Value::String(item));
    }
    Ok(())
}

fn node_id(node: &Value) -> Option<&str> {
    match node["kind"].as_str()? {
        "agent_reference" => node["agent"]["id"].as_str(),
        "exchange_input" => node["prompt"]["id"].as_str(),
        "plan_comment_resolution" => node["resolution"]["id"].as_str(),
        "artifact_change" => node["change"]["id"].as_str(),
        _ => node["id"].as_str(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use forge_provider_api::{
        AgentMessageRole, AgentMessageStart, InspectableArguments, ItemEvent, ItemId, ItemStart,
        MessageClassification, MessageItemEvent, ProviderEvent, TextUpdate, ToolDescriptor,
        ToolItemEvent,
    };

    #[test]
    fn addressed_read_rows_resume_the_committed_prefix_and_roll_back_with_timing() -> Result<()> {
        use super::super::{SqliteStore, test};
        use crate::provider::{EventScope, HostEvent};
        use forge_provider_api::{InstructionRead, TurnEvent};

        // This regression exercises the legacy linked source and its writer.
        if crate::storage::database::EVENT_HISTORY_ACTIVE {
            return Ok(());
        }
        for managed in [false, true] {
            let root = tempfile::tempdir()?;
            let mut store = SqliteStore::open(root.path())?;
            store.save_session(&test::session("session", "D:/work"))?;
            let mut exchange = test::running_exchange("read-exchange");
            let owner = if managed {
                crate::agent::Agent::pending(&exchange.session_id, "reader", "Read instruction", 40)
            } else {
                crate::agent::Agent::primary(&exchange.session_id, 40)
            };
            exchange.agent_id.clone_from(&owner.id);
            store.save_agent_run(&owner)?;
            let address = crate::turn::test_support::address(&exchange, "reads");
            exchange.start_turn(address.clone(), 40)?;
            store.save_exchange(&exchange)?;
            let scope = EventScope::Invocation {
                invocation: address.scope.clone(),
            };
            let item = ItemId::new("commentary")?;
            let with_item = |event| ProviderEvent::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: item.clone(),
                event,
            };
            let admitted = exchange.observe_provider_evidence(
                &scope,
                &with_item(ItemEvent::Started(ItemStart::AgentMessage(
                    AgentMessageStart {
                        text: "Read".to_owned().into(),
                        classification: MessageClassification::Known(AgentMessageRole::Commentary),
                    },
                ))),
                41,
                Vec::new(),
            )?;
            assert!(store.save_addressed_item_admission(
                &exchange,
                admitted.message.as_ref(),
                None
            )?);
            let appended = exchange.observe_provider_evidence(
                &scope,
                &with_item(ItemEvent::Message {
                    event: MessageItemEvent::Delta(" first".into()),
                }),
                42,
                Vec::new(),
            )?;
            let Some(crate::exchange::MessageUpdate::Appended(append)) = appended.message else {
                anyhow::bail!("missing accepted message delta");
            };
            store.save_message_append(&exchange, append)?;
            let source_start = exchange.source_node_count();
            let previous_elapsed = exchange.metrics.observed_elapsed_ms;
            assert!(exchange.observe_provider_event(
                &scope,
                &ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: TurnEvent::InstructionRead(InstructionRead {
                        path: "/fixture/AGENTS.md".into(),
                        file_name: "AGENTS.md".into(),
                    }),
                },
                50,
            )?);
            let read_event = HostEvent::SkillRead {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: item.clone(),
                read: vec![crate::skill::SkillRead {
                    resource_id: "recipe".into(),
                    name: "Recipe".into(),
                    path: "/fixture/SKILL.md".into(),
                    tool_id: item.as_str().into(),
                }],
            };
            assert!(exchange.observe_host_event(&scope, &read_event, 55)?);

            store.connection().execute_batch(
                "CREATE TEMP TRIGGER forbid_read_header_rewrite BEFORE UPDATE ON exchange_record
                 BEGIN SELECT RAISE(ABORT,'read rewrote exchange history'); END;
                 CREATE TEMP TRIGGER refuse_read_timing BEFORE UPDATE ON exchange_tool_timing
                 BEGIN SELECT RAISE(ABORT,'read timing unavailable'); END;",
            )?;
            assert!(
                store
                    .save_addressed_read_rows(&exchange, &address, source_start)
                    .is_err()
            );
            let rolled_back = store
                .load_exchange(&exchange.id)?
                .context("retained read owner")?;
            assert_eq!(rolled_back.source_node_count(), source_start);
            assert_eq!(rolled_back.metrics.observed_elapsed_ms, previous_elapsed);
            assert_eq!(
                rolled_back.turn[0].provider_message(&item).unwrap().text(),
                "Read first"
            );

            store
                .connection()
                .execute_batch("DROP TRIGGER refuse_read_timing")?;
            let foreign = crate::turn::test_support::address(&exchange, "another-turn");
            assert!(
                store
                    .save_addressed_read_rows(&exchange, &foreign, source_start)
                    .is_err()
            );
            assert!(store.save_addressed_read_rows(&exchange, &address, source_start)?);
            let stale = store
                .save_addressed_read_rows(&exchange, &address, source_start)
                .err()
                .context("stale read predecessor was accepted")?;
            assert!(
                stale
                    .to_string()
                    .contains("read append disagrees with the durable source tail")
            );

            let duplicate_start = exchange.source_node_count();
            assert!(exchange.observe_host_event(&scope, &read_event, 60)?);
            assert_eq!(exchange.source_node_count(), duplicate_start);
            assert!(store.save_addressed_read_rows(&exchange, &address, duplicate_start)?);
            let restored = store
                .load_exchange(&exchange.id)?
                .context("retained read owner")?;
            assert_eq!(
                restored.metrics.observed_elapsed_ms,
                exchange.metrics.observed_elapsed_ms
            );
            assert_eq!(
                crate::codec::to_value(&restored)?,
                crate::codec::to_value(&exchange)?
            );
        }
        Ok(())
    }

    #[test]
    fn addressed_admission_restores_interleaved_order_and_rolls_back_failed_stream_creation()
    -> Result<()> {
        use super::super::{SqliteStore, test};
        use forge_provider_api::{TurnEvent, turn::TurnStarted};

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let session = test::session("session", "D:/work");
        store.save_session(&session)?;
        let mut exchange = test::running_exchange("active");
        let address = crate::turn::test_support::address(&exchange, "turn");
        let scope = address.scope.clone().into();
        let indexed = store.uses_event_history();
        if indexed {
            store.lock_session(&session.id, "rollback-owner")?;
            store.save_event_exchange_opening(&exchange)?;
            test::seed_event_turn_request(&store, &address.scope, 9)?;
            let event = ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(10)),
            };
            let start = exchange
                .observe_provider_evidence(&scope, &event, 10, Vec::new())?
                .turn_start
                .context("missing addressed start")?;
            assert!(store.save_native_turn_start(&exchange, &start)?);
            store.connection().execute_batch(
                "CREATE TEMP TRIGGER forbid_item_header_rewrite BEFORE UPDATE ON exchange
                 BEGIN SELECT RAISE(ABORT,'admission rewrote exchange history'); END;",
            )?;
        } else {
            store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
            exchange.start_turn(address.clone(), 10)?;
            store.save_exchange(&exchange)?;
            store.connection().execute_batch(
                "CREATE TEMP TRIGGER forbid_item_header_rewrite BEFORE UPDATE ON exchange_record
                 BEGIN SELECT RAISE(ABORT,'admission rewrote exchange history'); END;",
            )?;
        }
        let owner = store
            .load_session(&session.id)?
            .context("rollback session is unavailable")?;
        let rollback = store.prepare_rollback(&owner, &[])?;
        let apply = |exchange: &mut Exchange, item: &ItemId, event| {
            exchange.observe_provider_evidence(
                &scope,
                &ProviderEvent::Item {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    item_id: item.clone(),
                    event,
                },
                12,
                Vec::new(),
            )
        };
        let comment = ItemId::new("comment")?;
        let tool = ItemId::new("tool")?;
        let response = ItemId::new("response")?;
        let prose = |text: &str, role| {
            ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                text: text.to_owned().into(),
                classification: MessageClassification::Known(role),
            }))
        };
        let comment_open = apply(
            &mut exchange,
            &comment,
            prose("thinking", AgentMessageRole::Commentary),
        )?;
        assert!(store.save_addressed_item_admission(
            &exchange,
            comment_open.message.as_ref(),
            None
        )?);
        let transaction = store.connection().unchecked_transaction()?;
        let error = rollback
            .apply(&transaction)
            .err()
            .context("stale chronology was accepted")?;
        let stale_boundary = if indexed {
            "rollback history or provider boundary changed before commit"
        } else {
            "rollback exchange changed before commit"
        };
        assert!(format!("{error:#}").contains(stale_boundary), "{error:#}");
        transaction.rollback()?;

        let tool_open = apply(
            &mut exchange,
            &tool,
            ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                name: "exec".into(),
                title: "command".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::new(Value::Null),
            })),
        )?;
        if indexed {
            // Persist the opening and already-observed first output together.
            let initial = apply(
                &mut exchange,
                &tool,
                ItemEvent::Tool {
                    event: ToolItemEvent::Output(TextUpdate::Append("initial ".into())),
                },
            )?;
            assert!(initial.tool_output.is_some());
            store.connection().execute_batch(
                "CREATE TEMP TRIGGER refuse_tool_owner BEFORE INSERT ON content_chunk
                 WHEN CAST(NEW.bytes AS TEXT) = 'initial '
                 BEGIN SELECT RAISE(ABORT,'tool stream unavailable'); END;",
            )?;
        } else {
            store.connection().execute_batch(
                "CREATE TEMP TRIGGER refuse_tool_owner BEFORE INSERT ON tool_output_owner
                 BEGIN SELECT RAISE(ABORT,'tool stream unavailable'); END;",
            )?;
        }
        let error = store
            .save_addressed_item_admission(&exchange, None, tool_open.tool_lifecycle.as_ref())
            .unwrap_err();
        assert!(
            format!("{error:#}").contains("tool stream unavailable"),
            "{error:#}"
        );
        let loaded = store
            .load_exchange(&exchange.id)?
            .context("committed comment")?;
        assert_eq!(loaded.source_node_count(), 1);
        assert_eq!(loaded.turn[0].items().len(), 1);
        store
            .connection()
            .execute_batch("DROP TRIGGER refuse_tool_owner")?;
        assert!(store.save_addressed_item_admission(
            &exchange,
            None,
            tool_open.tool_lifecycle.as_ref()
        )?);

        let response_open = apply(
            &mut exchange,
            &response,
            prose("answer", AgentMessageRole::Response),
        )?;
        assert!(store.save_addressed_item_admission(
            &exchange,
            response_open.message.as_ref(),
            None
        )?);
        let append = apply(
            &mut exchange,
            &comment,
            ItemEvent::Message {
                event: MessageItemEvent::Delta(" λ".into()),
            },
        )?;
        let Some(crate::exchange::MessageUpdate::Appended(append)) = append.message else {
            anyhow::bail!("expected an accepted append");
        };
        store.save_message_append(&exchange, append)?;
        let output = apply(
            &mut exchange,
            &tool,
            ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append("bytes".into())),
            },
        )?;
        store.save_tool_output_delta_behind(
            &exchange,
            &output.tool_output.context("tool output append")?,
        )?;
        store.settle_write_behind();
        assert!(store.write_behind_failure("session").is_none());

        let addressed = store
            .load_provider_exchange("session", &address)?
            .context("durable owner")?;
        assert_eq!(addressed.id, exchange.id);
        let loaded = if indexed {
            // Address resolution keeps history bodies out of the live metadata read.
            store
                .load_exchange(&addressed.id)?
                .context("durable transcript")?
        } else {
            addressed
        };
        let restored = loaded.turn_by_address(&address).context("durable turn")?;
        let canonical = exchange.turn_by_address(&address).context("live turn")?;
        assert_eq!(restored.items(), canonical.items());
        assert_eq!(
            loaded
                .node_list
                .iter()
                .map(ExchangeNode::id)
                .collect::<Vec<_>>(),
            exchange
                .node_list
                .iter()
                .map(ExchangeNode::id)
                .collect::<Vec<_>>(),
        );
        assert_eq!(
            restored
                .provider_message(&comment)
                .context("durable comment")?
                .text(),
            "thinking λ"
        );
        let expected_output = if indexed { "initial bytes" } else { "bytes" };
        assert_eq!(
            loaded
                .tool(restored.id(), &tool)
                .context("durable tool")?
                .output
                .as_ref(),
            expected_output
        );
        assert_eq!(
            loaded.tool_history_location(restored.id(), &tool),
            exchange.tool_history_location(canonical.id(), &tool),
        );
        Ok(())
    }
}
