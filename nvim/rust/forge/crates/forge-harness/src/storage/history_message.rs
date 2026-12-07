use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, params};
use serde::Serialize;
use serde_json::Value;

use crate::exchange::{Exchange, MessageAppend, MessageUpdate};

use super::{SqliteStore, writer::WriteScope};

/// Create the addressed message stream and the lookup for original provider turns.
pub(super) fn initialize(connection: &Connection) -> Result<()> {
    connection.execute_batch(
        "CREATE TABLE exchange_turn_address (
            session_id TEXT NOT NULL, agent_id TEXT NOT NULL, invocation_thread TEXT NOT NULL,
            invocation_exchange TEXT NOT NULL, invocation_turn TEXT NOT NULL,
            native_thread TEXT NOT NULL, native_turn TEXT NOT NULL,
            exchange_id TEXT NOT NULL REFERENCES exchange_record(id) ON DELETE CASCADE,
            turn_id TEXT NOT NULL, settled INTEGER NOT NULL CHECK(settled IN (0,1)),
            PRIMARY KEY(session_id,agent_id,invocation_thread,invocation_exchange,invocation_turn,native_thread,native_turn),
            UNIQUE(exchange_id,turn_id)
        );
        CREATE TABLE exchange_turn_header (
            exchange_id TEXT NOT NULL, turn_id TEXT NOT NULL,
            ordinal INTEGER NOT NULL CHECK(ordinal >= 0), payload TEXT NOT NULL,
            PRIMARY KEY(exchange_id,turn_id), UNIQUE(exchange_id,ordinal),
            FOREIGN KEY(exchange_id,turn_id) REFERENCES exchange_turn_address(exchange_id,turn_id) ON DELETE CASCADE
        );
        CREATE TABLE exchange_message (
            exchange_id TEXT NOT NULL, turn_id TEXT NOT NULL, message_id TEXT NOT NULL,
            item_id TEXT NOT NULL, position INTEGER NOT NULL CHECK(position >= 0),
            payload TEXT NOT NULL, bytes INTEGER NOT NULL CHECK(bytes >= 0),
            sequence INTEGER NOT NULL CHECK(sequence >= 0), elapsed_ms INTEGER NOT NULL CHECK(elapsed_ms >= 0),
            PRIMARY KEY(exchange_id,turn_id,message_id),
            UNIQUE(exchange_id,turn_id,item_id),
            FOREIGN KEY(exchange_id,turn_id) REFERENCES exchange_turn_address(exchange_id,turn_id) ON DELETE CASCADE
        );
        CREATE INDEX exchange_message_order ON exchange_message(exchange_id,turn_id,position);
        CREATE TABLE exchange_message_chunk (
            exchange_id TEXT NOT NULL, turn_id TEXT NOT NULL, message_id TEXT NOT NULL,
            sequence INTEGER NOT NULL CHECK(sequence >= 0), byte_offset INTEGER NOT NULL CHECK(byte_offset >= 0),
            text TEXT NOT NULL CHECK(length(cast(text AS BLOB)) > 0),
            PRIMARY KEY(exchange_id,turn_id,message_id,sequence),
            FOREIGN KEY(exchange_id,turn_id,message_id) REFERENCES exchange_message(exchange_id,turn_id,message_id) ON DELETE CASCADE
        );",
    )?;
    Ok(())
}

/// Commit address and message records with the exchange metadata that refers to them.
pub(super) fn synchronize(connection: &Connection, exchange: &Exchange) -> Result<()> {
    let mut statement =
        connection.prepare("SELECT turn_id FROM exchange_turn_address WHERE exchange_id=?1")?;
    let mut previous = statement
        .query_map([&exchange.id], |row| row.get::<_, String>(0))?
        .collect::<rusqlite::Result<std::collections::HashSet<_>>>()?;
    for (ordinal, turn) in exchange.turn.iter().enumerate() {
        use crate::provider::ScopeOwner;
        let address = turn.provider();
        let scope = &address.scope;
        let settled = turn.state() != crate::turn::TurnState::Running;
        if previous.remove(turn.id()) {
            let matches: bool = connection.query_row(
                "SELECT exists(SELECT 1 FROM exchange_turn_address WHERE exchange_id=?1 AND turn_id=?2
                  AND session_id=?3 AND agent_id=?4 AND invocation_thread=?5 AND invocation_exchange=?6
                  AND invocation_turn=?7 AND native_thread=?8 AND native_turn=?9)",
                params![exchange.id, turn.id(), exchange.session_id, scope.owner().agent_id().as_str(),
                    scope.thread_id.as_str(), scope.exchange_id.as_str(), scope.turn_id.as_str(),
                    address.thread_id.as_str(), address.turn_id.as_str()],
                |row| row.get(0),
            )?;
            ensure!(matches, "stored turn address changed");
            connection.execute(
                "UPDATE exchange_turn_address SET settled=?3 WHERE exchange_id=?1 AND turn_id=?2 AND settled<>?3",
                params![exchange.id, turn.id(), settled],
            )?;
        } else {
            insert_turn_address(connection, exchange, turn)?;
        }
        synchronize_header(connection, &exchange.id, turn, ordinal)?;
        synchronize_turn(connection, &exchange.id, turn)?;
    }
    for turn_id in previous {
        connection.execute(
            "DELETE FROM exchange_turn_address WHERE exchange_id=?1 AND turn_id=?2",
            params![exchange.id, turn_id],
        )?;
    }
    super::history_usage::synchronize(connection, exchange)?;
    super::history_order::synchronize(connection, exchange)?;
    Ok(())
}

pub(super) fn insert_turn_address(
    connection: &Connection,
    exchange: &Exchange,
    turn: &crate::turn::Turn,
) -> Result<()> {
    use crate::provider::ScopeOwner;

    let address = turn.provider();
    let scope = &address.scope;
    let settled = turn.state() != crate::turn::TurnState::Running;
    let inserted = connection.execute(
        "INSERT INTO exchange_turn_address VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10)",
        params![
            exchange.session_id,
            scope.owner().agent_id().as_str(),
            scope.thread_id.as_str(),
            scope.exchange_id.as_str(),
            scope.turn_id.as_str(),
            address.thread_id.as_str(),
            address.turn_id.as_str(),
            exchange.id,
            turn.id(),
            settled,
        ],
    )?;
    ensure!(inserted == 1, "accepted turn has no durable address");
    Ok(())
}

/// Store turn lifecycle facts separately from the exchange metadata payload.
fn synchronize_header(
    connection: &Connection,
    exchange_id: &str,
    turn: &crate::turn::Turn,
    ordinal: usize,
) -> Result<()> {
    let payload = encode_header(turn)?;
    let rows = connection.execute(
        "INSERT INTO exchange_turn_header VALUES(?1,?2,?3,?4)
         ON CONFLICT(exchange_id,turn_id) DO UPDATE SET ordinal=excluded.ordinal,payload=excluded.payload",
        params![exchange_id, turn.id(), i64::try_from(ordinal)?, payload],
    )?;
    ensure!(rows == 1, "turn header cannot change its durable identity");
    Ok(())
}

pub(super) fn encode_header(turn: &crate::turn::Turn) -> Result<String> {
    #[derive(Serialize)]
    #[serde(transparent)]
    struct Header<'a>(#[serde(with = "crate::turn::TurnHeader")] &'a crate::turn::Turn);

    super::encode(&Header(turn))
}

fn synchronize_turn(
    connection: &Connection,
    exchange_id: &str,
    turn: &crate::turn::Turn,
) -> Result<()> {
    let mut statement = connection.prepare(
        "SELECT message_id,bytes,sequence,json_extract(payload,'$.state') FROM exchange_message WHERE exchange_id=?1 AND turn_id=?2",
    )?;
    let mut previous = statement
        .query_map(params![exchange_id, turn.id()], |row| {
            Ok((
                row.get::<_, String>(0)?,
                (
                    row.get::<_, i64>(1)?,
                    row.get::<_, i64>(2)?,
                    row.get::<_, String>(3)?,
                ),
            ))
        })?
        .collect::<rusqlite::Result<std::collections::HashMap<_, _>>>()?;
    for (position, message) in turn.messages().iter().enumerate() {
        let bytes = i64::try_from(message.text().len())?;
        let sequence = i64::try_from(message.append_sequence)?;
        let state = serde_json::to_value(message.state())?;
        let previous_message = previous.remove(message.id());
        ensure!(
            previous_message
                .as_ref()
                .is_none_or(|(_, old_sequence, _)| *old_sequence <= sequence),
            "message save would retire a committed append"
        );
        let replace = previous_message.is_none_or(|(old_bytes, old_sequence, old_state)| {
            old_bytes != bytes || old_sequence != sequence || state != old_state
        });
        let written = connection.execute(
            "INSERT INTO exchange_message VALUES (?1,?2,?3,?4,?5,?6,?7,?8,0)
             ON CONFLICT(exchange_id,turn_id,message_id) DO UPDATE SET
                 position=excluded.position,payload=excluded.payload,bytes=excluded.bytes,sequence=excluded.sequence
             WHERE item_id=excluded.item_id",
            params![exchange_id, turn.id(), message.id(), message.provider_id().as_str(),
                i64::try_from(position)?, super::encode(&message.metadata())?, bytes, sequence],
        )?;
        ensure!(written == 1, "message cannot change its native identity");
        if replace {
            replace_message_chunks(
                connection,
                exchange_id,
                turn.id(),
                message.id(),
                sequence,
                message.text(),
            )?;
        }
    }
    for id in previous.into_keys() {
        connection.execute(
            "DELETE FROM exchange_message WHERE exchange_id=?1 AND turn_id=?2 AND message_id=?3",
            params![exchange_id, turn.id(), id],
        )?;
    }
    Ok(())
}

/// Insert the metadata and initial chunk for an admitted native message.
pub(super) fn insert_admitted(
    connection: &Connection,
    exchange: &Exchange,
    turn: &str,
    position: usize,
    message: &crate::turn::Message,
) -> Result<()> {
    ensure!(
        message.append_sequence == 0 && message.state() == crate::turn::MessageState::Streaming,
        "admitted message already changed its initial stream"
    );
    connection.execute(
        "INSERT INTO exchange_message VALUES(?1,?2,?3,?4,?5,?6,?7,0,?8)",
        params![
            exchange.id,
            turn,
            message.id(),
            message.provider_id().as_str(),
            i64::try_from(position)?,
            super::encode(&message.metadata())?,
            i64::try_from(message.text().len())?,
            i64::try_from(exchange.metrics.observed_elapsed_ms)?
        ],
    )?;
    if !message.text().is_empty() {
        connection.execute(
            "INSERT INTO exchange_message_chunk VALUES(?1,?2,?3,0,0,?4)",
            params![exchange.id, turn, message.id(), message.text()],
        )?;
    }
    Ok(())
}

/// Restore separately owned message records while keeping tool output deferred.
pub(crate) fn decode(connection: &Connection, payload: &str) -> Result<Exchange> {
    let mut value: Value = super::decode(payload)?;
    hydrate(connection, &mut value)?;
    super::tool_output::hydrate_metadata(connection, &mut value)?;
    super::history_usage::restore(connection, value)
}

/// Reconstruct message bodies inside the caller's history read transaction.
pub(super) fn hydrate(connection: &Connection, exchange: &mut Value) -> Result<()> {
    hydrate_headers(connection, exchange)?;
    super::history_order::hydrate(connection, exchange)?;
    let object = exchange
        .as_object_mut()
        .context("exchange metadata is not an object")?;
    if object.remove("message_format").is_none() {
        return Ok(());
    }
    let exchange_id = object["id"]
        .as_str()
        .context("exchange has no identity")?
        .to_owned();
    let mut elapsed_ms = 0;
    let mut messages = connection.prepare(
        "SELECT message_id,position,payload,bytes,sequence,elapsed_ms FROM exchange_message
         WHERE exchange_id=?1 AND turn_id=?2 ORDER BY position",
    )?;
    let mut chunks = connection.prepare(
        "SELECT sequence,byte_offset,text FROM exchange_message_chunk
         WHERE exchange_id=?1 AND turn_id=?2 AND message_id=?3 ORDER BY sequence",
    )?;
    for turn in object
        .get_mut("turn")
        .and_then(Value::as_array_mut)
        .into_iter()
        .flatten()
    {
        let turn_id = turn["id"].as_str().context("stored turn has no identity")?;
        let mut rows = messages.query(params![exchange_id, turn_id])?;
        let mut restored = Vec::new();
        while let Some(row) = rows.next()? {
            let id: String = row.get(0)?;
            ensure!(
                row.get::<_, i64>(1)? == i64::try_from(restored.len())?,
                "stored message positions are discontinuous"
            );
            let mut payload: Value = super::decode(&row.get::<_, String>(2)?)?;
            let bytes = usize::try_from(row.get::<_, i64>(3)?)?;
            let sequence = u64::try_from(row.get::<_, i64>(4)?)?;
            elapsed_ms = elapsed_ms.max(u64::try_from(row.get::<_, i64>(5)?)?);
            ensure!(
                payload["id"] == id,
                "stored message identity disagrees with its owner"
            );
            let mut text = String::new();
            let mut previous: Option<u64> = None;
            let mut output = chunks.query(params![exchange_id, turn_id, id])?;
            while let Some(chunk) = output.next()? {
                let current = u64::try_from(chunk.get::<_, i64>(0)?)?;
                ensure!(
                    chunk.get::<_, i64>(1)? == i64::try_from(text.len())?
                        && previous.is_none_or(|before| before.checked_add(1) == Some(current)),
                    "stored message chunks are discontinuous"
                );
                text.push_str(&chunk.get::<_, String>(2)?);
                previous = Some(current);
            }
            ensure!(
                text.len() == bytes && (bytes == 0 || previous == Some(sequence)),
                "stored message summary disagrees with its chunks"
            );
            payload["text"] = Value::String(text);
            payload["append_sequence"] = Value::from(sequence);
            restored.push(payload);
        }
        turn["message"] = Value::Array(restored);
    }
    if elapsed_ms
        > object["metrics"]["observed_elapsed_ms"]
            .as_u64()
            .unwrap_or_default()
    {
        object
            .get_mut("metrics")
            .context("exchange has no metrics")?["observed_elapsed_ms"] = Value::from(elapsed_ms);
    }
    super::history_usage::hydrate(connection, &exchange_id, object)?;
    Ok(())
}

/// Restore ordered turn headers before item and message bodies attach to them.
pub(super) fn hydrate_headers(connection: &Connection, exchange: &mut Value) -> Result<()> {
    hydrate_turn_records(connection, exchange, true)
}

/// Restore only the turn identities and states needed for accounting validation.
pub(super) fn hydrate_accounting_turns(
    connection: &Connection,
    exchange: &mut Value,
) -> Result<()> {
    hydrate_turn_records(connection, exchange, false)
}

fn hydrate_turn_records(connection: &Connection, exchange: &mut Value, full: bool) -> Result<()> {
    let object = exchange
        .as_object_mut()
        .context("exchange metadata is not an object")?;
    let format = object
        .remove("turn_format")
        .context("normalized exchange has no turn format")?;
    ensure!(format == 1, "incompatible durable turn history format");
    let exchange_id = object["id"].as_str().context("exchange has no identity")?;
    let session_id = object["session_id"]
        .as_str()
        .context("exchange has no session identity")?;
    let agent_id = object["agent_id"]
        .as_str()
        .context("exchange has no agent identity")?;
    let mut statement = connection.prepare(
        "SELECT owner.turn_id,header.ordinal,
                CASE WHEN ?2 OR header.payload IS NULL THEN header.payload ELSE
                    json_object('id',json_extract(header.payload,'$.id'),
                                'provider',json_extract(header.payload,'$.provider'),
                                'state',json_extract(header.payload,'$.state')) END,
                owner.settled,
                owner.session_id,owner.agent_id,owner.invocation_thread,owner.invocation_exchange,
                owner.invocation_turn,owner.native_thread,owner.native_turn
         FROM exchange_turn_address AS owner
         LEFT JOIN exchange_turn_header AS header USING(exchange_id,turn_id)
         WHERE owner.exchange_id=?1 ORDER BY header.ordinal",
    )?;
    let mut rows = statement.query(params![exchange_id, full])?;
    let mut turns = Vec::new();
    while let Some(row) = rows.next()? {
        let turn_id: String = row.get(0)?;
        let ordinal = row
            .get::<_, Option<i64>>(1)?
            .context("stored turn address has no header")?;
        ensure!(
            ordinal == i64::try_from(turns.len())?,
            "stored turn header order is discontinuous"
        );
        let payload = row
            .get::<_, Option<String>>(2)?
            .context("stored turn address has no header payload")?;
        let mut header: Value = super::decode(&payload)?;
        ensure!(
            header["id"] == turn_id,
            "stored turn header identity disagrees with its owner"
        );
        let address: crate::provider::TurnAddress =
            serde_json::from_value(header["provider"].clone())
                .context("stored turn header has no provider address")?;
        let state: crate::turn::TurnState = serde_json::from_value(header["state"].clone())
            .context("stored turn header has no state")?;
        ensure!(
            session_id == row.get::<_, String>(4)?
                && agent_id == row.get::<_, String>(5)?
                && address.scope.thread_id.as_str() == row.get::<_, String>(6)?
                && address.scope.exchange_id.as_str() == row.get::<_, String>(7)?
                && address.scope.turn_id.as_str() == row.get::<_, String>(8)?
                && address.thread_id.as_str() == row.get::<_, String>(9)?
                && address.turn_id.as_str() == row.get::<_, String>(10)?
                && row.get::<_, bool>(3)? == (state != crate::turn::TurnState::Running),
            "stored turn header provider disagrees with its address"
        );
        if full {
            header["message"] = Value::Array(Vec::new());
            header["item"] = Value::Array(Vec::new());
        }
        turns.push(header);
    }
    object.insert("turn".into(), Value::Array(turns));
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use forge_provider_api::{
        AgentMessageStart, ItemEvent, ItemId, ItemStart, MessageClassification, MessageItemEvent,
        ProviderEvent, TurnAddress, TurnEvent, turn::TurnStarted,
    };

    fn message_exchange(store: &mut SqliteStore, id: &str) -> Result<Exchange> {
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let exchange = super::super::test::running_exchange(id);
        if store.uses_event_history() {
            store.save_event_exchange_opening(&exchange)?;
        }
        Ok(exchange)
    }

    fn start_message_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
    ) -> Result<()> {
        if !store.uses_event_history() {
            return exchange.start_turn(address.clone(), 10);
        }
        super::super::test::seed_event_turn_request(store, &address.scope, 9)?;
        let start = exchange
            .observe_provider_evidence(
                &address.scope.clone().into(),
                &ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: TurnEvent::Started(TurnStarted::new(10)),
                },
                10,
                Vec::new(),
            )?
            .turn_start
            .context("missing message owner's native start")?;
        assert!(store.save_native_turn_start(exchange, &start)?);
        Ok(())
    }

    #[test]
    fn normalized_exchange_rejects_an_address_without_its_turn_header() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let mut exchange = message_exchange(&mut store, "header-missing")?;
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 10)?;
        if store.uses_event_history() {
            let item = exchange
                .observe_provider_evidence(
                    &address.scope.clone().into(),
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: ItemId::new("unowned-message")?,
                        event: ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                            text: "unowned".to_owned().into(),
                            classification: MessageClassification::Unclassified,
                        })),
                    },
                    11,
                    Vec::new(),
                )?
                .message
                .context("expected a message accepted by the in-memory turn")?;
            let error = store
                .save_addressed_item_admission(&exchange, Some(&item), None)
                .unwrap_err();
            assert!(format!("{error:#}").contains("has no executing turn"));
            assert!(store.load_provider_exchange("session", &address)?.is_none());
            let persisted: bool = store.connection().query_row(
                "SELECT EXISTS(SELECT 1 FROM session_event WHERE exchange_id = ?1 AND kind = 'message_opened')",
                [&exchange.id],
                |row| row.get(0),
            )?;
            assert!(!persisted);
            return Ok(());
        }
        store.save_exchange(&exchange)?;
        store.connection().execute(
            "DELETE FROM exchange_turn_header WHERE exchange_id=?1",
            [&exchange.id],
        )?;
        assert!(store.load_exchange(&exchange.id).is_err());
        Ok(())
    }

    #[test]
    fn message_appends_validate_offsets_and_keep_the_durable_prefix() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let indexed = store.uses_event_history();
        let mut exchange = message_exchange(&mut store, "active")?;
        let address = crate::turn::test_support::address(&exchange, "turn");
        start_message_turn(&mut store, &mut exchange, &address)?;
        let scope = address.scope.clone().into();
        let item = ItemId::new("item")?;
        let event = |event| ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item.clone(),
            event,
        };
        let opened = exchange
            .observe_provider_evidence(
                &scope,
                &event(ItemEvent::Started(ItemStart::AgentMessage(
                    AgentMessageStart {
                        text: "é".to_owned().into(),
                        classification: MessageClassification::Unclassified,
                    },
                ))),
                10,
                Vec::new(),
            )?
            .message
            .context("missing message admission")?;
        if indexed {
            assert!(store.save_addressed_item_admission(&exchange, Some(&opened), None)?);
        } else {
            store.save_exchange(&exchange)?;
        }
        let observation = exchange.observe_provider_evidence(
            &scope,
            &event(ItemEvent::Message {
                event: MessageItemEvent::Delta(" λ".into()),
            }),
            12,
            Vec::new(),
        )?;
        let Some(crate::exchange::MessageUpdate::Appended(append)) = observation.message else {
            anyhow::bail!("expected an accepted append");
        };
        let mut append =
            std::sync::Arc::into_inner(append).context("test owns the accepted append")?;
        assert_eq!(append.offset, 2);
        assert_eq!(append.sequence, 1);

        let connection = store.connection();
        let commit = |append: &MessageAppend| -> Result<()> {
            let transaction = connection.unchecked_transaction()?;
            if indexed {
                super::super::event_store::commit_message_append(
                    &transaction,
                    "session",
                    12,
                    append,
                )?;
            } else {
                append_message(&transaction, &exchange.id, append)?;
            }
            transaction.commit()?;
            Ok(())
        };
        append.offset += 1;
        assert!(commit(&append).is_err());
        append.offset -= 1;
        commit(&append)?;
        commit(&append)?;
        append.text.push('!');
        assert!(commit(&append).is_err());
        append.text.pop();
        append.offset += append.text.len();
        if indexed {
            append.offset += 1;
        } else {
            append.sequence += 2;
        }
        assert!(commit(&append).is_err());

        let loaded = if indexed {
            store.load_exchange(&exchange.id)?
        } else {
            store.load_provider_exchange("session", &address)?
        }
        .context("durable message owner")?;
        assert_eq!(loaded.turn[0].messages()[0].text(), "é λ");
        if indexed {
            let mut chunks = connection.prepare(
                "SELECT byte_offset FROM content_chunk WHERE stream_id = ?1 ORDER BY byte_offset",
            )?;
            let offsets = chunks
                .query_map([format!("message:{}", append.message_id)], |row| {
                    row.get::<_, i64>(0)
                })?
                .collect::<rusqlite::Result<Vec<_>>>()?;
            assert_eq!(offsets, [0, 2]);
        } else {
            assert_eq!(loaded.turn[0].messages()[0].append_sequence, 1);
            let payload: String = connection.query_row(
                "SELECT payload FROM exchange_record WHERE id=?1",
                [&exchange.id],
                |row| row.get(0),
            )?;
            assert!(
                serde_json::from_str::<Value>(&payload)?["turn"][0]
                    .get("message")
                    .is_none()
            );
        }

        let completed = exchange.observe_provider_evidence(
            &scope,
            &event(ItemEvent::Completed(
                forge_provider_api::ItemCompletion::AgentMessage(
                    forge_provider_api::MessageCompletion {
                        text: String::new().into(),
                        outcome: forge_provider_api::MessageOutcome::Completed,
                    },
                ),
            )),
            13,
            Vec::new(),
        )?;
        if indexed {
            assert!(store.save_addressed_message_lifecycle(&exchange, completed.message.as_ref())?);
        } else {
            store.save_exchange(&exchange)?;
        }
        let loaded = store
            .load_exchange(&exchange.id)?
            .context("completed owner")?;
        assert_eq!(loaded.turn[0].messages()[0].text(), "");
        assert_eq!(
            loaded.turn[0].messages()[0].state(),
            crate::turn::MessageState::Completed
        );
        Ok(())
    }

    #[test]
    fn addressed_message_lifecycle_keeps_header_and_orders_final_text_after_appends() -> Result<()>
    {
        use crate::turn::MessageState;
        use forge_provider_api::{
            AgentMessageRole, ItemCompletion, MessageCompletion, MessageOutcome,
        };

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let indexed = store.uses_event_history();
        let mut exchange = message_exchange(&mut store, "active")?;
        let address = crate::turn::test_support::address(&exchange, "turn");
        start_message_turn(&mut store, &mut exchange, &address)?;
        let scope = address.scope.clone().into();
        let item = ItemId::new("item")?;
        let current = ItemId::new("current")?;
        let start = |text: &str| {
            ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                text: text.to_owned().into(),
                classification: MessageClassification::Unclassified,
            }))
        };
        let apply = |exchange: &mut Exchange, item_id: &ItemId, event, at| {
            exchange.observe_provider_evidence(
                &scope,
                &ProviderEvent::Item {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    item_id: item_id.clone(),
                    event,
                },
                at,
                Vec::new(),
            )
        };
        for (item_id, text, at) in [(&item, "é", 10), (&current, "current", 11)] {
            let opened = apply(&mut exchange, item_id, start(text), at)?;
            if indexed {
                assert!(store.save_addressed_item_admission(
                    &exchange,
                    opened.message.as_ref(),
                    None
                )?);
            }
        }
        let trigger = if indexed {
            "CREATE TEMP TRIGGER forbid_message_history_rewrite BEFORE UPDATE ON session_event
             BEGIN SELECT RAISE(ABORT,'message lifecycle rewrote an indexed event'); END;"
        } else {
            store.save_exchange(&exchange)?;
            "CREATE TEMP TRIGGER forbid_message_history_rewrite BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'message lifecycle rewrote exchange history'); END;"
        };
        store.connection().execute_batch(trigger)?;
        let appended = apply(
            &mut exchange,
            &item,
            ItemEvent::Message {
                event: MessageItemEvent::Delta("λ".into()),
            },
            12,
        )?;
        let Some(MessageUpdate::Appended(append)) = appended.message else {
            anyhow::bail!("expected an accepted append");
        };
        store.save_message_append(&exchange, append)?;
        let classified = apply(
            &mut exchange,
            &item,
            ItemEvent::Message {
                event: MessageItemEvent::Classified(MessageClassification::Known(
                    AgentMessageRole::Response,
                )),
            },
            13,
        )?;
        assert!(store.save_addressed_message_lifecycle(&exchange, classified.message.as_ref())?);
        let replay = store.save_addressed_message_lifecycle(&exchange, classified.message.as_ref());
        if indexed {
            assert!(replay?);
        } else {
            assert!(replay.is_err());
        }
        let loaded = store
            .load_exchange(&exchange.id)?
            .context("classified owner")?;
        let turn = loaded
            .turn_by_address(&address)
            .context("classified turn")?;
        let message = turn.provider_message(&item).context("classified message")?;
        assert_eq!(message.text(), "éλ");
        assert_eq!(message.role(), Some(AgentMessageRole::Response));
        assert_eq!(
            turn.provider_message(&current)
                .context("second message")?
                .state(),
            MessageState::Streaming
        );
        assert!(loaded.has_final_assistant());

        let completed = apply(
            &mut exchange,
            &item,
            ItemEvent::Completed(ItemCompletion::AgentMessage(MessageCompletion {
                text: "éω".to_owned().into(),
                outcome: MessageOutcome::Completed,
            })),
            14,
        )?;
        assert!(store.save_addressed_message_lifecycle(&exchange, completed.message.as_ref())?);
        let loaded = store
            .load_exchange(&exchange.id)?
            .context("completed owner")?;
        let turn = loaded.turn_by_address(&address).context("completed turn")?;
        let message = turn.provider_message(&item).context("completed message")?;
        assert_eq!(message.text(), "éω");
        assert_eq!(message.state(), MessageState::Completed);
        if indexed {
            assert_eq!(turn.started_at_ms(), 10);
            let mut events = store.connection().prepare(
                "SELECT kind FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                 AND turn_id = ?3 AND item_id = ?4 ORDER BY event_id",
            )?;
            let kinds = events
                .query_map(
                    params![
                        exchange.session_id,
                        exchange.id,
                        address.scope.turn_id.as_str(),
                        message.id()
                    ],
                    |row| row.get::<_, String>(0),
                )?
                .collect::<rusqlite::Result<Vec<_>>>()?;
            assert_eq!(
                kinds,
                [
                    "message_opened",
                    "message_text",
                    "message_classified",
                    "message_text",
                    "message_finished"
                ]
            );
        } else {
            assert_eq!(message.append_sequence, 1);
            assert_eq!(
                loaded.metrics.observed_elapsed_ms,
                exchange.metrics.observed_elapsed_ms
            );
        }
        assert_eq!(
            turn.provider_message(&current)
                .context("second message")?
                .state(),
            MessageState::Streaming
        );
        let current_completed = apply(
            &mut exchange,
            &current,
            ItemEvent::Completed(ItemCompletion::AgentMessage(MessageCompletion {
                text: "current".to_owned().into(),
                outcome: MessageOutcome::Completed,
            })),
            15,
        )?;
        assert!(
            store
                .save_addressed_message_lifecycle(&exchange, current_completed.message.as_ref())?
        );
        let loaded = store
            .load_exchange(&exchange.id)?
            .context("completed owner")?;
        let turn = loaded.turn_by_address(&address).context("completed turn")?;
        assert_eq!(
            turn.provider_message(&current)
                .context("second message")?
                .state(),
            MessageState::Completed
        );
        Ok(())
    }
}

impl SqliteStore {
    /// Queue only the committed range of a streamed message.
    pub(crate) fn save_message_append(
        &self,
        exchange: &Exchange,
        append: std::sync::Arc<MessageAppend>,
    ) -> Result<()> {
        let exchange_id = exchange.id.clone();
        let session_id = exchange.session_id.clone();
        let event_history = self.uses_event_history();
        let occurred_at_ms = crate::provider::retry::now_ms();
        let ticket = self.connection.writer(&self.data_root)?.enqueue(
            WriteScope::Session(exchange.session_id.clone()),
            move |transaction| {
                if event_history {
                    super::event_store::commit_message_append(
                        transaction,
                        &session_id,
                        occurred_at_ms,
                        &append,
                    )
                } else {
                    append_message(transaction, &exchange_id, &append)
                }
            },
        )?;
        self.connection.retain(ticket);
        Ok(())
    }

    /// Commit lifecycle evidence for an admitted item whose turn header stays intact.
    pub(crate) fn save_addressed_message_lifecycle(
        &mut self,
        exchange: &Exchange,
        update: Option<&MessageUpdate>,
    ) -> Result<bool> {
        let Some(update) = update else {
            return Ok(false);
        };
        if update.durable_predecessor().is_none() {
            return Ok(false);
        }
        let (address, item) = update.address();
        let turn = exchange
            .turn_by_address(address)
            .context("accepted message lifecycle has no turn")?;
        let message = turn
            .provider_message(item)
            .context("accepted message lifecycle has no item")?;
        if message.kind() == crate::turn::MessageKind::User {
            return Ok(false);
        }

        self.settle_write_behind();
        if self.uses_event_history() {
            self.event_save_message(exchange, update)?;
            return Ok(true);
        }
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        write_message_lifecycle(&transaction, exchange, turn, message, update)?;
        transaction.commit()?;
        Ok(true)
    }
}

/// Apply an existing message lifecycle mutation in the caller's transaction.
pub(super) fn write_message_lifecycle(
    connection: &Connection,
    exchange: &Exchange,
    turn: &crate::turn::Turn,
    message: &crate::turn::Message,
    update: &MessageUpdate,
) -> Result<()> {
    let previous = update
        .durable_predecessor()
        .context("message lifecycle has no predecessor")?;
    let (address, item) = update.address();
    let metadata = serde_json::to_value(message.metadata())?;
    let payload = super::encode(&metadata)?;
    let state = serde_json::to_value(previous.state)?;
    let sequence = i64::try_from(previous.sequence)?;
    let elapsed = i64::try_from(exchange.metrics.observed_elapsed_ms)?;
    let (bytes, stored_sequence, stored): (i64, i64, String) = connection.query_row(
            "SELECT message.bytes,message.sequence,message.payload
             FROM exchange_message AS message JOIN exchange_turn_address AS owner USING(exchange_id,turn_id)
             WHERE exchange_id=?1 AND turn_id=?2 AND message_id=?3 AND message.item_id=?4
               AND owner.session_id=?5 AND owner.agent_id=?6
               AND owner.invocation_thread=?7 AND owner.invocation_exchange=?8 AND owner.invocation_turn=?9
               AND owner.native_thread=?10 AND owner.native_turn=?11",
            params![exchange.id, turn.id(), message.id(), item.as_str(), exchange.session_id,
                exchange.agent_id, address.scope.thread_id.as_str(), address.scope.exchange_id.as_str(),
                address.scope.turn_id.as_str(), address.thread_id.as_str(), address.turn_id.as_str()],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        ).context("message lifecycle has no durable owner")?;
    let mut stored: Value = super::decode(&stored)?;
    ensure!(
        bytes == i64::try_from(previous.bytes)?
            && stored_sequence == sequence
            && message.append_sequence == previous.sequence
            && stored["state"] == state,
        "message lifecycle has a conflicting durable prefix"
    );
    if matches!(update, MessageUpdate::Classified(_)) {
        ensure!(
            stored["content"]["classification"]["kind"] == "unclassified",
            "message classification has a conflicting durable predecessor"
        );
        stored["content"]["classification"] = metadata["content"]["classification"].clone();
        stored["pending_check_results"] = metadata["pending_check_results"].clone();
    } else {
        stored["state"] = metadata["state"].clone();
    }
    ensure!(
        stored == metadata,
        "message lifecycle changed unrelated durable metadata"
    );
    if previous.replace_text {
        replace_message_chunks(
            connection,
            &exchange.id,
            turn.id(),
            message.id(),
            sequence,
            message.text(),
        )?;
    }
    connection.execute(
        "UPDATE exchange_message SET payload=?4,bytes=?5,elapsed_ms=max(elapsed_ms,?6)
             WHERE exchange_id=?1 AND turn_id=?2 AND message_id=?3",
        params![
            exchange.id,
            turn.id(),
            message.id(),
            payload,
            i64::try_from(message.text().len())?,
            elapsed
        ],
    )?;
    Ok(())
}

fn replace_message_chunks(
    connection: &Connection,
    exchange_id: &str,
    turn_id: &str,
    message_id: &str,
    sequence: i64,
    text: &str,
) -> Result<()> {
    connection.execute(
        "DELETE FROM exchange_message_chunk WHERE exchange_id=?1 AND turn_id=?2 AND message_id=?3",
        params![exchange_id, turn_id, message_id],
    )?;
    if !text.is_empty() {
        connection.execute(
            "INSERT INTO exchange_message_chunk VALUES (?1,?2,?3,?4,0,?5)",
            params![exchange_id, turn_id, message_id, sequence, text],
        )?;
    }
    Ok(())
}

/// Append one addressed message range in the caller's transaction.
pub(super) fn append_message(
    connection: &Connection,
    exchange_id: &str,
    append: &MessageAppend,
) -> Result<()> {
    let (bytes, sequence, state, item): (i64, i64, String, String) = connection.query_row(
        "SELECT message.bytes,message.sequence,json_extract(message.payload,'$.state'),message.item_id
         FROM exchange_message AS message JOIN exchange_turn_address AS owner USING(exchange_id,turn_id)
         WHERE exchange_id=?1 AND turn_id=?2 AND message_id=?3
           AND owner.invocation_thread=?4 AND owner.invocation_exchange=?5 AND owner.invocation_turn=?6
           AND owner.native_thread=?7 AND owner.native_turn=?8",
        params![exchange_id, append.turn_id, append.message_id, append.turn.scope.thread_id.as_str(),
            append.turn.scope.exchange_id.as_str(), append.turn.scope.turn_id.as_str(),
            append.turn.thread_id.as_str(), append.turn.turn_id.as_str()],
        |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
    ).context("message append has no durable owner")?;
    ensure!(
        item == append.item.as_str(),
        "message append crosses native item ownership"
    );
    let incoming = i64::try_from(append.sequence)?;
    let offset = i64::try_from(append.offset)?;
    if sequence >= incoming {
        let stored: Option<(i64, String)> = connection
            .query_row(
                "SELECT byte_offset,text FROM exchange_message_chunk
             WHERE exchange_id=?1 AND turn_id=?2 AND message_id=?3 AND sequence=?4",
                params![exchange_id, append.turn_id, append.message_id, incoming],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?;
        ensure!(
            stored
                .as_ref()
                .is_some_and(|(position, text)| *position == offset && *text == append.text),
            "message append conflicts with a committed sequence"
        );
        return Ok(());
    }
    ensure!(
        state == "streaming" && bytes == offset && sequence.checked_add(1) == Some(incoming),
        "message append does not follow its committed offset and sequence"
    );
    connection.execute(
        "INSERT INTO exchange_message_chunk VALUES (?1,?2,?3,?4,?5,?6)",
        params![
            exchange_id,
            append.turn_id,
            append.message_id,
            incoming,
            offset,
            append.text
        ],
    )?;
    let next = append
        .offset
        .checked_add(append.text.len())
        .context("message byte count overflow")?;
    connection.execute(
        "UPDATE exchange_message SET bytes=?4,sequence=?5,elapsed_ms=max(elapsed_ms,?6)
         WHERE exchange_id=?1 AND turn_id=?2 AND message_id=?3",
        params![
            exchange_id,
            append.turn_id,
            append.message_id,
            i64::try_from(next)?,
            incoming,
            i64::try_from(append.elapsed_ms)?
        ],
    )?;
    Ok(())
}
