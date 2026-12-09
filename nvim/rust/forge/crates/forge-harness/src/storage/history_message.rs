use anyhow::{Context, Result};

use crate::exchange::{Exchange, MessageAppend, MessageUpdate};

use super::{SqliteStore, writer::WriteScope};

impl SqliteStore {
    /// Commit a streamed message range before it reaches the live timeline.
    pub(crate) fn save_message_append(
        &self,
        exchange: &Exchange,
        append: std::sync::Arc<MessageAppend>,
    ) -> Result<()> {
        let session_id = exchange.session_id.clone();

        self.connection.writer(&self.data_root)?.commit_scoped(
            WriteScope::Session(exchange.session_id.clone()),
            move |transaction| {
                super::event_store::commit_message_append(transaction, &session_id, &append)
            },
        )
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

        let writer = self.connection.writer(&self.data_root)?;
        let occurred_at_ms = crate::provider::retry::now_ms();
        writer.commit_borrowed(
            WriteScope::Session(exchange.session_id.clone()),
            |transaction| {
                super::event_store::commit_message(transaction, exchange, occurred_at_ms, update)
            },
        )?;
        Ok(true)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use forge_provider_api::{
        AgentMessageStart, ItemEvent, ItemId, ItemStart, MessageClassification, MessageItemEvent,
        ProviderEvent, TurnAddress, TurnEvent, turn::TurnStarted,
    };
    use rusqlite::params;

    fn message_exchange(store: &mut SqliteStore, id: &str) -> Result<Exchange> {
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange(id);
        {
            store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        }
        Ok(exchange)
    }

    fn start_message_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
    ) -> Result<()> {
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
        assert!(store.save_native_turn_start(exchange, &start, &[])?);
        Ok(())
    }

    #[test]
    fn message_appends_validate_offsets_and_keep_the_durable_prefix() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;

        let mut exchange = message_exchange(&mut store, "active")?;
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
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
        {
            assert!(store.save_addressed_item_admission(&exchange, Some(&opened), None)?);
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
        assert_eq!(append.character_offset, 1);
        assert_eq!(append.sequence, 1);

        let connection = store.connection();
        let commit = |append: &MessageAppend| -> Result<()> {
            let transaction = connection.unchecked_transaction()?;
            {
                super::super::event_store::commit_message_append(&transaction, "session", append)?;
            }
            transaction.commit()?;
            Ok(())
        };
        append.offset += 1;
        assert!(commit(&append).is_err());
        append.offset -= 1;
        append.character_offset += 1;
        assert!(commit(&append).is_err());
        append.character_offset -= 1;
        commit(&append)?;
        assert!(commit(&append).is_err());
        append.text.push('!');
        assert!(commit(&append).is_err());
        append.text.pop();
        append.offset += append.text.len();
        {
            append.offset += 1;
        }
        assert!(commit(&append).is_err());

        let (state, bytes, characters): (i64, i64, i64) = connection.query_row(
            "SELECT state, text_end_byte, text_end_character FROM exchange_text WHERE item_id = ?1",
            [&append.message_id],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
        assert_eq!((state, bytes, characters), (0, 5, 3));
        {
            let mut chunks = connection.prepare(
                "SELECT byte_offset FROM content_chunk WHERE stream_id = ?1 ORDER BY byte_offset",
            )?;
            let offsets = chunks
                .query_map([format!("message:{}", append.message_id)], |row| {
                    row.get::<_, i64>(0)
                })?
                .collect::<rusqlite::Result<Vec<_>>>()?;
            assert_eq!(offsets, [0, 2]);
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
        {
            assert!(store.save_addressed_message_lifecycle(&exchange, completed.message.as_ref())?);
        }
        let completion: (i64, i64) = store.connection().query_row(
            "SELECT state, text_end_byte FROM exchange_text WHERE item_id = ?1",
            [&append.message_id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        assert_eq!(completion, (1, 0));
        let chunk_count: i64 = store.connection().query_row(
            "SELECT count(*) FROM content_chunk WHERE stream_id = ?1",
            [format!("message:{}", append.message_id)],
            |row| row.get(0),
        )?;
        assert_eq!(chunk_count, 0);
        Ok(())
    }

    #[test]
    fn addressed_message_lifecycle_keeps_header_and_orders_final_text_after_appends() -> Result<()>
    {
        use forge_provider_api::{
            AgentMessageRole, ItemCompletion, MessageCompletion, MessageOutcome,
        };

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;

        let mut exchange = message_exchange(&mut store, "active")?;
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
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
            {
                assert!(store.save_addressed_item_admission(
                    &exchange,
                    opened.message.as_ref(),
                    None
                )?);
            }
        }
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
        {
            assert!(replay?);
        }
        let retained: (i64, i64, i64, i64, String) = store.connection().query_row(
            "SELECT state, text_end_byte, text_end_character, display_at_ms, content_json
             FROM exchange_text WHERE exchange_id = ?1 AND native_item_id = ?2",
            params![exchange.id, item.as_str()],
            |row| {
                Ok((
                    row.get(0)?,
                    row.get(1)?,
                    row.get(2)?,
                    row.get(3)?,
                    row.get(4)?,
                ))
            },
        )?;
        assert_eq!(
            (retained.0, retained.1, retained.2, retained.3),
            (0, 4, 2, 10)
        );
        assert_eq!(
            serde_json::from_str::<crate::turn::MessageContent>(&retained.4)?,
            crate::turn::MessageContent::Agent {
                classification: MessageClassification::Known(AgentMessageRole::Response),
            }
        );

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
        let retained: (i64, i64, String) = store.connection().query_row(
            "SELECT state, display_at_ms, stream_id
             FROM exchange_text WHERE exchange_id = ?1 AND native_item_id = ?2",
            params![exchange.id, item.as_str()],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
        assert_eq!((retained.0, retained.1), (1, 10));
        let body: Vec<u8> = store.connection().query_row(
            "SELECT bytes FROM content_chunk WHERE stream_id = ?1 AND byte_offset = 0",
            [&retained.2],
            |row| row.get(0),
        )?;
        assert_eq!(body, "éω".as_bytes());
        let started_at: i64 = store.connection().query_row(
            "SELECT started_at_ms FROM turn WHERE id = ?1",
            [address.scope.turn_id.as_str()],
            |row| row.get(0),
        )?;
        assert_eq!(started_at, 10);
        let current_state: i64 = store.connection().query_row(
            "SELECT state FROM exchange_text WHERE exchange_id = ?1 AND native_item_id = ?2",
            params![exchange.id, current.as_str()],
            |row| row.get(0),
        )?;
        assert_eq!(current_state, 0);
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
        let current_state: i64 = store.connection().query_row(
            "SELECT state FROM exchange_text WHERE exchange_id = ?1 AND native_item_id = ?2",
            params![exchange.id, current.as_str()],
            |row| row.get(0),
        )?;
        assert_eq!(current_state, 1);
        Ok(())
    }
}
