use anyhow::{Context, Result};
use rusqlite::params;

use crate::exchange::{Exchange, MessageAppend, MessageUpdate};

use super::{SqliteStore, writer::WriteScope};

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
        assert!(store.save_native_turn_start(exchange, &start)?);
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
        assert_eq!(append.sequence, 1);

        let connection = store.connection();
        let commit = |append: &MessageAppend| -> Result<()> {
            let transaction = connection.unchecked_transaction()?;
            {
                super::super::event_store::commit_message_append(
                    &transaction,
                    "session",
                    12,
                    append,
                )?;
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
        {
            append.offset += 1;
        }
        assert!(commit(&append).is_err());

        let loaded = { store.load_exchange(&exchange.id)? }.context("durable message owner")?;
        assert_eq!(loaded.turn[0].messages()[0].text(), "é λ");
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
        let trigger = {
            "CREATE TEMP TRIGGER forbid_message_history_rewrite BEFORE UPDATE ON session_event
             BEGIN SELECT RAISE(ABORT,'message lifecycle rewrote an indexed event'); END;"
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
        {
            assert!(replay?);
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
        {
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
        let session_id = exchange.session_id.clone();

        let occurred_at_ms = crate::provider::retry::now_ms();
        let ticket = self.connection.writer(&self.data_root)?.enqueue(
            WriteScope::Session(exchange.session_id.clone()),
            move |transaction| {
                {
                    super::event_store::commit_message_append(
                        transaction,
                        &session_id,
                        occurred_at_ms,
                        &append,
                    )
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
        {
            self.event_save_message(exchange, update)?;
            return Ok(true);
        }
    }
}
