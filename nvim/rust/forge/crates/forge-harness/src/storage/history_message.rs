use anyhow::{Context, Result, ensure};

use crate::exchange::{Exchange, MessageChange, MessageUpdate};
use crate::turn::{MessageKind, MessageState};

use super::SqliteStore;

impl SqliteStore {
    /// Commit a correlated echo with its input, keeping ordinary stream deltas resident.
    pub(crate) fn save_message(&mut self, source: &Exchange, edit: &MessageChange) -> Result<()> {
        let update = &edit.update;
        if update.append().is_some_and(|append| !append.may_change_input_ownership) {
            return Ok(());
        }
        let (turn, item) = update.address();
        let message = source.turn_by_address(turn)
            .and_then(|owner| owner.provider_message(item))
            .context("accepted message lost its original owner")?;
        if message.submission_id().is_some() {
            let placement = edit.input.as_ref().map(|input| &input.edit);
            let empty = Default::default();
            ensure!(
                self.save_addressed_native_input(source, Some((update, placement.unwrap_or(&empty))))?,
                "native message lost its submission receipt"
            );
            return Ok(());
        }
        if matches!(update, MessageUpdate::Appended(_))
            || (!matches!(update, MessageUpdate::Started(_)) && message.state() == MessageState::Streaming)
        {
            return Ok(());
        }
        if let Some(failure) = self.history_write_failure(&source.session_id) {
            return Err(failure.into());
        }
        if matches!(update, MessageUpdate::Started(_)) && message.kind() != MessageKind::User {
            ensure!(
                self.save_addressed_item_admission(source, Some(update), None)?,
                "message admission lost its original owner"
            );
            return Ok(());
        }
        // A foreign echo can acquire its first visible row after its original message admission.
        self.event_save_message(source, update)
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
        if message.state() == crate::turn::MessageState::Streaming {
            return Ok(true);
        }

        self.event_save_message(exchange, update)?;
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
        let start = crate::exchange::fixture::start(exchange, &address.scope.clone().into(),
                &ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: TurnEvent::Started(TurnStarted::new(10)),
                })?
            .context("missing message owner's native start")?;
        assert!(store.save_native_turn_start(exchange, &start, &[])?);
        Ok(())
    }

    /// Persist an uncorrelated user item even when its first visible text arrives late.
    #[test]
    fn foreign_user_message_has_no_native_placement() -> Result<()> {
        use crate::exchange::{ExchangeChange, MessageAddress};
        use forge_provider_api::{ItemCompletion, MessageCompletion, MessageOutcome, UserMessageStart};

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let mut exchange = message_exchange(&mut store, "active")?;
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
        start_message_turn(&mut store, &mut exchange, &address)?;
        let owner = MessageAddress::new(address.clone(), ItemId::new("foreign")?);
        let source_start = exchange.source_node_count();
        for event in [
            ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
                text: String::new(),
                submission_id: None,
            })),
            ItemEvent::Message { event: MessageItemEvent::Delta("foreign input".into()) },
            ItemEvent::Completed(ItemCompletion::UserMessage(MessageCompletion {
                text: "foreign input".to_owned().into(),
                outcome: MessageOutcome::Completed,
            })),
        ] {
            let change = exchange.edit(&address.scope)?.apply_message(
                &owner, &event, 12, Vec::new(), |source, edit| store.save_message(source, edit),
            )?;
            let ExchangeChange::Message(change) = change else {
                anyhow::bail!("missing foreign user message")
            };
            assert!(change.input.is_none());
        }
        assert_eq!(exchange.source_node_count(), source_start + 1);
        let body: String = store.connection().query_row(
            "SELECT body FROM exchange_text WHERE native_item_id = 'foreign'",
            [],
            |row| row.get(0),
        )?;
        assert_eq!(body, "foreign input");
        Ok(())
    }

    #[test]
    fn message_appends_leave_the_saved_body_empty_until_completion() -> Result<()> {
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
        let opened = crate::exchange::fixture::message(exchange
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
            )?).context("missing message admission")?;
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
        let Some(crate::exchange::MessageUpdate::Appended(append)) = crate::exchange::fixture::message(observation) else {
            anyhow::bail!("expected an accepted append");
        };
        assert_eq!(append.offset, 2);
        assert_eq!(append.sequence, 1);
        let saved_body: Option<String> = store.connection().query_row(
            "SELECT body FROM exchange_text WHERE native_item_id = ?1",
            [append.item.as_str()],
            |row| row.get(0),
        )?;
        assert_eq!(saved_body, None);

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
            assert!(store.save_addressed_message_lifecycle(&exchange, crate::exchange::fixture::message(completed).as_ref())?);
        }
        let completion: (i64, i64) = store.connection().query_row(
            "SELECT state, text_end_byte FROM exchange_text WHERE native_item_id = ?1",
            [append.item.as_str()],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        assert_eq!(completion, (1, 0));
        let body: String = store.connection().query_row(
            "SELECT body FROM exchange_text WHERE native_item_id = ?1",
            [append.item.as_str()],
            |row| row.get(0),
        )?;
        assert!(body.is_empty());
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
                    crate::exchange::fixture::message(opened).as_ref(),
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
        let Some(MessageUpdate::Appended(_)) = crate::exchange::fixture::message(appended) else {
            anyhow::bail!("expected an accepted append");
        };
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
        let classified = crate::exchange::fixture::message(classified);
        assert!(store.save_addressed_message_lifecycle(&exchange, classified.as_ref())?);
        let replay = store.save_addressed_message_lifecycle(&exchange, classified.as_ref());
        {
            assert!(replay?);
        }
        let retained: (i64, i64, i64, String) = store.connection().query_row(
            "SELECT state, text_end_byte, display_at_ms, content_json
             FROM exchange_text WHERE exchange_id = ?1 AND native_item_id = ?2",
            params![exchange.id, item.as_str()],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
        )?;
        assert_eq!((retained.0, retained.1, retained.2), (0, 0, 10));
        assert_eq!(
            serde_json::from_str::<crate::turn::MessageContent>(&retained.3)?,
            crate::turn::MessageContent::Agent {
                classification: MessageClassification::Unclassified,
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
        assert!(store.save_addressed_message_lifecycle(&exchange, crate::exchange::fixture::message(completed).as_ref())?);
        let retained: (i64, i64, String) = store.connection().query_row(
            "SELECT state, display_at_ms, body
             FROM exchange_text WHERE exchange_id = ?1 AND native_item_id = ?2",
            params![exchange.id, item.as_str()],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
        assert_eq!((retained.0, retained.1), (1, 10));
        assert_eq!(retained.2, "éω");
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
                .save_addressed_message_lifecycle(&exchange, crate::exchange::fixture::message(current_completed).as_ref())?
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
