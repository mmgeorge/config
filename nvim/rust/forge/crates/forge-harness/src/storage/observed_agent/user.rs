use anyhow::{Result, ensure};
use rusqlite::{Connection, params};

use crate::exchange::MessageUpdate;
use crate::turn::{Message, MessageKind};

use super::exchange::TurnOwner;
use super::source;

/// One user item and its original source position or newly admitted tail slot.
pub(crate) struct UserMessage {
    pub(crate) exchange_id: String,
    pub(crate) elapsed_ms: u64,
    pub(crate) source_count: usize,
    pub(crate) source_predecessor: Option<String>,
    pub(crate) item_count: usize,
    pub(crate) source: UserSource,
    pub(crate) update: MessageUpdate,
    pub(crate) message: Message,
}

#[derive(Clone, Copy)]
pub(crate) enum UserSource {
    Absent,
    Retained,
    Append { follow_up_at_ms: Option<i64> },
}

/// Preserve a user item's consumption anchor or admit foreign text at the current source tail.
pub(super) fn commit(
    connection: &Connection,
    owner: &TurnOwner,
    update: MessageUpdate,
    message: Message,
    previously_visible: bool,
    now_ms: i64,
) -> Result<UserMessage> {
    debug_assert_eq!(message.kind(), MessageKind::User);
    let item = message.provider_id().as_str();
    let source_predecessor = source::predecessor(connection, &owner.id, owner.source_count)?;
    let has_source: bool = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM observed_source_node WHERE exchange_id=?1 AND native_item_id=?2)",
        params![owner.id, item],
        |row| row.get(0),
    )?;
    let submission = message.submission_id();
    let text = match update.append() {
        // If the unanchored prefix already contains text, it opens with a Forge block.
        // Otherwise the prefix is whitespace, so the delta determines the message's source.
        Some(append) => (!previously_visible).then_some(append.text.as_str()),
        None => Some(message.text()),
    };
    let source = if has_source {
        UserSource::Retained
    } else if let Some(submission) = submission {
        if !matches!(&update, MessageUpdate::Started(_)) {
            // An attributed start establishes its anchor or identifies an existing echo.
            UserSource::Absent
        } else {
            let already_anchored: bool = connection.query_row(
                "SELECT EXISTS(SELECT 1 FROM observed_item_record AS item
                 JOIN observed_source_node AS source ON source.exchange_id=item.exchange_id
                   AND source.native_item_id=item.item_id
                 WHERE item.exchange_id=?1 AND item.kind='message'
                   AND json_type(item.projection,'$.content.submission_id')='text'
                   AND json_extract(item.projection,'$.content.submission_id')=?2)",
                params![owner.id, submission.as_str()],
                |row| row.get(0),
            )?;
            if already_anchored {
                UserSource::Absent
            } else {
                UserSource::Append {
                    follow_up_at_ms: follows_response(connection, &owner.id)?.then_some(now_ms),
                }
            }
        }
    } else if text.is_some_and(|text| {
        !text.trim().is_empty() && !forge_provider_api::forge::opens_with_block(text)
    }) {
        UserSource::Append {
            follow_up_at_ms: None,
        }
    } else {
        UserSource::Absent
    };
    if let UserSource::Append { follow_up_at_ms } = source {
        let id = format!("{}:content:{}", owner.turn_id, message.id());
        source::write_node(
            connection,
            &owner.id,
            owner.source_count,
            &id,
            Some(item),
            None,
            None,
        )?;
        if let Some(at) = follow_up_at_ms {
            let changed = connection.execute(
                "UPDATE observed_exchange_record SET payload=json_set(payload,'$.follow_up_anchors',
                     json_patch(coalesce(json_extract(payload,'$.follow_up_anchors'),'{}'),json_object(?2,?3)))
                 WHERE id=?1 AND (json_type(payload,'$.follow_up_anchors') IS NULL
                     OR json_type(payload,'$.follow_up_anchors')='object')
                   AND NOT EXISTS(SELECT 1 FROM json_each(payload,'$.follow_up_anchors') WHERE key=?2)",
                params![owner.id, id, at],
            )?;
            ensure!(
                changed == 1,
                "observed follow-up changed its original source"
            );
        }
        let changed = connection.execute(
            "UPDATE observed_exchange_record SET source_count=source_count+1 WHERE id=?1 AND source_count=?2",
            params![owner.id, i64::try_from(owner.source_count)?],
        )?;
        ensure!(
            changed == 1,
            "observed user message changed its durable source tail"
        );
    }
    Ok(UserMessage {
        exchange_id: owner.id.clone(),
        elapsed_ms: owner.elapsed_ms.max(owner.clock.elapsed(now_ms)),
        source_count: owner.source_count,
        source_predecessor,
        item_count: owner.item_count,
        source,
        update,
        message,
    })
}

fn follows_response(connection: &Connection, exchange_id: &str) -> Result<bool> {
    Ok(connection.query_row(
        "WITH response AS (
             SELECT source.ordinal, json_array_length(item.projection,'$.pending_check_results') AS pending
             FROM observed_source_node AS source JOIN observed_item_record AS item
               ON item.exchange_id=source.exchange_id AND item.item_id=source.native_item_id
             WHERE item.exchange_id=?1 AND source.boundary='barrier' AND item.kind='message'
               AND json_extract(item.projection,'$.content.classification.role')='response'
               AND json_extract(item.projection,'$.has_visible_text')=1
               AND json_extract(item.projection,'$.state')='completed'
             ORDER BY item.ordinal DESC LIMIT 1
         ) SELECT EXISTS(SELECT 1 FROM response WHERE coalesce(response.pending,0)=0 AND NOT EXISTS(
             SELECT 1 FROM observed_exchange_record AS exchange
             CROSS JOIN json_each(exchange.payload,'$.follow_up_anchors') AS marker
             CROSS JOIN observed_source_node AS source
             WHERE exchange.id=?1 AND source.exchange_id=exchange.id AND source.node_id=marker.key
               AND source.ordinal>=response.ordinal))",
        [exchange_id],
        |row| row.get(0),
    )?)
}

#[cfg(test)]
mod tests {
    use super::super::{
        NativeEventSource, ObservedAgentCommit, ObservedAgentContent, SqliteStore, load,
    };
    use super::UserSource;
    use anyhow::{Context, Result};
    use forge_provider_api::agent::{AgentDelegation, AgentDescription, AgentId};
    use forge_provider_api::turn::TurnStarted;
    use forge_provider_api::{
        AgentMessageRole, AgentMessageStart, BindingId, EventSequence, ItemCompletion, ItemEvent,
        ItemId, ItemStart, MessageClassification, MessageCompletion, MessageItemEvent,
        MessageOutcome, ProviderEvent, SubmissionId, TurnAddress, TurnEvent, UserMessageStart,
    };

    use crate::provider::{InvocationScope, ScopeOwner, ThreadOwner};
    use crate::session::SessionStore;
    use crate::timeline::stream::{TimelineOperation, TimelineStream};
    use crate::timeline::{TimelineEntry, TimelineProjector};
    use crate::turn::{MessageKind, MessageState};

    #[test]
    fn user_message_source_and_text_survive_unrelated_chunk_gap() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        if store.uses_event_history() {
            // The legacy observation store owns these provider-native user messages.
            return Ok(());
        }
        store.save_session(&crate::storage::test::session("session", "D:/work"))?;
        let parent = InvocationScope::new(ThreadOwner::root("session"), "exchange");
        let child = AgentId::new("child")?;
        let invocation = InvocationScope::new(
            ThreadOwner::new("session".into(), child.clone())?,
            "exchange",
        );
        let address = TurnAddress {
            thread_id: invocation.owner().thread_id(),
            turn_id: invocation.turn_id()?,
            scope: invocation.clone(),
        };
        let description = AgentDescription {
            parent_agent_id: Some(parent.owner().agent_id().clone()),
            delegation: Some(AgentDelegation {
                parent_thread_id: parent.owner().thread_id(),
                parent_turn_id: parent.turn_id()?,
                parent_item_id: None,
            }),
            thread_id: Some(address.thread_id.clone()),
            definition: None,
            nickname: None,
            task: None,
        };
        let binding = BindingId::new("binding")?;
        let association = crate::provider::test_support::observed_agent_fixture(
            binding.clone(),
            parent,
            vec![(child.clone(), description, Some(address.clone()))],
            child,
            Some(address.turn_id.clone()),
        )?;
        let scope = invocation.into();
        let apply = |store: &mut SqliteStore, sequence, event| {
            store.observe_addressed_native_agent_event(
                &association,
                &NativeEventSource {
                    binding_id: binding.clone(),
                    sequence: EventSequence::new(sequence),
                },
                &scope,
                &event,
                i64::try_from(sequence)?,
            )
        };
        let item = |id: &str, event| -> Result<ProviderEvent> {
            Ok(ProviderEvent::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: ItemId::new(id)?,
                event,
            })
        };
        let completed = |text: &str| MessageCompletion {
            text: text.to_owned().into(),
            outcome: MessageOutcome::Completed,
        };
        apply(
            &mut store,
            1,
            ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(1)),
            },
        )?;
        apply(
            &mut store,
            2,
            item(
                "response",
                ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                    text: "Original response".to_owned().into(),
                    classification: MessageClassification::Known(AgentMessageRole::Response),
                })),
            )?,
        )?;
        apply(
            &mut store,
            3,
            item(
                "response",
                ItemEvent::Completed(ItemCompletion::AgentMessage(completed("Original response"))),
            )?,
        )?;
        let before = load(store.connection(), &binding, association.agent_id())?
            .context("missing observed child")?;
        let exchange_id = before.exchanges()[0].id.clone();
        let mut stream = TimelineStream::new("session".into());
        stream.initialize(TimelineProjector::with_observed_agents(
            vec![TimelineEntry::Exchange {
                id: "exchange".into(),
                created_at_ms: 0,
                exchange: Box::new(crate::storage::test::running_exchange("exchange")),
                agent_by_id: Default::default(),
            }],
            vec![before],
            &Default::default(),
        )?)?;
        store.connection().execute(
            "UPDATE observed_item_chunk SET byte_offset=1 WHERE exchange_id=?1 AND item_id='response'",
            [&exchange_id],
        )?;
        assert!(load(store.connection(), &binding, association.agent_id()).is_err());

        let start = |text: &str, submission_id| {
            ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
                text: text.into(),
                submission_id,
            }))
        };
        let append = |text: &str| ItemEvent::Message {
            event: MessageItemEvent::Delta(text.into()),
        };
        let complete =
            |text: &str| ItemEvent::Completed(ItemCompletion::UserMessage(completed(text)));
        let author = SubmissionId::try_from("first-submission")?;
        for (sequence, id, event, changed, streamed) in [
            (4, "unread", start("  ", None), false, None),
            (5, "other", start("Earlier foreign input", None), true, None),
            (
                6,
                "unread",
                append("Later text"),
                true,
                Some("  Later text"),
            ),
            (
                7,
                "unread",
                complete("Authoritative text"),
                true,
                Some("Authoritative text"),
            ),
            (8, "forge", start("<forge>notice", None), false, None),
            (9, "forge", append("</forge>"), false, None),
            (10, "forge", complete("Foreign final snapshot"), true, None),
            (
                11,
                "anchor",
                start("Forge submission", Some(author.clone())),
                false,
                None,
            ),
            (
                12,
                "duplicate",
                start("Duplicate echo", Some(author)),
                false,
                None,
            ),
            (
                13,
                "second",
                start(
                    "Another submission",
                    Some(SubmissionId::try_from("second-submission")?),
                ),
                false,
                None,
            ),
            (
                14,
                "other",
                append(" λ"),
                true,
                Some("Earlier foreign input λ"),
            ),
            (15, "other", complete(" "), true, Some(" ")),
        ] {
            let ObservedAgentCommit::Content {
                previous,
                head,
                change,
            } = apply(&mut store, sequence, item(id, event)?)?
            else {
                anyhow::bail!("expected a user message receipt for {id}");
            };
            let ObservedAgentContent::UserMessage(receipt) = &change else {
                anyhow::bail!("expected an addressed receipt for {id}");
            };
            if sequence == 11 {
                assert!(matches!(
                    receipt.source,
                    UserSource::Append {
                        follow_up_at_ms: Some(11)
                    }
                ));
            }
            let patch = stream
                .update_observed_content(&previous, &head, change)?
                .context("user receipt rejected")?;
            if matches!(sequence, 7 | 14) {
                assert!(
                    matches!(patch.operation.as_slice(), [TimelineOperation::Message {
                    exchange_id: owner, message_kind: MessageKind::User, layout_changed: false, ..
                }] if owner == &exchange_id)
                );
            } else if changed {
                assert!(
                    matches!(patch.operation.as_slice(), [TimelineOperation::Replace { entry, .. }] if entry.changed_exchange.as_deref() == Some(exchange_id.as_str()))
                );
            } else {
                assert!(patch.operation.is_empty());
            }
            if let Some(text) = streamed {
                let message = stream
                    .projected_message(0, &exchange_id, &address, &ItemId::new(id)?)
                    .context("missing projected item")?;
                assert_eq!(message.text(), text);
            }
        }

        store.connection().execute(
            "UPDATE observed_item_chunk SET byte_offset=0 WHERE exchange_id=?1 AND item_id='response'",
            [&exchange_id],
        )?;
        let after = load(store.connection(), &binding, association.agent_id())?
            .context("missing observed child")?;
        let durable = &after.exchanges()[0];
        let projected = stream
            .projected_exchange(0, &exchange_id)
            .context("missing projected exchange")?;
        for exchange in [durable, projected] {
            let nodes = (0..exchange.source_node_count())
                .map(|position| {
                    let node = exchange
                        .source_node(position)
                        .context("missing source node")?;
                    let message = exchange
                        .message_for_node(node)
                        .context("missing source message")?;
                    Ok((message.provider_id().as_str(), exchange.displays_node(node)))
                })
                .collect::<Result<Vec<_>>>()?;
            assert_eq!(
                nodes,
                [
                    ("response", true),
                    ("other", true),
                    ("unread", true),
                    ("forge", true),
                    ("anchor", false),
                    ("second", false)
                ]
            );
            let unread = exchange.turn[0]
                .provider_message(&ItemId::new("unread")?)
                .context("missing completed message")?;
            assert_eq!(unread.text(), "Authoritative text");
            assert_eq!(unread.state(), MessageState::Completed);
            assert_eq!(
                exchange
                    .follow_up_anchors
                    .values()
                    .copied()
                    .collect::<Vec<_>>(),
                [11]
            );
        }
        Ok(())
    }
}
