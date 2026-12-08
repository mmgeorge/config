use anyhow::{Context, Result, ensure};

use serde_json::Value;

use crate::exchange::{Exchange, ExchangeNode, ToolClock};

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

struct TurnItemIdentity<'item> {
    native: &'item str,
}

fn item_identity<'item>(
    turn: &'item Turn,
    item: &'item TurnItem,
) -> Result<TurnItemIdentity<'item>> {
    Ok(match item {
        TurnItem::Message { id } => TurnItemIdentity {
            native: turn
                .message(id)
                .context("turn item has no admitted message")?
                .provider_id()
                .as_str(),
        },
        TurnItem::Tool { id } => TurnItemIdentity { native: id },
    })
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
        {
            return self.save_event_retained_read_rows(
                session_id,
                address,
                evidence,
                settled_only,
                now_ms,
            );
        }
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
        {
            return self.save_event_read_rows(exchange, address, predecessor, rows);
        }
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
        let Some(ExchangeNode::TurnContent {
            turn_id,
            item: source_item,
            ..
        }) = source_count
            .checked_sub(1)
            .and_then(|index| exchange.source_node(index))
        else {
            return Ok(false);
        };
        if turn_id != turn.id() || source_item != &turn.items()[position] {
            return Ok(false);
        }
        self.settle_write_behind();
        if let Some(update) = message {
            let message = turn
                .provider_message(native)
                .context("admitted message is missing")?;
            if message.kind() == crate::turn::MessageKind::User {
                return Ok(false);
            }
            self.event_save_message(exchange, update)?;
            return Ok(true);
        }
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let tool = tool.context("expected admitted tool")?;
        self.event_admit_tool(exchange, &tool.call, checklist)?;
        Ok(true)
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
    fn addressed_admission_restores_interleaved_order_and_rolls_back_failed_stream_creation()
    -> Result<()> {
        use super::super::{SqliteStore, test};
        use forge_provider_api::{TurnEvent, turn::TurnStarted};

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        let session = test::session("session", "D:/work");
        store.save_session(&session)?;
        let mut exchange = test::running_exchange("1");
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
        let scope = address.scope.clone().into();

        {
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
        let stale_boundary = { "rollback history or provider boundary changed before commit" };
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
        {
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
        let loaded = {
            // Address resolution keeps history bodies out of the live metadata read.
            store
                .load_exchange(&addressed.id)?
                .context("durable transcript")?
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
        let expected_output = { "initial bytes" };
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
