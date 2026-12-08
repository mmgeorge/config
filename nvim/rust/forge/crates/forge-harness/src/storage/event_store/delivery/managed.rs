use std::sync::Arc;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    agent::{Agent, AgentMessage, MessageDelivery},
    storage::SqliteStore,
};

use super::super::{content, exchange::ExchangeOwner, session};
use super::{Delivery, Kind, Opening, RecipientDelivery, Route, Source, Transition, read_event};

/// Describe the input evidence available when an assignment ends.
#[derive(Clone, Copy)]
pub(in crate::storage::event_store) enum AttachmentSettlement {
    /// Keep input available after an unstarted or abandoned assignment.
    Return,
    /// Confirm the attachments of a started assignment collected by its owner.
    Acknowledge,
}

impl SqliteStore {
    /// Read one managed message by its recipient and authenticated operation identity.
    pub(in crate::storage) fn event_agent_message(
        &self,
        child: &str,
        id: &str,
    ) -> Result<Option<AgentMessage>> {
        self.read_snapshot(|| message(&self.connection, child, id))
    }

    /// Store the authored message once and preserve the original receipt on retries.
    pub(in crate::storage) fn event_append_agent_message(
        &mut self,
        root: &str,
        child: &str,
        id: String,
        text: Arc<String>,
        delivery: MessageDelivery,
        now_ms: i64,
    ) -> Result<(AgentMessage, bool)> {
        ensure!(
            delivery != MessageDelivery::Attached,
            "message must await or confirm steering"
        );
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        require_child(&transaction, root, child)?;
        if let Some(previous) = message(&transaction, child, &id)? {
            ensure!(
                previous.message == text,
                "operation identity was reused for a different informational message"
            );
            return Ok((previous, false));
        }
        let stream_id = format!(
            "managed-message:{}",
            serde_json::to_string(&(child, id.as_str()))?
        );
        if !text.is_empty() {
            content::append(&transaction, &stream_id, 0, text.as_str())?;
        }
        let recipient = RecipientDelivery {
            session_id: child,
            delivery_id: &id,
        };
        let opened = recipient.open(
            &transaction,
            now_ms,
            None,
            &Opening {
                operation_id: id.clone(),
                source: Source::ChildMessage {
                    sender_session_id: root.to_owned(),
                },
            },
            Some(&stream_id),
        )?;
        if delivery == MessageDelivery::Steered {
            recipient.transition(&transaction, now_ms, opened, Transition::Acknowledge)?;
        } else {
            ensure!(
                recipient.latest(&transaction, i64::MAX)?.event_id == opened,
                "managed message opening was lost"
            );
        }
        let record = AgentMessage {
            id,
            ordinal: u64::try_from(opened)?,
            message: text,
            delivery,
            task_id: None,
            created_at_ms: now_ms,
        };
        transaction.commit()?;
        Ok((record, true))
    }

    /// Route queued messages to the admitted execution in the same child session.
    pub(in crate::storage) fn event_attach_agent_messages(
        &mut self,
        agent: &Agent,
        task_id: &str,
        message_ids: &[String],
    ) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        require_child(&transaction, &agent.session_id, &agent.id)?;
        let parent: String = transaction.query_row(
            "SELECT parent.session_id FROM exchange AS child
             JOIN exchange AS parent ON parent.id = child.assigning_exchange_id
             WHERE child.id = ?1 AND child.session_id = ?2",
            params![task_id, agent.id],
            |row| row.get(0),
        )?;
        ensure!(
            super::super::session::record::subagent_root(&transaction, &parent)?
                == agent.session_id,
            "managed inbox task is outside its child"
        );
        let exchange = super::super::exchange::ExchangeOwner {
            session_id: &agent.id,
            exchange_id: task_id,
        };
        match exchange.state(&transaction)? {
            crate::exchange::ExchangeState::Queued => {
                exchange.start(&transaction, agent.updated_at_ms)?;
            }
            crate::exchange::ExchangeState::Running => {}
            _ => anyhow::bail!("managed assignment cannot start after settlement"),
        }
        for id in message_ids {
            let recipient = RecipientDelivery {
                session_id: &agent.id,
                delivery_id: id,
            };
            let latest = recipient.latest(&transaction, i64::MAX)?;
            if Kind::parse(&latest.kind)? == Kind::Attached
                && latest.exchange_id.as_deref() == Some(task_id)
            {
                continue;
            }
            recipient.transition(
                &transaction,
                agent.updated_at_ms,
                latest.event_id,
                Transition::Attach(task_id),
            )?;
        }
        transaction.commit()?;
        Ok(())
    }
}

/// Settle the assignment's attached messages before capturing its close boundary.
///
/// Returned messages keep their original inbox order. Acknowledgement clears a
/// message's pending identity. Roll back the caller's transaction if a transition fails.
pub(in crate::storage::event_store) fn settle_assignment(
    connection: &Connection,
    exchange: ExchangeOwner<'_>,
    occurred_at_ms: i64,
    deliveries: &mut Vec<Delivery>,
    settlement: AttachmentSettlement,
) -> Result<()> {
    let attached = |delivery: &Delivery| {
        matches!(&delivery.opening.source, Source::ChildMessage { .. })
            && matches!(&delivery.route, Route::Attached(id) if id == exchange.exchange_id)
    };
    for delivery in deliveries.iter_mut().filter(|delivery| attached(delivery)) {
        let recipient = RecipientDelivery {
            session_id: exchange.session_id,
            delivery_id: &delivery.identity.delivery_id,
        };
        let transition = match settlement {
            AttachmentSettlement::Return => Transition::Return,
            AttachmentSettlement::Acknowledge => Transition::Acknowledge,
        };
        let event_id = recipient.transition(
            connection,
            occurred_at_ms,
            delivery.latest_event_id,
            transition,
        )?;
        if matches!(settlement, AttachmentSettlement::Return) {
            delivery.route = Route::Inbox;
            delivery.latest_event_id = event_id;
        }
    }
    if matches!(settlement, AttachmentSettlement::Acknowledge) {
        deliveries.retain(|delivery| !attached(delivery));
    }
    Ok(())
}

fn require_child(connection: &Connection, root: &str, child: &str) -> Result<()> {
    let child =
        session::get(connection, child)?.context("managed inbox has no admitted child identity")?;
    ensure!(
        matches!(child.parent, session::SessionParent::Subagent(_))
            && session::record::subagent_root(connection, &child.id)? == root,
        "managed inbox crosses agent tree ownership"
    );
    Ok(())
}

/// Restore pending managed messages in their original recipient order.
pub(in crate::storage::event_store) fn inbox(
    connection: &Connection,
    child: &str,
) -> Result<Vec<AgentMessage>> {
    let mut statement = connection.prepare_cached(
        "SELECT item_id FROM session_event WHERE session_id = ?1
         AND kind GLOB 'delivery_*' AND kind = 'delivery_opened'
         AND json_extract(details, '$.source.kind') = 'child_message' ORDER BY event_id",
    )?;
    let ids = statement
        .query_map([child], |row| row.get::<_, String>(0))?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    ids.into_iter()
        .filter_map(|id| message(connection, child, &id).transpose())
        .collect()
}

fn message(connection: &Connection, child: &str, id: &str) -> Result<Option<AgentMessage>> {
    let opening = connection
        .query_row(
            "SELECT event_id, item_id, exchange_id, kind, details, stream_id, occurred_at_ms, turn_id
         FROM session_event WHERE session_id = ?1 AND item_id = ?2
           AND kind GLOB 'delivery_*' ORDER BY event_id LIMIT 1",
            params![child, id],
            read_event,
        )
        .optional()?;
    let Some(opening) = opening else {
        return Ok(None);
    };
    let details: Opening = serde_json::from_str(&opening.details)?;
    ensure!(
        Kind::parse(&opening.kind)? == Kind::Opened
            && matches!(details.source, Source::ChildMessage { .. }),
        "operation does not identify a managed message"
    );
    let stream = opening
        .stream_id
        .context("managed message has no authored content")?;
    let bytes = content::read_bytes(connection, &stream, 0, usize::MAX)?;
    let latest = RecipientDelivery {
        session_id: child,
        delivery_id: id,
    }
    .latest(connection, i64::MAX)?;
    let delivery = match Kind::parse(&latest.kind)? {
        Kind::Opened | Kind::Returned => MessageDelivery::Queued,
        Kind::Attached => MessageDelivery::Attached,
        Kind::Acknowledged if latest.exchange_id.is_some() => MessageDelivery::Attached,
        Kind::Acknowledged => MessageDelivery::Steered,
        Kind::Retired => return Ok(None),
    };
    Ok(Some(AgentMessage {
        id: id.to_owned(),
        ordinal: u64::try_from(opening.event_id)?,
        message: Arc::new(String::from_utf8(bytes.content)?),
        delivery,
        task_id: (delivery == MessageDelivery::Attached)
            .then_some(latest.exchange_id)
            .flatten(),
        created_at_ms: opening.occurred_at_ms,
    }))
}
