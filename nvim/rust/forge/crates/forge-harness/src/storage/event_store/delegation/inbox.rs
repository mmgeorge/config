//! Commit managed sends and attach a child's remaining inputs.

use std::sync::Arc;

use anyhow::{Context, Result, ensure};
use forge_provider_api::forge::{AgentMessage as ProviderMessage, ROOT_AGENT_PATH};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{
    agent::{Agent, AgentMessage, MessageDelivery, MessageOutcome},
    exchange::ExchangeState,
    storage::{SqliteStore, pending_messages},
};

use super::super::{admission::row_id, session, state_code::StateCode};

impl SqliteStore {
    /// Commit the original acknowledgement and owed input in one transaction.
    pub(in crate::storage) fn event_append_agent_message(
        &mut self,
        root: &str,
        child: &str,
        id: String,
        text: Arc<String>,
        task_id: Option<String>,
        now_ms: i64,
    ) -> Result<(AgentMessage, bool)> {
        let writer = self.connection.writer(&self.data_root)?.clone();
        writer.exclusive(|_| -> Result<(AgentMessage, bool)> {
            let transaction = self
                .connection
                .transaction_with_behavior(TransactionBehavior::Immediate)?;

            // Return the original command result even after acceptance removed its pending row.
            require_child(&transaction, root, child)?;
            if let Some(previous) = message(&transaction, child, &id)? {
                ensure!(
                    previous.message == text,
                    "operation identity was reused for a different informational message"
                );
                return Ok((previous, false));
            }
            let command_id = command_id(&id);
            let provider_message = ProviderMessage {
                from: ROOT_AGENT_PATH.to_owned(),
                text: Arc::clone(&text),
                task_id: task_id.clone(),
                sent_at_ms: Some(now_ms),
            };

            // Allocate the receipt and queue the exact provider message before publishing either.
            let ordinal: u64 = transaction.query_row(
                "INSERT INTO command_receipt (session_id, command_id, request_json, state)
             VALUES (?1, ?2, ?3, 'committed') RETURNING rowid",
                params![
                    child,
                    command_id,
                    serde_json::to_string(&(root, &provider_message))?
                ],
                |row| row.get(0),
            )?;
            let record = AgentMessage {
                id,
                ordinal,
                message: text,
                delivery: MessageDelivery::Queued,
                outcome: if task_id.is_some() {
                    MessageOutcome::Unconfirmed
                } else {
                    MessageOutcome::Pending
                },
                task_id,
                attached_task_id: None,
                created_at_ms: now_ms,
            };
            transaction.execute(
                "UPDATE command_receipt SET result_json = ?3 WHERE session_id = ?1 AND command_id = ?2",
                params![child, command_id, serde_json::to_string(&record)?],
            )?;
            let pending = pending_messages::PendingMessage::prepare_managed_message(
                AgentMessage::pending_id(child, &record.id),
                child.to_owned(),
                &provider_message,
            )?;
            pending_messages::enqueue(&transaction, &pending)?;
            transaction.commit()?;
            writer.publish_pending(pending);
            Ok((record, true))
        })?
    }

    /// Start only the child owned by the admitted assignment.
    pub(in crate::storage) fn event_start_managed_task(
        &mut self,
        agent: &Agent,
        task_id: &str,
    ) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let changed = transaction.execute(
            "UPDATE exchange SET state = ?3 WHERE id = ?1 AND session_id = ?2
                AND assignment_operation_id IS NOT NULL AND state IN (?3, ?4)",
            params![
                row_id(task_id)?,
                agent.id,
                StateCode(ExchangeState::Running),
                StateCode(ExchangeState::Queued)
            ],
        )?;
        ensure!(
            changed == 1,
            "managed assignment cannot start outside its child or after settlement"
        );
        transaction.commit()?;
        Ok(())
    }

    /// Save live evidence alongside admission and retire only an acknowledged input.
    pub(in crate::storage) fn event_settle_managed_message(
        &mut self,
        child: &str,
        message: &AgentMessage,
        outcome: MessageOutcome,
    ) -> Result<()> {
        let writer = self.connection.writer(&self.data_root)?.clone();
        writer.exclusive(|_| -> Result<()> {
            let transaction = self
                .connection
                .transaction_with_behavior(TransactionBehavior::Immediate)?;
            let id = AgentMessage::pending_id(child, &message.id);
            let changed = transaction.execute(
                "UPDATE command_receipt SET result_json = json_set(result_json, '$.outcome', json(?3))
                 WHERE session_id = ?1 AND command_id = ?2 AND state = 'committed'",
                params![child, command_id(&message.id), serde_json::to_string(&outcome)?],
            )?;
            ensure!(changed == 1, "managed message lost its admission receipt");
            if outcome == MessageOutcome::Steered {
                pending_messages::remove(&transaction, child, &id)?;
            }
            transaction.commit()?;
            if outcome == MessageOutcome::Steered {
                writer.publish_pending_removed(child, &id);
            }
            Ok(())
        })?
    }
}

/// Restore only the recipient's owed managed messages in preserved admission order.
pub(in crate::storage::event_store) fn inbox(
    connection: &Connection,
    child: &str,
) -> Result<Vec<AgentMessage>> {
    let mut statement = connection.prepare_cached(
        "SELECT receipt.result_json FROM pending_messages AS queued
         JOIN command_receipt AS receipt ON receipt.session_id = queued.recipient_session_id
             AND receipt.command_id = 'managed-send:' || substr(queued.id,
                 length('managed-message:' || length(?1) || ':' || ?1 || ':') + 1)
         WHERE queued.recipient_session_id = ?1 AND queued.id GLOB 'managed-message:*'
             AND receipt.state = 'committed'
         ORDER BY queued.rowid",
    )?;
    let records = statement.query_map([child], |row| row.get::<_, String>(0))?;
    records
        .map(|record| Ok(serde_json::from_str(&record?)?))
        .collect()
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

fn message(connection: &Connection, child: &str, id: &str) -> Result<Option<AgentMessage>> {
    let result: Option<String> = connection
        .query_row(
            "SELECT result_json FROM command_receipt
         WHERE session_id = ?1 AND command_id = ?2 AND state = 'committed'",
            params![child, command_id(id)],
            |row| row.get(0),
        )
        .optional()?;
    result
        .as_deref()
        .map(|record| Ok(serde_json::from_str(record)?))
        .transpose()
}

fn command_id(id: &str) -> String {
    format!("managed-send:{id}")
}
