//! Commit managed sends and attach a child's remaining inputs.

use std::sync::Arc;

use crate::{Context, Result};
use crate::ensure;
use forge_provider_api::forge::{AgentMessage as ProviderMessage, ROOT_AGENT_PATH};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

use crate::{identity::row_id, pending_messages, session, state_code::StateCode};
use forge_exchange::{
    ExchangeState,
    agent::{AgentMessage, MessageDelivery, MessageOutcome},
};
use serde::de::DeserializeOwned;

/// Commit a receipt with the pending input the owner must publish after success.
pub fn append<Task: DeserializeOwned, Settings: DeserializeOwned>(
    connection: &mut Connection,
    root: &str,
    child: &str,
    id: String,
    text: Arc<String>,
    task_id: Option<String>,
    now_ms: i64,
) -> Result<(AgentMessage, Option<pending_messages::PendingMessage>)> {
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;

    // Return the original command result even after acceptance removed its pending row.
    require_child::<Task, Settings>(&transaction, root, child)?;
    if let Some(previous) = message(&transaction, child, &id)? {
        ensure!(
            previous.message == text,
            "operation identity was reused for a different informational message"
        );
        return Ok((previous, None));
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

    Ok((record, Some(pending)))
}
/// Start only the child owned by the admitted assignment.
pub fn start(connection: &mut Connection, agent_id: &str, task_id: &str) -> Result<()> {
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    let changed = transaction.execute(
        "UPDATE exchange SET state = ?3 WHERE id = ?1 AND session_id = ?2
                AND assignment_operation_id IS NOT NULL AND state IN (?3, ?4)",
        params![
            row_id(task_id)?,
            agent_id,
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

/// Retire the pending input only when the child acknowledges the message.
pub fn settle(
    connection: &mut Connection,
    child: &str,
    message: &AgentMessage,
    outcome: MessageOutcome,
) -> Result<Option<String>> {
    let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
    let id = AgentMessage::pending_id(child, &message.id);
    let changed = transaction.execute(
        "UPDATE command_receipt SET result_json = json_set(result_json, '$.outcome', json(?3))
                 WHERE session_id = ?1 AND command_id = ?2 AND state = 'committed'",
        params![
            child,
            command_id(&message.id),
            serde_json::to_string(&outcome)?
        ],
    )?;
    ensure!(changed == 1, "managed message lost its admission receipt");
    if outcome == MessageOutcome::Steered {
        pending_messages::remove(&transaction, child, &id)?;
    }
    transaction.commit()?;

    Ok((outcome == MessageOutcome::Steered).then_some(id))
}

/// Restore only the recipient's owed managed messages in preserved admission order.
pub fn inbox(connection: &Connection, child: &str) -> Result<Vec<AgentMessage>> {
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

fn require_child<Task: DeserializeOwned, Settings: DeserializeOwned>(
    connection: &Connection,
    root: &str,
    child: &str,
) -> Result<()> {
    let child = session::row::get::<Task, Settings>(connection, child)?
        .context("managed inbox has no admitted child identity")?;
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
