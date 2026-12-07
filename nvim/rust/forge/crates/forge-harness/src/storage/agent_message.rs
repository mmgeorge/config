//! Store managed inbox text once under its original agent and operation identity.

use std::sync::Arc;

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, Row, TransactionBehavior, params};
use serde::Serialize;

use crate::agent::{
    Agent, AgentContinuationPolicy, AgentMessage, AgentSelection, AgentSource, AgentState,
    MessageDelivery,
};

use super::SqliteStore;

/// Encode the reusable identity independently of its stored inbox.
pub(super) fn encode_header(agent: &Agent) -> Result<String> {
    #[derive(Serialize)]
    #[serde(remote = "Agent")]
    struct AgentHeader {
        id: String,
        session_id: String,
        provider_thread_id: Option<String>,
        definition: String,
        nickname: Option<String>,
        task_name: String,
        task_path: String,
        source: AgentSource,
        selection: Option<AgentSelection>,
        state: AgentState,
        continuation: AgentContinuationPolicy,
        created_at_ms: i64,
        updated_at_ms: i64,
    }

    #[derive(Serialize)]
    struct Header<'agent>(#[serde(with = "AgentHeader")] &'agent Agent);

    super::encode(&Header(agent))
}

impl SqliteStore {
    /// Look up one informational operation without reading its siblings.
    pub(crate) fn agent_message(&self, agent_id: &str, id: &str) -> Result<Option<AgentMessage>> {
        if self.uses_event_history() {
            return self.event_agent_message(agent_id, id);
        }
        find(&self.connection, agent_id, id)
    }

    /// Commit the exact informational input and its delivery outcome before publication.
    pub(crate) fn append_agent_message(
        &mut self,
        session_id: &str,
        agent_id: &str,
        id: String,
        message: Arc<String>,
        delivery: MessageDelivery,
        created_at_ms: i64,
    ) -> Result<(AgentMessage, bool)> {
        if self.uses_event_history() {
            return self.event_append_agent_message(
                session_id,
                agent_id,
                id,
                message,
                delivery,
                created_at_ms,
            );
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let belongs: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM agent_run_record WHERE id=?1 AND session_id=?2)",
            params![agent_id, session_id],
            |row| row.get(0),
        )?;
        ensure!(belongs, "managed inbox has no admitted child identity");
        if let Some(existing) = find(&transaction, agent_id, &id)? {
            ensure!(
                existing.message == message,
                "operation identity was reused for a different informational message"
            );
            return Ok((existing, false));
        }
        let delivery_key = match delivery {
            MessageDelivery::Queued => "queued",
            MessageDelivery::Steered => "steered",
            MessageDelivery::Attached => {
                anyhow::bail!("new managed input must await or confirm steering")
            }
        };
        let previous: i64 = transaction.query_row(
            "SELECT COALESCE(MAX(ordinal),0) FROM agent_message_record WHERE agent_id=?1",
            [agent_id],
            |row| row.get(0),
        )?;
        let ordinal = previous
            .checked_add(1)
            .context("managed inbox ordinal exhausted")?;
        transaction.execute(
            "INSERT INTO agent_message_record(agent_id,id,ordinal,message,delivery,task_id,created_at_ms)
             VALUES(?1,?2,?3,?4,?5,NULL,?6)",
            params![agent_id, id, ordinal, message.as_str(), delivery_key, created_at_ms],
        )?;
        let message = AgentMessage {
            id,
            ordinal: u64::try_from(ordinal)?,
            message,
            delivery,
            task_id: None,
            created_at_ms,
        };
        transaction.commit()?;
        Ok((message, true))
    }

    /// Attach only the messages included in this admitted provider task.
    pub(crate) fn start_agent_inbox_task(
        &mut self,
        agent: &Agent,
        task_id: &str,
        message_ids: &[String],
    ) -> Result<()> {
        if self.uses_event_history() {
            return self.event_attach_agent_messages(agent, task_id, message_ids);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let updated = transaction.execute(
            "UPDATE agent_run_record SET payload=?3 WHERE id=?1 AND session_id=?2",
            params![agent.id, agent.session_id, encode_header(agent)?],
        )?;
        ensure!(updated == 1, "managed input has no admitted child identity");
        if !message_ids.is_empty() {
            let task_owned: bool = transaction.query_row(
                "SELECT EXISTS(SELECT 1 FROM agent_task_record WHERE id=?1 AND session_id=?2 AND agent_id=?3)",
                params![task_id, agent.session_id, agent.id],
                |row| row.get(0),
            )?;
            ensure!(task_owned, "managed inbox task is outside its child");
            for id in message_ids {
                let updated = transaction.execute(
                    "UPDATE agent_message_record SET delivery='attached',task_id=?3
                     WHERE agent_id=?1 AND id=?2 AND delivery='queued'",
                    params![agent.id, id, task_id],
                )?;
                ensure!(
                    updated == 1,
                    "managed inbox attachment lost its queued predecessor"
                );
            }
        }
        transaction.commit()?;
        Ok(())
    }
}

/// Restore one child's complete inbox in delivery order for an authoritative snapshot.
pub(super) fn load(connection: &Connection, agent_id: &str) -> Result<Vec<AgentMessage>> {
    let mut statement = connection.prepare_cached(
        "SELECT id,ordinal,message,delivery,task_id,created_at_ms
         FROM agent_message_record WHERE agent_id=?1 ORDER BY ordinal",
    )?;
    let mut rows = statement.query([agent_id])?;
    let mut messages = Vec::new();
    while let Some(row) = rows.next()? {
        messages.push(read(row)?);
    }
    Ok(messages)
}

/// Return messages to the inbox when an admitted task never reached a native turn.
pub(super) fn return_attachment(
    connection: &Connection,
    agent_id: &str,
    task_id: &str,
) -> Result<()> {
    connection.execute(
        "UPDATE agent_message_record SET delivery='queued',task_id=NULL
         WHERE agent_id=?1 AND task_id=?2 AND delivery='attached'",
        params![agent_id, task_id],
    )?;
    Ok(())
}

/// Return attachments of unfinished tasks before recovery settles their detached executions.
pub(super) fn recover(connection: &Connection, session_id: &str) -> Result<()> {
    connection.execute(
        "UPDATE agent_message_record AS message SET delivery='queued',task_id=NULL
         WHERE message.delivery='attached' AND EXISTS(
            SELECT 1 FROM agent_task_record AS task
            WHERE task.id=message.task_id AND task.agent_id=message.agent_id
               AND task.session_id=?1 AND json_extract(task.payload,'$.completed_at_ms') IS NULL
         )",
        [session_id],
    )?;
    Ok(())
}

fn find(connection: &Connection, agent_id: &str, id: &str) -> Result<Option<AgentMessage>> {
    let mut statement = connection.prepare_cached(
        "SELECT id,ordinal,message,delivery,task_id,created_at_ms
         FROM agent_message_record WHERE agent_id=?1 AND id=?2",
    )?;
    let mut rows = statement.query(params![agent_id, id])?;
    rows.next()?.map(read).transpose()
}

fn read(row: &Row<'_>) -> Result<AgentMessage> {
    let ordinal = u64::try_from(row.get::<_, i64>(1)?)?;
    ensure!(ordinal > 0, "managed inbox has an invalid ordinal");
    let delivery = match row.get::<_, String>(3)?.as_str() {
        "queued" => MessageDelivery::Queued,
        "steered" => MessageDelivery::Steered,
        "attached" => MessageDelivery::Attached,
        _ => anyhow::bail!("managed inbox has an unknown delivery state"),
    };
    Ok(AgentMessage {
        id: row.get(0)?,
        ordinal,
        message: Arc::new(row.get(2)?),
        delivery,
        task_id: row.get(4)?,
        created_at_ms: row.get(5)?,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        agent::AgentTask,
        exchange::{Exchange, ExchangeState},
        session::SessionStore,
    };

    #[test]
    fn managed_inbox_appends_independently_and_requeues_original_attachments() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let mut store = SqliteStore::open(directory.path())?;
        let root = super::super::test::session("session", "workspace");
        store.save_session(&root)?;
        store.save_agent_run(&Agent::primary("session", 0))?;
        let mut agent = Agent::pending("session", "review", "inspect changes", 1);
        agent.selection = Some(super::super::test::managed_child_selection(
            &root, "review",
        )?);
        let mut parent = Exchange::agent_admission("session", 1, "review".into(), 1);
        if store.uses_event_history() {
            store.save_event_exchange_opening(&parent)?;
        }
        let task = AgentTask {
            id: "first-task".into(),
            session_id: agent.session_id.clone(),
            agent_id: agent.id.clone(),
            operation_id: "first-admission".into(),
            ordinal: 1,
            source: AgentSource::Model,
            parent_exchange_id: parent.id.clone(),
            message: "inspect changes".into(),
            state: ExchangeState::Queued,
            final_response: None,
            error: None,
            parent_reported: false,
            cancelled_by: None,
            created_at_ms: 1,
            last_activity_at_ms: None,
            completed_at_ms: None,
        };
        parent.append_agent_task(&task)?;
        store.admit_agent_task(&agent, &task, &parent, None)?;

        let reject_header_update = if store.uses_event_history() {
            "CREATE TEMP TRIGGER reject_agent_header_update BEFORE UPDATE ON session
             WHEN json_extract(OLD.purpose, '$.kind') = 'managed_child'
             BEGIN SELECT RAISE(ABORT,'header rewritten'); END;"
        } else {
            "CREATE TEMP TRIGGER reject_agent_header_update BEFORE UPDATE ON agent_run_record
             BEGIN SELECT RAISE(ABORT,'header rewritten'); END;"
        };
        super::super::test::execute_fixture_sql(&store, reject_header_update)?;
        let text = Arc::new(String::from("Keep the first note"));
        let mut ordinals = Vec::new();
        for (id, created_at_ms) in [("z", 1), ("a", 2)] {
            let (accepted, inserted) = store.append_agent_message(
                "session",
                &agent.id,
                id.into(),
                Arc::clone(&text),
                MessageDelivery::Queued,
                created_at_ms,
            )?;
            assert!(inserted);
            assert!(Arc::ptr_eq(&accepted.message, &text));
            assert_eq!(accepted.created_at_ms, created_at_ms);
            ordinals.push(accepted.ordinal);
        }
        assert!(ordinals[0] < ordinals[1]);
        let (replay, inserted) = store.append_agent_message(
            "session",
            &agent.id,
            "z".into(),
            Arc::clone(&text),
            MessageDelivery::Steered,
            3,
        )?;
        assert!(!inserted);
        assert_eq!(replay.delivery, MessageDelivery::Queued);
        assert_eq!(replay.created_at_ms, 1);
        assert_eq!(replay.ordinal, ordinals[0]);
        assert!(
            store
                .append_agent_message(
                    "session",
                    &agent.id,
                    "z".into(),
                    Arc::new("another note".into()),
                    MessageDelivery::Queued,
                    3,
                )
                .is_err()
        );
        super::super::test::execute_fixture_sql(&store, "DROP TRIGGER reject_agent_header_update")?;

        agent.updated_at_ms = 4;
        assert!(
            store
                .start_agent_inbox_task(&agent, &task.id, &["z".into(), "missing".into()])
                .is_err()
        );
        assert_eq!(
            store.agent_message(&agent.id, "z")?.unwrap().delivery,
            MessageDelivery::Queued
        );
        let restored = store
            .list_agent_run("session")?
            .into_iter()
            .find(|candidate| candidate.id == agent.id)
            .unwrap();
        assert_eq!(restored.updated_at_ms, 1);

        store.start_agent_inbox_task(&agent, &task.id, &["z".into()])?;
        let attachment = store.agent_message(&agent.id, "z")?.unwrap();
        assert_eq!(attachment.delivery, MessageDelivery::Attached);
        assert_eq!(attachment.task_id.as_deref(), Some(task.id.as_str()));
        assert_eq!(
            store.agent_message(&agent.id, "a")?.unwrap().delivery,
            MessageDelivery::Queued
        );
        drop(store);
        let mut store = SqliteStore::open(directory.path())?;
        if store.uses_event_history() {
            store.acquire_session_lease("session", "replacement")?;
        }
        store.interrupt_detached_execution("session")?;
        let restored = store
            .list_agent_run("session")?
            .into_iter()
            .find(|candidate| candidate.id == agent.id)
            .unwrap();
        assert_eq!(
            restored
                .inbox
                .iter()
                .map(|message| message.id.as_str())
                .collect::<Vec<_>>(),
            ["z", "a"]
        );
        assert_eq!(
            restored
                .inbox
                .iter()
                .map(|message| message.ordinal)
                .collect::<Vec<_>>(),
            ordinals
        );
        assert!(
            restored
                .inbox
                .iter()
                .all(|message| message.delivery == MessageDelivery::Queued
                    && message.task_id.is_none()
                    && message.message.as_str() == text.as_str())
        );
        Ok(())
    }
}
