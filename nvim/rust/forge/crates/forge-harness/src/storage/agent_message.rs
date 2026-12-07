//! Store managed inbox text once under its original agent and operation identity.

use std::sync::Arc;

use anyhow::Result;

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
        return self.event_agent_message(agent_id, id);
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
        return self.event_append_agent_message(
            session_id,
            agent_id,
            id,
            message,
            delivery,
            created_at_ms,
        );
    }

    /// Attach only the messages included in this admitted provider task.
    pub(crate) fn start_agent_inbox_task(
        &mut self,
        agent: &Agent,
        task_id: &str,
        message_ids: &[String],
    ) -> Result<()> {
        return self.event_attach_agent_messages(agent, task_id, message_ids);
    }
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
        {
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

        let reject_header_update = {
            "CREATE TEMP TRIGGER reject_agent_header_update BEFORE UPDATE ON session
             WHEN json_extract(OLD.purpose, '$.kind') = 'managed_child'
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
        {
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
