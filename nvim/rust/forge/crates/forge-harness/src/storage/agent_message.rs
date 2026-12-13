//! Store managed inbox text once under its original agent and operation identity.

use std::sync::Arc;

use anyhow::Result;

use crate::agent::{Agent, AgentMessage, MessageOutcome};

use super::SqliteStore;

impl SqliteStore {
    /// Commit the exact informational input and its delivery outcome before publication.
    pub(crate) fn append_agent_message(
        &mut self,
        session_id: &str,
        agent_id: &str,
        id: String,
        message: Arc<String>,
        task_id: Option<String>,
        created_at_ms: i64,
    ) -> Result<(AgentMessage, bool)> {
        self.event_append_agent_message(session_id, agent_id, id, message, task_id, created_at_ms)
    }

    /// Start the original child exchange while its provider input is being admitted.
    pub(crate) fn start_managed_task(&mut self, agent: &Agent, task_id: &str) -> Result<()> {
        self.event_start_managed_task(agent, task_id)
    }

    /// Commit the result of a live attempt before reporting it to the sender.
    pub(crate) fn settle_managed_message(
        &mut self,
        agent_id: &str,
        message: &AgentMessage,
        outcome: MessageOutcome,
    ) -> Result<()> {
        self.event_settle_managed_message(agent_id, message, outcome)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        agent::{AgentSource, AgentTask, MessageDelivery},
        exchange::{Exchange, ExchangeState},
        session::SessionStore,
    };

    #[test]
    fn managed_inbox_replays_the_original_receipt_after_provider_acceptance() -> Result<()> {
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
        store.save_allocated_exchange_opening(&mut parent, None, None)?;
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
        let task = store.admit_agent_task(&agent, &task, &parent)?;
        parent.append_agent_task(&task)?;

        let reject_header_update = {
            "CREATE TEMP TRIGGER reject_agent_header_update BEFORE UPDATE ON session
             WHEN OLD.session_type = 4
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
                None,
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
            Some(task.id.clone()),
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
                    None,
                    3,
                )
                .is_err()
        );
        super::super::test::execute_fixture_sql(&store, "DROP TRIGGER reject_agent_header_update")?;

        let restored = store
            .list_agent_run("session")?
            .into_iter()
            .find(|candidate| candidate.id == agent.id)
            .unwrap();
        assert_eq!(restored.updated_at_ms, 1);

        store.start_managed_task(&agent, &task.id)?;
        store.settle_managed_message(&agent.id, &replay, MessageOutcome::Steered)?;
        drop(store);
        let mut store = SqliteStore::open(directory.path())?;
        let (retained, inserted) = store.append_agent_message(
            "session",
            &agent.id,
            "z".into(),
            Arc::clone(&text),
            None,
            5,
        )?;
        assert!(!inserted);
        assert_eq!(retained.ordinal, replay.ordinal);
        assert_eq!(retained.delivery, MessageDelivery::Queued);
        assert_eq!(retained.outcome, MessageOutcome::Steered);
        assert_eq!(retained.created_at_ms, replay.created_at_ms);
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
            ["a"]
        );
        assert_eq!(
            restored
                .inbox
                .iter()
                .map(|message| message.ordinal)
                .collect::<Vec<_>>(),
            [ordinals[1]]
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
