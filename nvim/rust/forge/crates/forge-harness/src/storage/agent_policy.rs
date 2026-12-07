use crate::agent::{Agent, AgentContinuationPolicy, AgentSource, AgentTask};
use crate::provider::ScopeOwner;
use anyhow::{Result, ensure};
use forge_provider_api::ExchangeId;

impl super::SqliteStore {
    /// Acknowledge captured child reports after an original user input was accepted.
    pub(crate) fn acknowledge_child_reports(
        &mut self,
        parent_scope: &crate::provider::InvocationScope,
        captured: &[AgentTask],
    ) -> Result<Vec<(Agent, AgentTask)>> {
        let parent_owner = parent_scope.owner();
        let session_id = parent_owner.session_id();
        ensure!(
            parent_scope.owner().agent_id().as_str()
                == crate::session::HarnessSession::primary_agent_id(session_id.as_str()),
            "only the original root owner can acknowledge child reports"
        );
        {
            return self.event_acknowledge_child_reports(parent_scope, captured);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use anyhow::Context;

    #[test]
    fn accepted_parent_report_acknowledgement_is_atomic_and_preserves_child_failure() -> Result<()>
    {
        use crate::exchange::{Exchange, ExchangeOutcome, ExchangeState};
        use crate::storage::{SqliteStore, test};

        let temporary = tempfile::tempdir()?;
        let mut store = SqliteStore::open(temporary.path())?;
        let root = test::session("session", "workspace");
        store.save_session(&root)?;
        store.save_agent_run(&Agent::primary("session", 0))?;
        let mut agent = Agent::pending("session", "review", "review", 1);
        let mut task = AgentTask {
            id: "stopped-task".into(),
            session_id: agent.session_id.clone(),
            agent_id: agent.id.clone(),
            operation_id: "operation".into(),
            ordinal: 1,
            source: AgentSource::User,
            parent_exchange_id: "parent".into(),
            message: "review".into(),
            state: crate::exchange::ExchangeState::Failed,
            final_response: None,
            error: Some("observation unavailable".into()),
            parent_reported: false,
            cancelled_by: None,
            created_at_ms: 1,
            last_activity_at_ms: Some(2),
            completed_at_ms: Some(3),
        };
        agent.selection = Some(test::managed_child_selection(&root, &agent.definition)?);
        agent.continuation = AgentContinuationPolicy::Ready;
        let mut parent = Exchange::agent_admission("session", 1, "review".into(), 1);
        {
            store.save_event_exchange_opening(&parent)?;
        }

        let stop = |store: &mut SqliteStore,
                    parent: &mut Exchange,
                    agent: &mut Agent,
                    completed: &AgentTask|
         -> Result<()> {
            let queued = AgentTask {
                state: ExchangeState::Queued,
                completed_at_ms: None,
                last_activity_at_ms: None,
                error: None,
                ..completed.clone()
            };
            parent.append_agent_task(&queued)?;
            store.admit_agent_task(agent, &queued, parent, None)?;
            store.start_agent_inbox_task(agent, &queued.id, &[])?;
            let mut child = store.load_exchange(&queued.id)?.context("child admitted")?;
            let completed_at_ms = completed
                .completed_at_ms
                .context("fixture outcome is terminal")?;
            child.finish(ExchangeOutcome::Failed, completed_at_ms)?;
            agent.continuation = AgentContinuationPolicy::RequiresAuthorization {
                task_id: ExchangeId::from(completed.id.as_str()),
            };
            store.complete_agent_task(agent, completed, &child)
        };
        task.source = AgentSource::Model;
        task.parent_exchange_id = parent.id.clone();
        stop(&mut store, &mut parent, &mut agent, &task)?;
        let scope = crate::provider::InvocationScope {
            thread_id: forge_provider_api::ThreadId::from(crate::provider::ThreadOwner::root(
                "session",
            )),
            exchange_id: ExchangeId::from(parent.id.as_str()),
            turn_id: forge_provider_api::TurnId::new("accepted-parent-input").unwrap(),
        };
        {
            test::seed_event_turn_request(&store, &scope, 4)?;
        }
        let mut stale = task.clone();
        stale.state = ExchangeState::Complete;
        assert!(
            store
                .acknowledge_child_reports(&scope, std::slice::from_ref(&stale))
                .is_err()
        );
        assert!(
            store
                .acknowledge_child_reports(&scope, &[task.clone(), stale])
                .is_err()
        );
        assert!(matches!(
            store
                .list_agent_run("session")?
                .into_iter()
                .find(|run| run.id == agent.id)
                .unwrap()
                .continuation,
            AgentContinuationPolicy::RequiresAuthorization { .. }
        ));
        assert!(!store.list_agent_task("session")?[0].parent_reported);
        let acknowledged = store.acknowledge_child_reports(&scope, std::slice::from_ref(&task))?;
        assert_eq!(acknowledged.len(), 1);
        assert_eq!(
            acknowledged[0].0.continuation,
            AgentContinuationPolicy::Ready
        );
        assert!(acknowledged[0].1.parent_reported);
        assert_eq!(acknowledged[0].1.state, ExchangeState::Failed);
        assert_eq!(acknowledged[0].1.error, task.error);
        assert!(
            store
                .acknowledge_child_reports(&scope, std::slice::from_ref(&task))?
                .is_empty()
        );
        let mut newer = task.clone();
        newer.id = "newer-stopped-task".into();
        newer.operation_id = "newer-operation".into();
        newer.ordinal = 2;
        newer.created_at_ms = 5;
        newer.last_activity_at_ms = Some(6);
        newer.completed_at_ms = Some(7);
        let mut updated = acknowledged[0].0.clone();
        stop(&mut store, &mut parent, &mut updated, &newer)?;
        assert!(store.acknowledge_child_reports(&scope, &[task]).is_err());
        let retained = store
            .list_agent_run("session")?
            .into_iter()
            .find(|run| run.id == agent.id)
            .context("missing stopped child")?;
        assert_eq!(retained.continuation, updated.continuation);
        Ok(())
    }
}
