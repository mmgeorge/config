use crate::agent::{Agent, AgentContinuationPolicy, AgentSource, AgentTask};
use crate::provider::ScopeOwner;
use anyhow::{Context, Result, ensure};
use forge_provider_api::ExchangeId;
use rusqlite::{Connection, OptionalExtension, params};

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
        if self.uses_event_history() {
            return self.event_acknowledge_child_reports(parent_scope, captured);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let parent_owned: bool = transaction.query_row(
            "SELECT EXISTS(SELECT 1 FROM exchange_record WHERE id=?1 AND session_id=?2 AND agent_id=?3)",
            params![parent_scope.exchange_id.as_str(),session_id.as_str(),parent_scope.owner().agent_id().as_str()],
            |row|row.get(0),
        )?;
        ensure!(
            parent_owned,
            "child report receipt has no original parent exchange"
        );
        let mut seen = std::collections::HashSet::new();
        let mut acknowledged = Vec::with_capacity(captured.len());
        for expected in captured {
            ensure!(
                seen.insert(&expected.id),
                "child report receipt repeats a task"
            );
            let payload: Option<String> = transaction.query_row(
                "SELECT payload FROM agent_task_record WHERE id=?1 AND session_id=?2 AND agent_id=?3",
                params![expected.id,session_id.as_str(),expected.agent_id],|row|row.get(0),
            ).optional()?;
            let mut task: AgentTask = super::decode(
                &payload.context("child report receipt references an unknown task")?,
            )?;
            ensure!(
                task.session_id == session_id.as_str()
                    && task.id == expected.id
                    && task.agent_id == expected.agent_id
                    && task.parent_exchange_id == parent_scope.exchange_id.as_str()
                    && task.source == AgentSource::Model
                    && task.completed_at_ms.is_some()
                    && task.state == expected.state
                    && task.completed_at_ms == expected.completed_at_ms,
                "child report receipt differs from the original completed task"
            );
            let payload: String = transaction.query_row(
                "SELECT payload FROM agent_run_record WHERE id=?1 AND session_id=?2",
                params![task.agent_id, session_id.as_str()],
                |row| row.get(0),
            )?;
            let mut agent: Agent = super::decode(&payload)?;
            ensure!(
                agent.id == task.agent_id && agent.session_id == task.session_id,
                "child report receipt changes the persisted agent owner"
            );
            validate(&transaction, &agent)?;
            if task.parent_reported && agent.continuation == AgentContinuationPolicy::Ready {
                continue;
            }
            let task_id = ExchangeId::from(task.id.as_str());
            ensure!(
                matches!(&agent.continuation, AgentContinuationPolicy::RequiresAuthorization {task_id: stopped} if stopped == &task_id),
                "child report receipt no longer matches the stopped task policy"
            );
            agent.authorize_continuation(&task_id)?;
            agent.inbox = super::agent_message::load(&transaction, &agent.id)?;
            task.parent_reported = true;
            acknowledged.push((agent, task));
        }
        for (agent, task) in &acknowledged {
            super::SqliteStore::write_agent_task(&transaction, task)?;
            transaction.execute(
                "UPDATE agent_run_record SET payload=?1 WHERE id=?2 AND session_id=?3",
                params![
                    super::agent_message::encode_header(agent)?,
                    agent.id,
                    agent.session_id
                ],
            )?;
        }
        transaction.commit()?;
        Ok(acknowledged)
    }
}

pub(super) fn validate(connection: &Connection, agent: &Agent) -> Result<()> {
    let AgentContinuationPolicy::RequiresAuthorization { task_id } = &agent.continuation else {
        return Ok(());
    };
    let payload: Option<String> = connection
        .query_row(
            "SELECT payload FROM agent_task_record WHERE id=?1 AND session_id=?2 AND agent_id=?3",
            params![task_id.as_str(), agent.session_id, agent.id],
            |row| row.get(0),
        )
        .optional()?;
    let task: AgentTask = super::decode(
        &payload.context("child continuation references an unknown or foreign task")?,
    )?;
    ensure!(
        task.id == task_id.as_str()
            && task.session_id == agent.session_id
            && task.agent_id == agent.id
            && task.completed_at_ms.is_some()
            && matches!(
                task.state,
                crate::exchange::ExchangeState::Complete
                    | crate::exchange::ExchangeState::Failed
                    | crate::exchange::ExchangeState::Cancelled
                    | crate::exchange::ExchangeState::Interrupted
            ),
        "child continuation does not reference a completed task with its persisted ownership"
    );
    let owns_exchange: bool = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM exchange_record WHERE id=?1 AND session_id=?2 AND agent_id=?3)",
        params![task.id, agent.session_id, agent.id],
        |row| row.get(0),
    )?;
    ensure!(
        owns_exchange,
        "child continuation task has no owned exchange"
    );
    Ok(())
}

pub(super) fn admit(
    connection: &Connection,
    incoming: &Agent,
    task: &AgentTask,
    authorization: Option<&ExchangeId>,
) -> Result<()> {
    let stored: Option<String> = connection
        .query_row(
            "SELECT payload FROM agent_run_record WHERE id=?1 AND session_id=?2",
            params![incoming.id, incoming.session_id],
            |row| row.get(0),
        )
        .optional()?;
    let Some(stored) = stored else {
        ensure!(
            authorization.is_none(),
            "child authorization has no persisted identity"
        );
        return validate(connection, incoming);
    };
    let stored: Agent = super::decode(&stored)?;
    ensure!(
        stored.id == incoming.id && stored.session_id == incoming.session_id,
        "child admission identity differs from its persisted owner"
    );
    validate(connection, &stored)?;
    match (&stored.continuation, authorization) {
        (AgentContinuationPolicy::Ready, None) => {
            ensure!(
                incoming.continuation == stored.continuation,
                "child admission changes its continuation policy"
            );
        }
        (AgentContinuationPolicy::RequiresAuthorization { task_id }, Some(grant)) => {
            ensure!(
                task.source == AgentSource::User && grant == task_id,
                "child continuation authorization is stale or is not an explicit user grant"
            );
            ensure!(
                incoming.continuation == AgentContinuationPolicy::Ready,
                "authorized child admission did not acknowledge the stopped task"
            );
        }
        (AgentContinuationPolicy::RequiresAuthorization { .. }, None) => {
            // Rejecting here, inside the admission transaction, catches a stop that landed after
            // the coordinator reserved the work as well as a caller that skipped the coordinator.
            return Err(crate::agent::ContinuationRequired::for_agent(&stored)
                .context("stopped child policy lost its task")?
                .into());
        }
        (AgentContinuationPolicy::Ready, Some(_)) => {
            anyhow::bail!("child continuation authorization no longer matches a stopped task");
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;

    fn fixture() -> Result<(Connection, Agent, AgentTask)> {
        let connection = Connection::open_in_memory()?;
        connection.execute_batch(
            "CREATE TABLE agent_run_record(id TEXT,session_id TEXT,payload TEXT);
             CREATE TABLE agent_task_record(id TEXT,session_id TEXT,agent_id TEXT,payload TEXT);
             CREATE TABLE exchange_record(id TEXT,session_id TEXT,agent_id TEXT);",
        )?;
        let mut agent = Agent::pending("session", "review", "review", 1);
        let task = AgentTask {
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
        agent.continuation = AgentContinuationPolicy::RequiresAuthorization {
            task_id: ExchangeId::from(task.id.as_str()),
        };
        connection.execute(
            "INSERT INTO exchange_record VALUES(?1,?2,?3)",
            params![task.id, task.session_id, task.agent_id],
        )?;
        connection.execute(
            "INSERT INTO agent_task_record VALUES(?1,?2,?3,?4)",
            params![
                task.id,
                task.session_id,
                task.agent_id,
                super::super::encode(&task)?
            ],
        )?;
        connection.execute(
            "INSERT INTO agent_run_record VALUES(?1,?2,?3)",
            params![agent.id, agent.session_id, super::super::encode(&agent)?],
        )?;
        Ok((connection, agent, task))
    }

    #[test]
    fn only_matching_user_authorization_clears_latest_durable_policy() -> Result<()> {
        let (connection, mut agent, mut task) = fixture()?;
        let grant = ExchangeId::from("stopped-task");
        agent.authorize_continuation(&grant)?;
        assert!(admit(&connection, &agent, &task, None).is_err());
        assert!(admit(&connection, &agent, &task, Some(&ExchangeId::from("other"))).is_err());
        task.source = AgentSource::Model;
        assert!(admit(&connection, &agent, &task, Some(&grant)).is_err());
        task.source = AgentSource::User;
        admit(&connection, &agent, &task, Some(&grant))?;
        let payload: String =
            connection.query_row("SELECT payload FROM agent_task_record", [], |row| {
                row.get(0)
            })?;
        let retained: AgentTask = super::super::decode(&payload)?;
        assert_eq!(retained.state, crate::exchange::ExchangeState::Failed);
        assert_eq!(retained.error.as_deref(), Some("observation unavailable"));
        connection.execute(
            "UPDATE agent_run_record SET payload=?1",
            [super::super::encode(&agent)?],
        )?;
        assert!(admit(&connection, &agent, &task, Some(&grant)).is_err());
        Ok(())
    }

    /// Work without a grant cannot queue behind a stopped task, whatever its source.
    #[test]
    fn unauthorized_admission_against_stopped_policy_is_rejected() -> Result<()> {
        let (connection, agent, mut task) = fixture()?;
        for source in [AgentSource::Model, AgentSource::User] {
            task.source = source;
            let error = admit(&connection, &agent, &task, None).unwrap_err();
            let required = error
                .downcast_ref::<crate::agent::ContinuationRequired>()
                .context("rejection names the stopped task")?;
            assert_eq!(required.agent_id, agent.id);
            assert_eq!(required.stopped_task_id.as_str(), "stopped-task");
        }
        Ok(())
    }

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
        let (_, mut agent, mut task) = fixture()?;
        agent.selection = Some(test::managed_child_selection(&root, &agent.definition)?);
        agent.continuation = AgentContinuationPolicy::Ready;
        let mut parent = Exchange::agent_admission("session", 1, "review".into(), 1);
        if store.uses_event_history() {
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
        if store.uses_event_history() {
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
