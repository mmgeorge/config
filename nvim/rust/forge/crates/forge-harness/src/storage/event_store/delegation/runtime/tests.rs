use super::*;
use crate::{
    agent::AgentSource,
    exchange::{ExchangeOutcome, ExchangeState},
    session::SessionStore,
    storage::test::session,
};

#[test]
fn managed_result_and_pending_report_commit_together_and_replay_once() -> Result<()> {
    use crate::storage::pending_messages::{load_for_recipient, remove};

    let directory = tempfile::tempdir()?;
    let root = session(
        "root",
        directory
            .path()
            .to_str()
            .context("fixture workspace is UTF-8")?,
    );
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&root)?;
    let mut agent = Agent::pending(&root.id, "worker", "inspect", 1);
    agent.source = AgentSource::Model;
    agent.selection = Some(crate::storage::test::managed_child_selection(
        &root, "worker",
    )?);
    let mut parent = Exchange::agent_admission(&root.id, 1, "Start worker".into(), 1);
    store.save_allocated_exchange_opening(&mut parent, None, None)?;
    use forge_harness_storage::exchange::rollback::require_saved_descendants;
    let pending = assignment(&agent, &parent);
    store.connection.execute_batch(
        "CREATE TEMP TRIGGER refuse_admission BEFORE INSERT ON exchange
         WHEN NEW.assigning_exchange_id IS NOT NULL BEGIN SELECT RAISE(ABORT, 'reject assignment'); END;",
    )?;
    assert!(store.admit_agent_task(&agent, &pending, &parent).is_err());
    assert!(store.list_agent_task(&root.id)?.is_empty());
    assert_eq!(
        store
            .load_exchange(&parent.id)?
            .unwrap()
            .source_node_count(),
        0
    );
    store
        .connection
        .execute_batch("DROP TRIGGER refuse_admission")?;
    let mut task = store.admit_agent_task(&agent, &pending, &parent)?;
    store.start_managed_task(&agent, &task.id)?;
    let mut child = Exchange::agent_admission(
        &agent.id,
        task.ordinal,
        task.message.clone(),
        task.created_at_ms,
    );
    child.id.clone_from(&task.id);
    child.finish(ExchangeOutcome::Failed, 4)?;
    task.state = ExchangeState::Failed;
    task.completed_at_ms = Some(4);
    task.error = Some("Child stopped before reporting".into());

    store.connection.execute_batch(
        "CREATE TEMP TRIGGER reject_child_close BEFORE UPDATE OF closed_at_ms ON exchange
         WHEN NEW.closed_at_ms IS NOT NULL BEGIN SELECT RAISE(ABORT, 'reject close'); END;",
    )?;
    assert!(store.complete_agent_task(&agent, &task, &child).is_err());
    let restored = store
        .find_agent_task_operation(&root.id, &task.operation_id)?
        .context("assignment missing")?;
    let parent_id = parent.id.parse()?;
    let blocked = require_saved_descendants(&store.connection, &root.id, parent_id).unwrap_err();
    let forge_harness_storage::StorageError::DescendantUnsettled(blocked) = blocked else {
        panic!("saved descendant failure lost its typed classification");
    };
    assert_eq!(blocked.exchange_id, task.id);
    assert_eq!(restored.state, ExchangeState::Running);
    assert!(restored.error.is_none());
    assert!(load_for_recipient(&store.connection, &root.id)?.is_empty());
    store
        .connection
        .execute_batch("DROP TRIGGER reject_child_close")?;

    store.complete_agent_task(&agent, &task, &child)?;
    require_saved_descendants(&store.connection, &root.id, parent_id)?;
    let mut pending = load_for_recipient(&store.connection, &root.id)?;
    assert_eq!(pending.len(), 1);
    let report = pending.pop().context("child report missing")?;
    let (input, source) = report.decode()?.into_input_and_source()?;
    assert!(
        matches!(source, crate::storage::pending_messages::PendingSource::ChildReport { assigning_exchange_id } if assigning_exchange_id == parent.id)
    );
    assert_eq!(input.turn().child_results()[0].error, task.error);
    remove(&store.connection, &root.id, &report.id)?;

    store.complete_agent_task(&agent, &task, &child)?;
    assert!(load_for_recipient(&store.connection, &root.id)?.is_empty());
    Ok(())
}

fn assignment(agent: &Agent, parent: &Exchange) -> AgentTask {
    AgentTask {
        id: "child-exchange".into(),
        session_id: agent.session_id.clone(),
        agent_id: agent.id.clone(),
        operation_id: "assign".into(),
        ordinal: 1,
        source: agent.source,
        parent_exchange_id: parent.id.clone(),
        message: "Inspect this workspace.".into(),
        state: ExchangeState::Queued,
        final_response: None,
        error: None,
        parent_reported: false,
        cancelled_by: None,
        created_at_ms: 1,
        last_activity_at_ms: None,
        completed_at_ms: None,
    }
}
