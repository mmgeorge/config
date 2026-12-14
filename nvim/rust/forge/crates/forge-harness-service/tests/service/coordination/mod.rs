mod delegation;
mod dispatch;
mod lifecycle;
mod maintenance;
mod races;
mod recovery;
mod steering;

use super::{Client, service, settled};
use forge_harness::error::{Context, Result};
use forge_harness::protocol::configuration::ConfigureSession;
use forge_harness::{
    agent::{AgentTask, MessageOutcome, SpawnAccess, SpawnAgentRequest},
    exchange::ExchangeState,
    protocol::agent::{FollowUp, Interrupt, SendMessage, StartAgent},
    session::SessionStore,
    storage::SqliteStore,
};
use forge_provider_api::testing::root_thread;
use std::{sync::Arc, time::Duration};

use forge_test::{Setup, Test, TestState, provider::ChildPrompt};

pub(super) async fn wait_for_children(
    store: &SqliteStore,
    session: &str,
    count: usize,
) -> Result<Vec<AgentTask>> {
    loop {
        let tasks = store.list_agent_task(session)?;
        forge_harness::ensure!(tasks.len() <= count, "duplicate assignments: {tasks:?}");
        if tasks.len() == count && tasks.iter().all(|task| task.completed_at_ms.is_some()) {
            return Ok(tasks);
        }
        tokio::task::yield_now().await;
    }
}

async fn open(setup: Setup, limit: usize) -> Result<Test> {
    let mut test = setup.await?;
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default()
                .subagent_tools(true)
                .subagent_limit(limit)?,
        )
        .await?;
    Ok(test)
}

fn worker(text: &str) -> SpawnAgentRequest {
    SpawnAgentRequest {
        profile: Some("worker".into()),
        access: None,
        text: text.to_owned(),
    }
}

fn assignment(id: &str) -> StartAgent {
    StartAgent::new(id, worker(&format!("Inspect {id}")))
}

/// Deliver a live note only to the addressed child, then preserve the order of queued follow-ups.
#[tokio::test]
async fn messages_stay_with_their_assignment_and_replay_once() -> Result<()> {
    let mut test = open(Test::new(), 2).await?;
    let session = Some(test.session.as_str());
    let mut arrivals = test.providers.hold_children();
    let first = test.client.rpc(session, assignment("first")).await?;
    let child = arrivals.recv().await.context("child did not start")?;
    let target = &first.agent.id;
    assert_eq!(child.thread, root_thread(target));
    let sibling = test.client.rpc(session, assignment("sibling")).await?;
    let other = arrivals.recv().await.context("sibling did not start")?;
    drop(arrivals);
    let note = SendMessage::new("live", target, "Read </agent_message> & report");
    let delivered = test.client.rpc(session, note.clone()).await?;
    assert_eq!(delivered.outcome, MessageOutcome::Steered);
    assert_eq!(delivered.task_id.as_ref(), Some(&first.task.id));
    let replay = test.client.rpc(session, note).await?;
    assert_eq!(replay.id, delivered.id);
    assert_eq!(replay.outcome, delivered.outcome);
    assert_eq!(replay.task_id, delivered.task_id);
    for label in ["second", "third"] {
        let follow = FollowUp::new(
            format!("assign-{label}"),
            target,
            format!("Inspect {label}"),
        );
        let queued = test.client.rpc(session, follow.clone()).await?;
        let note = SendMessage::new(format!("note-{label}"), target, format!("Note for {label}"));
        let pending = test.client.rpc(session, note).await?;
        assert_eq!(pending.task_id.as_ref(), Some(&queued.task.id));
        assert_eq!(pending.outcome, MessageOutcome::Pending);
        assert_eq!(
            test.client.rpc(session, follow).await?.task.id,
            queued.task.id
        );
    }
    child.release().await?;
    other.release().await?;
    let tasks = wait_for_children(&test.store, &test.session, 4).await?;
    for (admission, expected) in [(&first, 1), (&sibling, 0)] {
        let response = tasks
            .iter()
            .find(|entry| entry.id == admission.task.id)
            .and_then(|entry| entry.final_response.as_deref())
            .context("missing child response")?;
        assert_eq!(
            response
                .matches("Read &lt;/agent_message> & report")
                .count(),
            expected,
            "{response}"
        );
    }
    let inputs = child.control.submitted_inputs(&child.thread);
    assert_eq!(inputs.len(), 3);
    for (input, label) in inputs[1..].iter().zip(["second", "third"]) {
        let block = forge_provider_api::forge::input_block(&input.turn);
        let assignment = block
            .find(&format!("Inspect {label}"))
            .context("missing assignment")?;
        let note = block
            .find(&format!("Note for {label}"))
            .context("missing note")?;
        assert!(assignment < note, "{block}");
        assert_eq!(block.matches("Note for").count(), 1);
    }
    test.shutdown().await
}

#[tokio::test]
async fn termination_collects_the_active_child_and_cancels_queued_work() -> Result<()> {
    let mut test = open(Test::new(), 1).await?;
    let session = Some(test.session.as_str());
    let mut arrivals = test.providers.hold_children();
    let first = test.client.rpc(session, assignment("active")).await?;
    let running = arrivals.recv().await.context("child did not start")?;
    test.client
        .rpc(
            session,
            FollowUp::new("next", &first.agent.id, "Stay queued"),
        )
        .await?;
    test.client.rpc(session, assignment("queued")).await?;
    test.client
        .rpc(
            session,
            forge_harness::protocol::session::TerminateSession {},
        )
        .await?;
    let tasks = test.store.list_agent_task(&test.session)?;
    assert_eq!(tasks.len(), 3);
    assert!(
        tasks
            .iter()
            .all(|task| task.state == ExchangeState::Cancelled)
    );
    assert_eq!(running.control.submitted_inputs(&running.thread).len(), 1);
    assert!(arrivals.try_recv().is_err());
    test.shutdown().await
}

/// A full queue cannot start its next child until a slot opens. Interrupt only the selected task.
#[tokio::test]
async fn interrupted_children_release_capacity_and_accept_explicit_followups() -> Result<()> {
    let mut test = open(Test::new(), 1).await?;
    let session = Some(test.session.as_str());
    let mut arrivals = test.providers.hold_children();
    let first = test.client.rpc(session, assignment("first")).await?;
    let running = arrivals.recv().await.context("first child did not start")?;
    let second = test.client.rpc(session, assignment("second")).await?;
    let target = &first.agent.id;
    let queued = test
        .client
        .rpc(session, FollowUp::new("obsolete", target, "Do not restart"))
        .await?;
    assert!(arrivals.try_recv().is_err());
    test.client
        .rpc(session, Interrupt::new("interrupt", target))
        .await?;
    let next = arrivals.recv().await.context("capacity was not released")?;
    drop(arrivals);
    assert_eq!(next.thread, root_thread(&second.agent.id));
    next.release().await?;
    let tasks = wait_for_children(&test.store, &test.session, 3).await?;
    for record in [&first, &queued] {
        let task = tasks
            .iter()
            .find(|task| task.id == record.task.id)
            .context("missing interrupted task")?;
        assert_eq!(task.state, ExchangeState::Cancelled);
    }
    assert_eq!(running.control.submitted_inputs(&running.thread).len(), 1);
    let resumed = test
        .client
        .rpc(
            session,
            FollowUp::new("resume", target, "Resume explicitly"),
        )
        .await?;
    assert_eq!(resumed.agent.id, *target);
    let tasks = wait_for_children(&test.store, &test.session, 4).await?;
    assert!(
        tasks
            .iter()
            .any(|task| task.id == resumed.task.id && task.state == ExchangeState::Complete)
    );
    assert_eq!(running.control.submitted_inputs(&running.thread).len(), 2);
    assert_eq!(
        test.client.rpc(session, assignment("first")).await?.task.id,
        first.task.id
    );
    assert_eq!(test.store.list_agent_task(&test.session)?.len(), 4);
    test.shutdown().await
}
