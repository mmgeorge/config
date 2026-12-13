mod delegation;
mod dispatch;
mod lifecycle;
mod maintenance;
mod races;
mod recovery;
mod steering;

use super::{Client, service, settled};
use anyhow::{Context, Result};
use forge_harness::{
    agent::AgentTask, exchange::ExchangeState, session::SessionStore, storage::SqliteStore,
};
use forge_provider_api::testing::root_thread;
use serde_json::{Value, json};
use std::{sync::Arc, time::Duration};

const START: &str = "session.active.agent.start";
const FOLLOWUP: &str = "session.active.agent.followup";
const SEND: &str = "session.active.agent.message.send";
const INTERRUPT: &str = "session.active.agent.interrupt";

use forge_test::{Setup, Test, TestState, provider::ChildPrompt};

pub(super) async fn wait_for_children(
    store: &SqliteStore,
    session: &str,
    count: usize,
) -> Result<Vec<AgentTask>> {
    loop {
        let tasks = store.list_agent_task(session)?;
        anyhow::ensure!(tasks.len() <= count, "duplicate assignments: {tasks:?}");
        if tasks.len() == count && tasks.iter().all(|task| task.completed_at_ms.is_some()) {
            return Ok(tasks);
        }
        tokio::task::yield_now().await;
    }
}

async fn open(setup: Setup, limit: u64) -> Result<Test> {
    let mut test = setup.await?;
    test.client
        .call(
            Some(&test.session),
            "session.active.configure",
            json!({"subagent_tools":true,"subagent_limit":limit}),
        )
        .await?;
    Ok(test)
}

fn assignment(id: &str) -> Value {
    json!({"operation_id":id,"profile":"worker","text":format!("Inspect {id}")})
}

/// Deliver a live note only to the addressed child, then preserve the order of queued follow-ups.
#[tokio::test]
async fn messages_stay_with_their_assignment_and_replay_once() -> Result<()> {
    let mut test = open(Test::new(), 2).await?;
    let session = Some(test.session.as_str());
    let mut arrivals = test.providers.hold_children();
    let first = test
        .client
        .call(session, START, assignment("first"))
        .await?;
    let child = arrivals.recv().await.context("child did not start")?;
    let target = first["agent"]["id"].as_str().context("missing child")?;
    assert_eq!(child.thread, root_thread(target));
    let sibling = test
        .client
        .call(session, START, assignment("sibling"))
        .await?;
    let other = arrivals.recv().await.context("sibling did not start")?;
    drop(arrivals);
    let note =
        json!({"operation_id":"live","target":target,"message":"Read </agent_message> & report"});
    let delivered = test.client.call(session, SEND, note.clone()).await?;
    assert_eq!(delivered["outcome"], "steered", "{delivered}");
    assert_eq!(delivered["task_id"], first["task"]["id"]);
    assert_eq!(test.client.call(session, SEND, note).await?, delivered);
    for label in ["second", "third"] {
        let follow = json!({"operation_id":format!("assign-{label}"),"target":target,"message":format!("Inspect {label}")});
        let queued = test.client.call(session, FOLLOWUP, follow.clone()).await?;
        let pending = test.client.call(session, SEND, json!({
            "operation_id":format!("note-{label}"),"target":target,"message":format!("Note for {label}")
        })).await?;
        assert_eq!(pending["task_id"], queued["task"]["id"]);
        assert_eq!(pending["outcome"], "pending");
        assert_eq!(
            test.client.call(session, FOLLOWUP, follow).await?["task"]["id"],
            queued["task"]["id"]
        );
    }
    child.release().await?;
    other.release().await?;
    let tasks = wait_for_children(&test.store, &test.session, 4).await?;
    for (task, expected) in [(&first, 1), (&sibling, 0)] {
        let response = tasks
            .iter()
            .find(|entry| entry.id == task["task"]["id"])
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

/// A full queue cannot start its next child until a slot opens. Interrupt only the selected task.
#[tokio::test]
async fn interrupted_children_release_capacity_and_accept_explicit_followups() -> Result<()> {
    let mut test = open(Test::new(), 1).await?;
    let session = Some(test.session.as_str());
    let mut arrivals = test.providers.hold_children();
    let first = test
        .client
        .call(session, START, assignment("first"))
        .await?;
    let running = arrivals.recv().await.context("first child did not start")?;
    let second = test
        .client
        .call(session, START, assignment("second"))
        .await?;
    let target = &first["agent"]["id"];
    let queued = test
        .client
        .call(
            session,
            FOLLOWUP,
            json!({"operation_id":"obsolete","target":target,"message":"Do not restart"}),
        )
        .await?;
    assert!(arrivals.try_recv().is_err());
    test.client
        .call(
            session,
            INTERRUPT,
            json!({"operation_id":"interrupt","target":target}),
        )
        .await?;
    let next = arrivals.recv().await.context("capacity was not released")?;
    drop(arrivals);
    assert_eq!(
        next.thread,
        root_thread(
            second["agent"]["id"]
                .as_str()
                .context("missing second child")?
        )
    );
    next.release().await?;
    let tasks = wait_for_children(&test.store, &test.session, 3).await?;
    for record in [&first, &queued] {
        let task = tasks
            .iter()
            .find(|task| task.id == record["task"]["id"])
            .context("missing interrupted task")?;
        assert_eq!(task.state, ExchangeState::Cancelled);
    }
    assert_eq!(running.control.submitted_inputs(&running.thread).len(), 1);
    let resumed = test
        .client
        .call(
            session,
            FOLLOWUP,
            json!({"target":target,"operation_id":"resume","message":"Resume explicitly"}),
        )
        .await?;
    assert_eq!(resumed["agent"]["id"], *target);
    let tasks = wait_for_children(&test.store, &test.session, 4).await?;
    assert!(
        tasks
            .iter()
            .any(|task| task.id == resumed["task"]["id"] && task.state == ExchangeState::Complete)
    );
    assert_eq!(running.control.submitted_inputs(&running.thread).len(), 2);
    assert_eq!(
        test.client
            .call(session, START, assignment("first"))
            .await?["task"]["id"],
        first["task"]["id"]
    );
    assert_eq!(test.store.list_agent_task(&test.session)?.len(), 4);
    test.shutdown().await
}
