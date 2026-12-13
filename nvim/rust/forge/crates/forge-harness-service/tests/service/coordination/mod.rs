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
use forge_provider_api::testing::{
    ProviderTestControl, TestControlCommand, TestControlResult, TestHoldId, root_thread,
};
use serde_json::{Value, json};
use std::{sync::Arc, task::Poll, time::Duration};

const START: &str = "session.active.agent.start";
const FOLLOWUP: &str = "session.active.agent.followup";
const SEND: &str = "session.active.agent.message.send";
const INTERRUPT: &str = "session.active.agent.interrupt";

pub(super) struct ChildPrompt {
    pub(super) control: Arc<dyn ProviderTestControl>,
    hold: TestHoldId,
    pub(super) thread: forge_provider_api::ThreadId,
}

impl ChildPrompt {
    pub(super) async fn release(&self) -> Result<()> {
        self.control
            .dispatch(
                &root_thread("fixture"),
                TestControlCommand::Release {
                    id: self.hold.clone(),
                },
            )
            .await?;
        Ok(())
    }
}

/// Each child gets its own provider. Arm its first prompt at creation, before the owner can send.
pub(super) fn hold_children(
    root: &tempfile::TempDir,
) -> (
    forge_provider_fixtures::RegistrationGuard,
    tokio::sync::mpsc::UnboundedReceiver<ChildPrompt>,
) {
    let (arrived, receiver) = tokio::sync::mpsc::unbounded_channel();
    let runtime = tokio::runtime::Handle::current();
    let registration = forge_provider_fixtures::register(
        root.path(),
        move |launch, path, generation| {
            let instance = (forge_provider_mock::REGISTRATION.create)(launch, path, generation)?;
            let control = instance
                .test_control
                .clone()
                .expect("mock provider control");
            let owner = root_thread("fixture");
            let command = TestControlCommand::Hold {
                mode: None,
                any_owner: true,
            };
            let hold = match control
                .dispatch(&owner, command)
                .as_mut()
                .poll(&mut std::task::Context::from_waker(std::task::Waker::noop()))
            {
                Poll::Ready(Ok(TestControlResult::Held { id })) => id,
                _ => panic!("mock must arm a response hold before returning its provider"),
            };
            let arrived = arrived.clone();
            runtime.spawn(async move {
            tokio::select! {
                _ = arrived.closed() => {}
                result = control.dispatch(&owner, TestControlCommand::Wait { id: hold.clone() }) => {
                    if let Ok(TestControlResult::Pending { response }) = result {
                        let _ = arrived.send(ChildPrompt { control: control.clone(), hold, thread: response.thread_id });
                    }
                }
            }
        });
            Ok(instance)
        },
    );
    (registration, receiver)
}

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

async fn open(
    client: &mut Client<'_>,
    root: &tempfile::TempDir,
    limit: u64,
) -> Result<(String, SqliteStore)> {
    let (id, store) = client.open_session(root).await?;
    client
        .call(
            Some(&id),
            "session.active.configure",
            json!({"subagent_tools":true,"subagent_limit":limit}),
        )
        .await?;
    Ok((id, store))
}

fn assignment(id: &str) -> Value {
    json!({"operation_id":id,"profile":"worker","text":format!("Inspect {id}")})
}

/// Deliver a live note only to the addressed child, then preserve the order of queued follow-ups.
#[tokio::test]
async fn messages_stay_with_their_assignment_and_replay_once() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (id, store) = open(&mut client, &root, 2).await?;
    let session = Some(id.as_str());
    let (registration, mut arrivals) = hold_children(&root);
    let first = client.call(session, START, assignment("first")).await?;
    let child = arrivals.recv().await.context("child did not start")?;
    let target = first["agent"]["id"].as_str().context("missing child")?;
    assert_eq!(child.thread, root_thread(target));
    let sibling = client.call(session, START, assignment("sibling")).await?;
    let other = arrivals.recv().await.context("sibling did not start")?;
    drop(registration);
    let note =
        json!({"operation_id":"live","target":target,"message":"Read </agent_message> & report"});
    let delivered = client.call(session, SEND, note.clone()).await?;
    assert_eq!(delivered["outcome"], "steered", "{delivered}");
    assert_eq!(delivered["task_id"], first["task"]["id"]);
    assert_eq!(client.call(session, SEND, note).await?, delivered);
    for label in ["second", "third"] {
        let follow = json!({"operation_id":format!("assign-{label}"),"target":target,"message":format!("Inspect {label}")});
        let queued = client.call(session, FOLLOWUP, follow.clone()).await?;
        let pending = client.call(session, SEND, json!({
            "operation_id":format!("note-{label}"),"target":target,"message":format!("Note for {label}")
        })).await?;
        assert_eq!(pending["task_id"], queued["task"]["id"]);
        assert_eq!(pending["outcome"], "pending");
        assert_eq!(
            client.call(session, FOLLOWUP, follow).await?["task"]["id"],
            queued["task"]["id"]
        );
    }
    child.release().await?;
    other.release().await?;
    let tasks = wait_for_children(&store, &id, 4).await?;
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
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// A full queue cannot start its next child until a slot opens. Interrupt only the selected task.
#[tokio::test]
async fn interrupted_children_release_capacity_and_accept_explicit_followups() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (id, store) = open(&mut client, &root, 1).await?;
    let session = Some(id.as_str());
    let (registration, mut arrivals) = hold_children(&root);
    let first = client.call(session, START, assignment("first")).await?;
    let running = arrivals.recv().await.context("first child did not start")?;
    let second = client.call(session, START, assignment("second")).await?;
    let target = &first["agent"]["id"];
    let queued = client
        .call(
            session,
            FOLLOWUP,
            json!({"operation_id":"obsolete","target":target,"message":"Do not restart"}),
        )
        .await?;
    assert!(arrivals.try_recv().is_err());
    client
        .call(
            session,
            INTERRUPT,
            json!({"operation_id":"interrupt","target":target}),
        )
        .await?;
    let next = arrivals.recv().await.context("capacity was not released")?;
    assert_eq!(
        next.thread,
        root_thread(
            second["agent"]["id"]
                .as_str()
                .context("missing second child")?
        )
    );
    drop(registration);
    next.release().await?;
    let tasks = wait_for_children(&store, &id, 3).await?;
    for record in [&first, &queued] {
        let task = tasks
            .iter()
            .find(|task| task.id == record["task"]["id"])
            .context("missing interrupted task")?;
        assert_eq!(task.state, ExchangeState::Cancelled);
    }
    assert_eq!(running.control.submitted_inputs(&running.thread).len(), 1);
    let resumed = client
        .call(
            session,
            FOLLOWUP,
            json!({"target":target,"operation_id":"resume","message":"Resume explicitly"}),
        )
        .await?;
    assert_eq!(resumed["agent"]["id"], *target);
    let tasks = wait_for_children(&store, &id, 4).await?;
    assert!(
        tasks
            .iter()
            .any(|task| task.id == resumed["task"]["id"] && task.state == ExchangeState::Complete)
    );
    assert_eq!(running.control.submitted_inputs(&running.thread).len(), 2);
    assert_eq!(
        client.call(session, START, assignment("first")).await?["task"]["id"],
        first["task"]["id"]
    );
    assert_eq!(store.list_agent_task(&id)?.len(), 4);
    host.sessions.shutdown(Duration::from_secs(5)).await
}
