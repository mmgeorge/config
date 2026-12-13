use super::*;

use crate::{descriptor, install};
use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
use forge_provider_fixtures::{EventFixtureProvider, call_tool, native_result};

#[tokio::test]
async fn model_delegation_reports_each_interrupted_child_once() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (sender, mut reports) = tokio::sync::mpsc::unbounded_channel();
    let first = Arc::new(std::sync::atomic::AtomicBool::new(true));
    let native = EventFixtureProvider::new(descriptor(), move |request, _, start, _| {
        let sender = sender.clone();
        let first = first.clone();
        async move {
            start.observed(1).await?;
            if first.swap(false, std::sync::atomic::Ordering::Relaxed) {
                for text in ["Inspect client", "Inspect server"] {
                    call_tool(
                        &request,
                        "agent_spawn",
                        json!({"profile":"worker","text":text}),
                    )
                    .await?;
                }
            } else {
                for input in request
                    .recovered_inputs
                    .iter()
                    .map(|earlier| &earlier.input)
                    .chain(std::iter::once(&request.input))
                {
                    sender
                        .send(forge_provider_api::forge::input_block(input))
                        .unwrap();
                }
            }
            Ok(native_result(
                &request,
                TurnOutcome::Completed {
                    stop_reason: TurnCompletionReason::Normal,
                },
            ))
        }
    });
    let registration = install(&root, native)?;
    let (id, store) = open(&mut client, &root, 2).await?;
    drop(registration);
    let (_registration, mut arrivals) = hold_children(&root);
    client
        .submit(&id, "delegate", "Delegate both investigations")
        .await?;
    let _child = arrivals.recv().await.context("missing first child")?;
    let _sibling = arrivals.recv().await.context("missing sibling")?;
    client
        .call(
            Some(&id),
            "session.active.agent.interrupt_all",
            json!({"operation_id":"cancel"}),
        )
        .await?;
    let parent = settled(&store, &id, 1).await?.remove(0);
    assert_eq!(parent.state(), ExchangeState::Complete);
    let mut delivered = String::new();
    while let Ok(report) = reports.try_recv() {
        delivered.push_str(&report);
    }
    assert_eq!(
        delivered.matches("Cancelled by the user").count(),
        2,
        "{delivered}"
    );
    for task in wait_for_children(&store, &id, 2).await? {
        assert_eq!(task.state, ExchangeState::Cancelled);
        assert_eq!(
            task.cancelled_by,
            Some(forge_harness::agent::AgentSource::User)
        );
        assert!(task.parent_reported);
        assert_eq!(
            delivered
                .matches(&format!("assignment_id=\"{}\"", task.id))
                .count(),
            1,
            "{delivered}"
        );
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn root_failure_collects_a_running_child_without_a_synthesis_turn() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let native = EventFixtureProvider::new(descriptor(), |request, _, start, _| async move {
        start.observed(1).await?;
        call_tool(
            &request,
            "agent_spawn",
            json!({"profile":"worker","text":"Inspect client"}),
        )
        .await?;
        Ok(native_result(
            &request,
            TurnOutcome::Failed {
                error: forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Protocol,
                ),
                retry: forge_provider_api::turn::RetryDecision::NotAllowed,
            },
        ))
    });
    let registration = install(&root, native)?;
    let (id, store) = open(&mut client, &root, 1).await?;
    drop(registration);
    client.submit(&id, "delegate", "Delegate then fail").await?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    let tasks = store.list_agent_task(&id)?;
    let parent = store.list_exchange(&id)?.remove(0);
    assert_eq!(parent.state(), ExchangeState::Failed, "children: {tasks:?}");
    assert_eq!(parent.turn.len(), 1);
    assert_eq!(tasks.len(), 1);
    assert!(tasks[0].completed_at_ms.is_some(), "{tasks:?}");
    assert!(!tasks[0].parent_reported);
    assert_eq!(tasks[0].parent_exchange_id, parent.id);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn child_writes_obey_the_admitted_profile_even_after_parent_changes() -> Result<()> {
    let root = tempfile::tempdir()?;
    let profiles = root.path().join(".rulesync/subagents");
    std::fs::create_dir_all(&profiles)?;
    std::fs::write(
        profiles.join("reader.md"),
        "---\nname: reader\nforge:\n  write_access: read\n---\nInspect only.\n",
    )?;
    let host = service();
    let mut client = Client::new(&host);
    let (id, store) = open(&mut client, &root, 1).await?;
    let session = Some(id.as_str());
    let mut start =
        json!({"operation_id":"escalation","profile":"reader","text":"Inspect","access":"write"});
    assert!(client.call(session, START, start.clone()).await.is_err());
    assert!(store.list_agent_task(&id)?.is_empty());
    let (_registration, mut arrivals) = hold_children(&root);
    start["access"] = json!("read");
    start["operation_id"] = json!("read");
    let receipt = client.call(session, START, start).await?;
    let child = arrivals.recv().await.context("missing reader")?;
    client
        .call(
            session,
            "session.active.configure",
            json!({"approval_mode":"deny"}),
        )
        .await?;
    let target = receipt["agent"]["id"]
        .as_str()
        .context("missing child identity")?;
    let reader = store
        .load_session(target)?
        .context("missing child session")?;
    assert_eq!(serde_json::to_value(reader.access.write_access)?, "off");
    child.release().await?;
    assert_eq!(
        wait_for_children(&store, &id, 1).await?[0].state,
        ExchangeState::Complete
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn cross_provider_handoff_shares_finished_history_only_on_first_assignment() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (id, store) = open(&mut client, &root, 1).await?;
    let session = Some(id.as_str());
    client
        .call(
            session,
            "session.active.configure",
            json!({"lsp_tools":true}),
        )
        .await?;
    client
        .call(
            session,
            "agent.profile.save",
            json!({"id":"builtin:worker","provider":"copilot"}),
        )
        .await?;
    client.submit(&id, "finished", "Finished discovery").await?;
    settled(&store, &id, 1).await?;
    let (registration, mut arrivals) = hold_children(&root);
    client
        .mock(
            &id,
            json!({"operation":"script","script":{"steps":[
        {"kind":"tool_call","name":"agent_spawn","arguments":{
            "profile":"worker","access":"read","text":"Inspect the workspace."
        }}
    ],"terminal":"completed"}}),
        )
        .await?;
    client.submit(&id, "delegate", "Active assignment").await?;
    let child = arrivals
        .recv()
        .await
        .context("missing cross-provider assignment")?;
    drop(registration);
    child.release().await?;
    settled(&store, &id, 2).await?;
    let tasks = wait_for_children(&store, &id, 1).await?;
    let agent = &tasks[0].agent_id;
    assert_eq!(
        store
            .load_session(agent)?
            .context("missing child")?
            .provider,
        "copilot"
    );
    client
        .call(
            session,
            FOLLOWUP,
            json!({"operation_id":"continue","target":agent,"message":"Continue"}),
        )
        .await?;
    wait_for_children(&store, &id, 2).await?;
    let inputs = child.control.submitted_inputs(&child.thread);
    assert_eq!(inputs.len(), 2);
    let handoff = &inputs[0].message_block;
    assert!(handoff.contains("Finished discovery"), "{handoff}");
    assert!(!handoff.contains("Active assignment"), "{handoff}");
    assert!(
        handoff.find("</handoff>").context("missing handoff")?
            < handoff
                .find("Inspect the workspace.")
                .context("missing assignment")?
    );
    assert!(!inputs[1].message_block.contains("<handoff "));
    assert!(inputs[1].message_block.contains("Continue"));
    host.sessions.shutdown(Duration::from_secs(5)).await
}
