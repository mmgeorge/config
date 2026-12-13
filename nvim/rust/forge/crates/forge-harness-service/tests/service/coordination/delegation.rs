use super::*;
use forge_test::provider::step::tool;

use crate::descriptor;
use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
use forge_test::provider::{EventFixtureProvider, call_tool, native_result};

/// The provider reports a usable checkpoint but refuses to copy its conversation.
#[tokio::test]
async fn failed_native_copy_does_not_admit_a_fresh_child() -> Result<()> {
    use forge_provider_api::{CheckpointId, ForkSource, TurnResult};

    let providers = crate::MockProvider::default();
    let native = EventFixtureProvider::new(descriptor(), |request, _, start, _| async move {
        start.observed(1).await?;
        Ok(TurnResult::new(
            TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            2,
            None,
            request.input_coverage(),
            Vec::new(),
            Some(CheckpointId::new("first-checkpoint").unwrap()),
        )
        .expect("one accepted input"))
    });
    providers.session(crate::with_models(native.clone())?);
    let mut test = open(Test::new().provider(providers), 1).await?;
    let prompt = test.submit("Inspect first").await?;
    assert_eq!(
        test.settled(&prompt).await?.state(),
        ExchangeState::Complete
    );
    let failure = test
        .client
        .call(Some(&test.session), START, assignment("cannot-copy"))
        .await
        .expect_err("copy failure was ignored");
    assert!(
        format!("{failure:#}").contains("agent_rejected"),
        "{failure:#}"
    );
    let forks = native.take_forks();
    let [fork] = forks.as_slice() else {
        anyhow::bail!("expected one native copy request, got {forks:?}");
    };
    let ForkSource::Checkpoint { checkpoint, .. } = &fork.source else {
        anyhow::bail!("expected a settled checkpoint, got {:?}", fork.source);
    };
    assert_eq!(checkpoint.as_str(), "first-checkpoint");
    assert!(test.store.list_agent_task(&test.session)?.is_empty());
    test.shutdown().await
}

#[tokio::test]
async fn model_delegation_reports_each_interrupted_child_once() -> Result<()> {
    let providers = crate::MockProvider::default();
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
    providers.session(crate::with_models(native)?);
    let mut test = open(Test::new().provider(providers), 2).await?;
    let mut arrivals = test.providers.hold_children();
    test.client
        .submit(&test.session, "delegate", "Delegate both investigations")
        .await?;
    let _child = arrivals.recv().await.context("missing first child")?;
    let _sibling = arrivals.recv().await.context("missing sibling")?;
    test.client
        .call(
            Some(&test.session),
            "session.active.agent.interrupt_all",
            json!({"operation_id":"cancel"}),
        )
        .await?;
    let parent = settled(&test.store, &test.session, 1).await?.remove(0);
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
    for task in wait_for_children(&test.store, &test.session, 2).await? {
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
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn root_failure_collects_a_running_child_without_a_synthesis_turn() -> Result<()> {
    let providers = crate::MockProvider::default();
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
    providers.session(crate::with_models(native)?);
    let mut test = open(Test::new().provider(providers), 1).await?;
    test.client
        .submit(&test.session, "delegate", "Delegate then fail")
        .await?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    let tasks = test.store.list_agent_task(&test.session)?;
    let parent = test.store.list_exchange(&test.session)?.remove(0);
    assert_eq!(parent.state(), ExchangeState::Failed, "children: {tasks:?}");
    assert_eq!(parent.turn.len(), 1);
    assert_eq!(tasks.len(), 1);
    assert!(tasks[0].completed_at_ms.is_some(), "{tasks:?}");
    assert!(!tasks[0].parent_reported);
    assert_eq!(tasks[0].parent_exchange_id, parent.id);
    test.shutdown().await
}

#[tokio::test]
async fn child_spawn_access_rechecks_authority_after_preparation() -> Result<()> {
    let state = TestState::new()?;
    let profiles = state.path().join(".rulesync/subagents");
    std::fs::create_dir_all(&profiles)?;
    let profile = profiles.join("writer.md");
    let mut test = open(Test::new().state(state), 1).await?;
    let mut access = test.client.state(&test.session).await?["session"]["access"].clone();
    access["read_access"] = json!("workspace");
    access["write_access"] = json!("workspace");
    test.client
        .call(
            Some(&test.session),
            "session.active.configure",
            json!({"access":access}),
        )
        .await?;

    const WRITER: &str = "---\nname: writer\nforge:\n  write_access: write\n---\nFix it.\n";
    const READER: &str = "---\nname: writer\nforge:\n  write_access: read\n---\nInspect only.\n";
    let request =
        |operation: &str| json!({"operation_id":operation,"profile":"writer","text":"Fix it."});
    for operation in ["downgrade", "remove", "unchanged"] {
        let (catalog, _) = forge_test::provider::held_provider(descriptor());
        let (child, mut turns) = forge_test::provider::held_provider(descriptor());
        test.providers.child_with_catalog(
            crate::with_models(catalog.clone())?,
            crate::with_models(child)?,
        );
        std::fs::write(&profile, WRITER)?;
        // The child resolves its model after selecting the profile and before reserving a slot.
        let path = profile.clone();
        catalog.with_model_list_answer(move || {
            if operation == "downgrade" {
                std::fs::write(&path, READER).unwrap();
            } else if operation == "remove" {
                std::fs::remove_file(&path).unwrap();
            }
            async { Ok(()) }
        });
        let result = test
            .client
            .call(Some(&test.session), START, request(operation))
            .await;
        if operation == "unchanged" {
            result?;
            turns
                .recv()
                .await
                .context("missing writer")?
                .finish(TurnOutcome::Completed {
                    stop_reason: TurnCompletionReason::Normal,
                })?;
            assert_eq!(
                wait_for_children(&test.store, &test.session, 1).await?[0].state,
                ExchangeState::Complete
            );
            continue;
        }
        let failure = result.expect_err("admitted child with stale write authority");
        assert!(
            format!("{failure:#}").contains("agent_rejected"),
            "{failure:#}"
        );
        if operation == "downgrade" {
            assert_eq!(std::fs::read_to_string(&profile)?, READER);
        } else {
            assert!(!profile.try_exists()?);
        }
        assert!(test.store.list_agent_task(&test.session)?.is_empty());
    }
    test.shutdown().await
}

#[tokio::test]
async fn child_writes_obey_the_admitted_profile_even_after_parent_changes() -> Result<()> {
    let state = TestState::new()?;
    let profiles = state.path().join(".rulesync/subagents");
    std::fs::create_dir_all(&profiles)?;
    std::fs::write(
        profiles.join("reader.md"),
        "---\nname: reader\nforge:\n  write_access: read\n---\nInspect only.\n",
    )?;
    let mut test = open(Test::new().state(state), 1).await?;
    let session = Some(test.session.as_str());
    let mut start =
        json!({"operation_id":"escalation","profile":"reader","text":"Inspect","access":"write"});
    assert!(
        test.client
            .call(session, START, start.clone())
            .await
            .is_err()
    );
    assert!(test.store.list_agent_task(&test.session)?.is_empty());
    let mut arrivals = test.providers.hold_children();
    start["access"] = json!("read");
    start["operation_id"] = json!("read");
    let receipt = test.client.call(session, START, start).await?;
    let child = arrivals.recv().await.context("missing reader")?;
    test.client
        .call(
            session,
            "session.active.configure",
            json!({"approval_mode":"deny"}),
        )
        .await?;
    let target = receipt["agent"]["id"]
        .as_str()
        .context("missing child identity")?;
    let reader = test
        .store
        .load_session(target)?
        .context("missing child session")?;
    assert_eq!(serde_json::to_value(reader.access.write_access)?, "off");
    child.release().await?;
    assert_eq!(
        wait_for_children(&test.store, &test.session, 1).await?[0].state,
        ExchangeState::Complete
    );
    test.shutdown().await
}

#[tokio::test]
async fn cross_provider_handoff_shares_finished_history_only_on_first_assignment() -> Result<()> {
    let mut test = open(Test::new(), 1).await?;
    let session = Some(test.session.as_str());
    test.client
        .call(
            session,
            "session.active.configure",
            json!({"lsp_tools":true}),
        )
        .await?;
    test.client
        .call(
            session,
            "agent.profile.save",
            json!({"id":"builtin:worker","provider":"copilot"}),
        )
        .await?;
    test.client
        .submit(&test.session, "finished", "Finished discovery")
        .await?;
    settled(&test.store, &test.session, 1).await?;
    let mut arrivals = test.providers.hold_children();
    test.client
        .provider(&test.session)
        .turn([tool(
            "agent_spawn",
            json!({
                "profile":"worker","access":"read","text":"Inspect the workspace."
            }),
        )])
        .await?;
    test.client
        .submit(&test.session, "delegate", "Active assignment")
        .await?;
    let child = arrivals
        .recv()
        .await
        .context("missing cross-provider assignment")?;
    drop(arrivals);
    child.release().await?;
    settled(&test.store, &test.session, 2).await?;
    let tasks = wait_for_children(&test.store, &test.session, 1).await?;
    let agent = &tasks[0].agent_id;
    assert_eq!(
        test.store
            .load_session(agent)?
            .context("missing child")?
            .provider,
        "copilot"
    );
    test.client
        .call(
            session,
            FOLLOWUP,
            json!({"operation_id":"continue","target":agent,"message":"Continue"}),
        )
        .await?;
    wait_for_children(&test.store, &test.session, 2).await?;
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
    test.shutdown().await
}
