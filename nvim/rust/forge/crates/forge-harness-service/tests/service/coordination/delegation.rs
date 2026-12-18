use super::*;
use forge_harness::protocol::configuration::ConfigureSession;
use forge_test::provider::step::tool;

use crate::descriptor;
use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
use forge_test::provider::{EventFixtureProvider, call_tool, native_result};

/// Keep a child report out of status while the parent provider holds its native echo.
#[tokio::test(start_paused = true)]
async fn acknowledged_child_report_stays_out_of_steering_status() -> Result<()> {
    use crate::projection::{Transcript, text};

    let providers = crate::MockProvider::default();
    let finish = Arc::new(tokio::sync::Notify::new());
    let release = finish.clone();
    let receipts = Arc::new(std::sync::Mutex::new(Vec::new()));
    let accepted = receipts.clone();
    let parent = EventFixtureProvider::new(descriptor(), move |request, _, start, _| {
        let release = release.clone();
        let accepted = accepted.clone();
        async move {
            start.observed(1).await?;
            call_tool(&request, "agent_spawn", worker("Check the tides")).await?;
            release.notified().await;
            let mut coverage = request.input_coverage();
            coverage.append(&mut accepted.lock().unwrap());
            Ok(forge_provider_api::TurnResult::new(
                TurnOutcome::Completed {
                    stop_reason: TurnCompletionReason::Normal,
                },
                2,
                None,
                coverage,
                Vec::new(),
                None,
            )
            .expect("distinct steering receipts"))
        }
    });
    let (sender, mut steers) = tokio::sync::mpsc::unbounded_channel();
    parent.with_steering(move |request| {
        let receipts = receipts.clone();
        let sender = sender.clone();
        async move {
            let receipt = request.delivery.receipt().expect("journaled steer");
            let covered = forge_provider_api::CoveredInput::new(
                receipt.id().clone(),
                receipt.attempt_id()?,
            );
            receipts.lock().unwrap().push(covered);
            let _ = sender.send(request.scope.exchange_id);
            Ok(())
        }
    });
    providers.session(parent.with_models(vec![forge_test::model("mock-model")]));
    let mut test = open(Test::new().provider(providers), 1).await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    let mut children = test.providers.hold_children();
    let opening = test.submit("Plan a route").await?;
    let child = children.recv().await.context("missing child")?;
    child.release().await?;
    let exchange_id = steers.recv().await.context("missing child report")?;
    test.client
        .submit(&test.session, "route", "Avoid ferries")
        .await?;
    while !test
        .store
        .load_exchange(exchange_id.as_str())?
        .is_some_and(|exchange| exchange.has_input_node("route"))
    {
        tokio::task::yield_now().await;
    }
    let revision = transcript.snapshot().await?.revision;
    tokio::time::advance(Duration::from_millis(64)).await;
    let status = text(&transcript.sync(revision).await?.status);
    assert!(status.contains("Avoid ferries"), "{status}");
    assert!(!status.contains("Child results"), "{status}");
    tokio::time::resume();
    finish.notify_one();
    test.settled(&opening).await?;
    test.shutdown().await
}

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
    assert_eq!(
        test.chat("Inspect first").await?.state(),
        ExchangeState::Complete
    );
    let failure = test
        .client
        .rpc(Some(&test.session), assignment("cannot-copy"))
        .await
        .expect_err("copy failure was ignored");
    assert!(
        format!("{failure:#}").contains("agent_rejected"),
        "{failure:#}"
    );
    let forks = native.take_forks();
    let [fork] = forks.as_slice() else {
        forge_harness::bail!("expected one native copy request, got {forks:?}");
    };
    let ForkSource::Checkpoint { checkpoint, .. } = &fork.source else {
        forge_harness::bail!("expected a settled checkpoint, got {:?}", fork.source);
    };
    assert_eq!(checkpoint.as_str(), "first-checkpoint");
    assert!(test.store.list_agent_task(&test.session)?.is_empty());
    test.shutdown().await
}

// A continuation can deliver child results in recovered inputs as well as the current input.
async fn delegating_parent(
    assignments: &'static [&'static str],
    outcome: TurnOutcome,
) -> Result<(Test, tokio::sync::mpsc::UnboundedReceiver<String>)> {
    let providers = crate::MockProvider::default();
    let (sender, reports) = tokio::sync::mpsc::unbounded_channel();
    let initial = std::sync::Mutex::new(Some(outcome));
    let native = EventFixtureProvider::new(descriptor(), move |request, _, start, _| {
        let sender = sender.clone();
        let initial = initial.lock().unwrap().take();
        async move {
            start.observed(1).await?;
            if let Some(outcome) = initial {
                for text in assignments {
                    call_tool(&request, "agent_spawn", worker(text)).await?;
                }
                return Ok(native_result(&request, outcome));
            }
            for input in request
                .recovered_inputs
                .iter()
                .map(|prior| &prior.input)
                .chain([&request.input])
            {
                let _ = sender.send(forge_provider_api::forge::input_block(input));
            }
            Ok(native_result(
                &request,
                TurnOutcome::Completed {
                    stop_reason: TurnCompletionReason::Normal,
                },
            ))
        }
    });
    providers.session(native.with_models(vec![forge_test::model("mock-model")]));
    let test = open(Test::new().provider(providers), assignments.len()).await?;
    Ok((test, reports))
}

#[tokio::test]
async fn model_delegation_reports_each_interrupted_child_once() -> Result<()> {
    let (mut test, mut reports) = delegating_parent(
        &["Inspect client", "Inspect server"],
        TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::Normal,
        },
    )
    .await?;
    let mut arrivals = test.providers.hold_children();
    let prompt = test.submit("Delegate both investigations").await?;
    let _child = arrivals.recv().await.context("missing first child")?;
    let _sibling = arrivals.recv().await.context("missing sibling")?;
    test.client
        .rpc(
            Some(&test.session),
            forge_harness::protocol::agent::InterruptAll {
                operation_id: Some("cancel".into()),
            },
        )
        .await?;
    assert_eq!(
        test.settled(&prompt).await?.state(),
        ExchangeState::Complete
    );
    let delivered: String = std::iter::from_fn(|| reports.try_recv().ok()).collect();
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
    use forge_provider_api::{
        ProviderFailure, ProviderFailureKind, ProviderOperation, turn::RetryDecision,
    };
    let failure = TurnOutcome::Failed {
        error: ProviderFailure::new(ProviderOperation::TurnStart, ProviderFailureKind::Protocol),
        retry: RetryDecision::NotAllowed,
    };
    let (mut test, _reports) = delegating_parent(&["Inspect client"], failure).await?;
    test.submit("Delegate then fail").await?;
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
    let mut access = test
        .store
        .load_session(&test.session)?
        .context("missing parent")?
        .access;
    access.read_access = forge_provider_api::access::DirectoryScope::Workspace;
    access.write_access = forge_provider_api::access::WriteScope::Workspace;
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().access(access),
        )
        .await?;

    const WRITER: &str = "---\nname: writer\nforge:\n  write_access: write\n---\nFix it.\n";
    const READER: &str = "---\nname: writer\nforge:\n  write_access: read\n---\nInspect only.\n";
    let request = |operation: &str| {
        StartAgent::new(
            operation,
            SpawnAgentRequest {
                profile: Some("writer".into()),
                text: "Fix it.".into(),
                access: None,
            },
        )
    };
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
            .rpc(Some(&test.session), request(operation))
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
    let mut start = StartAgent::new(
        "escalation",
        SpawnAgentRequest {
            profile: Some("reader".into()),
            text: "Inspect".into(),
            access: Some(SpawnAccess::Write),
        },
    );
    assert!(test.client.rpc(session, start.clone()).await.is_err());
    assert!(test.store.list_agent_task(&test.session)?.is_empty());
    let mut arrivals = test.providers.hold_children();
    start.assignment.access = Some(SpawnAccess::Read);
    start.operation_id = Some("read".into());
    let receipt = test.client.rpc(session, start).await?;
    let child = arrivals.recv().await.context("missing reader")?;
    test.client
        .rpc(
            session,
            ConfigureSession::default().approval_mode(forge_harness::session::ApprovalMode::Deny),
        )
        .await?;
    let target = &receipt.agent.id;
    let reader = test
        .store
        .load_session(target)?
        .context("missing child session")?;
    assert_eq!(
        reader.access.write_access,
        forge_provider_api::access::WriteScope::Off
    );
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
    use forge_harness::agent::{ProfileOverride, SaveProfile};
    test.client
        .rpc(
            Some(&test.session),
            SaveProfile::Override(ProfileOverride {
                id: "builtin:worker".into(),
                provider: Some("copilot".into()),
                ..Default::default()
            }),
        )
        .await?;
    test.chat("Finished discovery").await?;
    let mut arrivals = test.providers.hold_children();
    test.provider()
        .turn([tool(
            "agent_spawn",
            SpawnAgentRequest {
                access: Some(SpawnAccess::Read),
                ..worker("Inspect the workspace.")
            },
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
        .rpc(
            Some(&test.session),
            FollowUp::new("continue", agent, "Continue"),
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
