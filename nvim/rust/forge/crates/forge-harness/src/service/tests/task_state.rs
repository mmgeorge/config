use super::super::{HarnessBroker, SessionController};
use super::bootstrap::{initialize, service};
use crate::storage::SqliteStore;
use anyhow::{Context, Result};
use forge_protocol::message::Request;
use serde_json::json;
use std::sync::Arc;
use std::time::Duration;

/// Keep goal completion and final prose distinct from native settlement, then admit another input.
#[tokio::test]
async fn goal_completion_settles_final_response_and_accepts_next_input() -> Result<()> {
    goal_request_waits_for_native_completion(false, false).await
}

/// A queued prompt must wait for the successor of the exchange that advanced the goal.
#[tokio::test]
async fn goal_successor_starts_ahead_of_a_queued_follow_up() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;

    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    let provider = controller.provider_handle();
    let script = provider
        .mock_response_control()
        .context("mock controls missing")?;
    let hold = || async {
        let result = script
            .dispatch(
                &session_id,
                MockResponseCommand::Hold {
                    mode: None,
                    any_session: false,
                },
            )
            .await?;
        Ok::<_, anyhow::Error>(result["id"].as_str().context("hold id missing")?.to_owned())
    };
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    let first = hold().await?;
    service
        .dispatch(
            Some(session_id.clone()),
            goal_command_request("transition", "goal", 2),
            &sink,
        )
        .await?;
    script
        .dispatch(&session_id, MockResponseCommand::Wait { id: first.clone() })
        .await?;
    service.dispatch(Some(session_id.clone()), Request {
        id: 3,
        method: "session.input.apply".into(),
        params: json!({"id":"queue-after-goal","action":{"kind":"submit","message":{
            "id":"follow-up","text":"Run this after the goal","intent":"queue","attachments":[]
        }}}),
    }, &sink).await?;
    let successor = hold().await?;
    script
        .dispatch(&session_id, MockResponseCommand::Release { id: first })
        .await?;
    script
        .dispatch(&session_id, MockResponseCommand::Wait { id: successor })
        .await?;

    let exchanges = SqliteStore::read_only(&controller.data_root)?.list_exchange(&session_id)?;
    let first = exchanges
        .first()
        .context("the first exchange disappeared")?;
    let second = exchanges.get(1).context("the successor did not open")?;
    assert_eq!(first.state(), crate::exchange::ExchangeState::Complete);
    assert!(
        matches!(
            second.opening,
            crate::exchange::ExchangeOpening::TaskContinuation { .. }
        ),
        "a queued follow-up ran ahead of the goal: {:?}",
        second.opening
    );
    for exchange in [first, second] {
        let id = exchange
            .input_message_id
            .as_deref()
            .context("task input lost its receipt identity")?;
        assert!(
            !crate::input::has_admitted_input(&controller.coordinator.submissions, id)?,
            "task input {id} was admitted to the shared queue"
        );
    }
    assert!(
        controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .iter()
            .any(|message| message.id == "follow-up"
                && message.delivery() == crate::input::InputDelivery::Queued)
    );
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    Ok(())
}

/// Keep a blocking request pending until the provider's final response settles.
#[tokio::test]
async fn goal_blocking_waits_for_native_completion() -> Result<()> {
    goal_request_waits_for_native_completion(true, false).await
}

/// Native interruption must retain its cause and reject the earlier completion request.
#[tokio::test]
async fn goal_completion_does_not_override_native_interruption() -> Result<()> {
    goal_request_waits_for_native_completion(false, true).await
}

/// A goal the model reports blocked publishes a status that names the reason and the commands
/// that resume or end it, instead of an idle status beside a winbar that reads `blocked`.
#[tokio::test]
async fn blocked_goal_status_names_its_reason() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
    };
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?
        .dispatch(
            &session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps: vec![
                        TestPromptStep::ToolCall {
                            name: "goal_blocked".into(),
                            arguments: json!({"reason":"Needs external input"}),
                        },
                        TestPromptStep::Message {
                            content: TestMessageContent::Response,
                            text: "I cannot continue without the credentials.".into(),
                        },
                    ],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let published = Arc::new(std::sync::Mutex::new(Vec::<serde_json::Value>::new()));
    let recorded = published.clone();
    let reader = tokio::spawn(async move {
        while let Some(frame) = output.recv().await? {
            let event: serde_json::Value = serde_json::from_slice(frame.bytes())?;
            if event["event"] == "session_changed" {
                recorded
                    .lock()
                    .unwrap()
                    .push(event["payload"]["snapshot"]["status"].clone());
            }
        }
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    service
        .dispatch(
            Some(session_id.clone()),
            goal_command_request("rpc", "goal", 2),
            &sink,
        )
        .await?;
    let status = tokio::time::timeout(Duration::from_secs(2), async {
        loop {
            let blocked = controller
                .task_controller
                .current()?
                .is_some_and(|task| task.status() == crate::task::TaskStatus::Blocked);
            if blocked
                && controller.coordinator.execution.available_permits() == 1
                && let Some(status) = published
                    .lock()
                    .unwrap()
                    .last()
                    .filter(|status| status["kind"] != "working")
                    .cloned()
            {
                break Ok::<_, anyhow::Error>(status);
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the goal never settled blocked")??;
    assert_eq!(status["kind"], "blocked", "{status}");
    assert_eq!(
        status["reason"], "the model reported: Needs external input",
        "{status}"
    );
    controller.finish_exchange_owner().await?;
    reader.abort();
    let result = reader.await;
    assert!(result.is_ok() || result.is_err_and(|error| error.is_cancelled()));
    Ok(())
}

/// Exercise terminal requests through the same native response barrier.
async fn goal_request_waits_for_native_completion(blocked: bool, interrupted: bool) -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
    };
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    let provider = controller.provider_handle();
    provider
        .mock_response_control()
        .context("mock controls missing")?
        .dispatch(
            &session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps: vec![
                        TestPromptStep::ToolCall {
                            name: if blocked {
                                "goal_blocked"
                            } else {
                                "goal_complete"
                            }
                            .into(),
                            arguments: if blocked {
                                json!({"reason":"Needs external input"})
                            } else {
                                json!({"summary":"Goal finished"})
                            },
                        },
                        TestPromptStep::CollectionBarrier {
                            id: TestHoldId::new("goal-collected")?,
                        },
                        TestPromptStep::Barrier {
                            id: TestHoldId::new("goal-requested")?,
                        },
                        TestPromptStep::Message {
                            content: TestMessageContent::Response,
                            text: "Implemented the goal".into(),
                        },
                    ],
                    terminal: if interrupted {
                        TestPromptTerminal::Cancelled
                    } else {
                        TestPromptTerminal::Completed
                    },
                },
            },
        )
        .await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    service
        .dispatch(
            Some(session_id.clone()),
            goal_command_request("rpc", "goal", 2),
            &sink,
        )
        .await?;
    let control = provider
        .mock_response_control()
        .context("mock controls missing")?;
    tokio::time::timeout(
        Duration::from_secs(2),
        control.dispatch(
            &session_id,
            MockResponseCommand::Wait {
                id: "goal-requested".into(),
            },
        ),
    )
    .await??;
    let task = controller
        .task_controller
        .current()?
        .context("goal disappeared before native completion")?;
    assert_eq!(task.status(), crate::task::TaskStatus::Running);
    assert_eq!(controller.coordinator.execution.available_permits(), 0);
    control
        .dispatch(
            &session_id,
            MockResponseCommand::Release {
                id: "goal-requested".into(),
            },
        )
        .await?;
    tokio::time::timeout(
        Duration::from_secs(2),
        control.dispatch(
            &session_id,
            MockResponseCommand::Wait {
                id: "goal-collected".into(),
            },
        ),
    )
    .await??;
    assert_eq!(
        controller
            .task_controller
            .current()?
            .context("goal changed before collection")?
            .status(),
        crate::task::TaskStatus::Running
    );
    assert_eq!(controller.coordinator.execution.available_permits(), 0);
    control
        .dispatch(
            &session_id,
            MockResponseCommand::Release {
                id: "goal-collected".into(),
            },
        )
        .await?;
    let store = SqliteStore::open(&controller.data_root)?;
    for ordinal in 1..=2 {
        tokio::time::timeout(Duration::from_secs(2), async {
            loop {
                if let Some(exchange) = store.latest_exchange(&session_id)?
                    && exchange.ordinal == ordinal
                    && exchange.completed_at_ms().is_some()
                    && controller.coordinator.execution.available_permits() == 1
                {
                    assert_eq!(
                        exchange.state(),
                        if interrupted {
                            crate::exchange::ExchangeState::Interrupted
                        } else {
                            crate::exchange::ExchangeState::Complete
                        }
                    );
                    break Ok::<(), anyhow::Error>(());
                }
                tokio::task::yield_now().await;
            }
        })
        .await
        .context("completed goal stranded the session")??;
        if interrupted {
            assert_eq!(
                controller
                    .task_controller
                    .current()?
                    .context("interrupted goal disappeared")?
                    .status(),
                crate::task::TaskStatus::Running
            );
            assert_eq!(
                store.list_exchange(&session_id)?.len(),
                1,
                "interrupted request must not reserve another turn"
            );
            break;
        }
        if blocked {
            assert_eq!(
                controller
                    .task_controller
                    .current()?
                    .context("blocked goal disappeared")?
                    .status(),
                crate::task::TaskStatus::Blocked
            );
            break;
        }
        assert!(controller.task_controller.current()?.is_none());
        if ordinal == 1 {
            service
                .dispatch(
                    Some(session_id.clone()),
                    Request {
                        id: 3,
                        method: "session.prompt.submit".into(),
                        params: json!({"operation_id":"after-goal","text":"Continue after completion"}),
                    },
                    &sink,
                )
                .await?;
        }
    }
    controller.finish_exchange_owner().await?;
    reader.abort();
    let result = reader.await;
    assert!(result.is_ok() || result.is_err_and(|error| error.is_cancelled()));
    Ok(())
}

/// Exercise the real mock-provider file boundary, immutable submission, and dirty-draft guard.
#[tokio::test]
async fn directory_planning_submits_real_files_and_preserves_review_snapshot() -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    service
        .dispatch(
            Some(session_id.clone()),
            Request {
                id: 2,
                method: "session.prompt.submit".into(),
                params: json!({"operation_id":"allow-draft-files","text":"/yolo"}),
            },
            &sink,
        )
        .await?;
    service.dispatch(Some(session_id.clone()), Request {
        id: 3, method: "session.prompt.submit".into(),
        params: json!({"operation_id":"directory-plan","text":"/plan Add an isolated callable"}),
    }, &sink).await?;
    let plan = tokio::time::timeout(Duration::from_secs(2), async {
        loop {
            let current = controller.task_controller.current()?;
            if let Some(task) = current
                && let crate::task::WorkflowSnapshot::Plan { plan } = &task.workflow
                && plan.artifact.state == crate::plan::PlanState::AwaitingReview
                && controller.coordinator.execution.available_permits() == 1
            {
                break Ok::<_, anyhow::Error>(plan.artifact.clone());
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("filesystem planning never reached review")??;
    let files = crate::plan::PlanFileStore::new(&controller.data_root, root.path())?;
    let directory = files.authoring_directory(&session_id, &plan.id);
    assert_eq!(std::fs::read_dir(&directory)?.count(), 2);
    let proposal = directory.join("files/src/change.rs");
    assert!(std::fs::read_to_string(&proposal)?.contains("pub fn requested_change();"));
    let accepted_candidate =
        files.read_submitted_document(&session_id, &plan.id, plan.model_revision)?;
    files.authoring_require_current(&session_id, &accepted_candidate)?;
    std::fs::write(&proposal, "/// Revise the proposal.\npub fn changed();\n")?;
    assert!(
        files
            .authoring_require_current(&session_id, &accepted_candidate)
            .is_err()
    );
    assert_eq!(
        files.read_submitted_document(&session_id, &plan.id, plan.model_revision)?,
        accepted_candidate
    );
    controller.finish_exchange_owner().await?;
    reader.abort();
    let result = reader.await;
    assert!(result.is_ok() || result.is_err_and(|error| error.is_cancelled()));
    Ok(())
}

/// Approval retains the planning invocation until its own native terminal result.
#[tokio::test]
async fn plan_acceptance_waits_for_planning_and_keeps_cancel_available() -> Result<()> {
    plan_acceptance_case(false, false, false).await
}

/// A later explicit cancellation supersedes approval without admitting Execute.
#[tokio::test]
async fn cancellation_supersedes_pending_plan_acceptance() -> Result<()> {
    plan_acceptance_case(true, false, false).await
}

/// Automatic approval uses the same non-interrupting native and collection boundary.
#[tokio::test]
async fn automatic_plan_acceptance_waits_for_planning() -> Result<()> {
    plan_acceptance_case(false, true, false).await
}

/// A pending phase request survives a scan interval and retains its progress until settlement.
#[tokio::test]
async fn progress_scan_after_a_phase_request_keeps_the_request() -> Result<()> {
    plan_acceptance_case(false, false, true).await
}

/// Drive one planning-to-execution case, optionally advancing the scan timer across the handoff.
async fn plan_acceptance_case(cancel: bool, automatic: bool, scan: bool) -> Result<()> {
    use crate::buffer::session::PresentationRequest;
    use crate::exchange::command::{
        Command, CommandId, CommandRequest, InputControl, PlanExecutionSelection, TaskCommand,
    };
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    // The editor draws what the presentation publishes, so completion is read from an open
    // transcript rather than from a fresh snapshot of durable state.
    let transcript = forge_buffer::identity::DocumentId("transcript:plan-acceptance".into());
    let (sink, mut output) = forge_protocol::outbound::channel();
    let published = service
        .document(
            Some(session_id.clone()),
            PresentationRequest::Open {
                document: transcript.clone(),
                view: forge_buffer::identity::ViewId("view:plan-acceptance".into()),
                width: forge_buffer::width::WidthProfile::default(),
            },
            &sink,
        )
        .await?;
    let status_document: forge_buffer::identity::DocumentId =
        serde_json::from_value(published["status"]["document"].clone())?;
    let files = crate::plan::PlanFileStore::new(&controller.data_root, root.path())?;
    let mut document = crate::plan::test_fixture("acceptance-fixture", "Retain planning ownership");
    let mut design = crate::plan::DeclarationDesign::open(root.path())?;
    design.document.objective = "Retain planning ownership".into();
    design.document.background = "A native turn is still responding.".into();
    design.document.design = "Wait for native completion before execution.".into();
    design.proposed_source.insert(
        "src/owner.rs".into(),
        "/// Own state.\npub struct Owner;\n".into(),
    );
    design.parsed = crate::plan::DeclarationDesign::scratch(design.proposed_source.clone())?.parsed;
    document.design = Some(design);
    let mut plan = files
        .prepare_entry(
            &session_id,
            "Retain planning ownership".into(),
            Some(document),
            1,
        )?
        .record;
    let (document, _, digest) =
        files.submit_document_revision(&session_id, &plan.id, 1, plan.document_version)?;
    plan.document_version = document.version;
    plan.submitted_version = Some(document.version);
    plan.model_revision = 1;
    plan.review_digest = Some(digest);
    plan.state = crate::plan::PlanState::AwaitingReview;
    let mut store = SqliteStore::open(&controller.data_root)?;
    store.save_plan(&plan)?;
    let mut planning = crate::task::TaskSnapshot::plan(plan.clone(), 1);
    if automatic {
        planning.plan_execution = Some(crate::task::PlanExecutionChoice {
            execution: crate::task::ExecutionEntry {
                approval_mode: crate::session::ApprovalMode::Allow,
                executor: crate::session::PlanExecutor::default(),
                compact: false,
            },
            comment: None,
        });
    }
    controller.task_controller.change(
        &mut store,
        None,
        crate::task::TaskChange::Install(Box::new(crate::task::Task::try_from(planning)?)),
        1,
    )?;
    let provider = controller.provider_handle();
    let script = provider
        .mock_response_control()
        .context("mock controls missing")?;
    script
        .dispatch(
            &session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps: vec![TestPromptStep::Barrier {
                        id: TestHoldId::new("planning-response")?,
                    }],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    service.dispatch(Some(session_id.clone()), Request { id: 2, method: "session.prompt.submit".into(),
        params: json!({"operation_id":"planning-response-input","text":"Explain the proposed implementation."}) }, &sink).await?;
    tokio::time::timeout(
        Duration::from_secs(2),
        script.dispatch(
            &session_id,
            MockResponseCommand::Wait {
                id: "planning-response".into(),
            },
        ),
    )
    .await??;
    let current = controller.task_controller.current()?;
    let selection = PlanExecutionSelection::capture(
        &plan,
        current.as_ref(),
        crate::task::command::ExecuteSelection {
            approval_mode: Some(crate::session::ApprovalMode::Allow),
            plan_compact: Some(false),
            ..Default::default()
        },
    )?;
    let command = CommandRequest {
        id: CommandId::new("accept-while-planning")?,
        command: Command::Task(TaskCommand::ExecutePlan(selection)),
        input_control: InputControl::AtExecution,
    };
    let mut duplicate_command = command.clone();
    let accepted_owner = controller.clone();
    let accepted_sink = sink.clone();
    let automatic_command = if automatic {
        controller
            .exchange_owner
            .execute_command(Command::Task(TaskCommand::SetAutoAccept(
                crate::exchange::command::PlanAcceptancePolicy {
                    target: crate::exchange::command::TaskSelection::capture(
                        current.as_ref().unwrap(),
                    ),
                    enabled: true,
                },
            )))
            .await?;
        Some(
            crate::task::command::SessionCommand::approved_revision(
                &controller.task_controller.current()?.unwrap(),
            )?
            .context("automatic approval was not eligible")?,
        )
    } else {
        None
    };
    if let Some(automatic_command) = &automatic_command {
        duplicate_command.command = Command::Task(
            TaskCommand::from_session_action(
                &automatic_command.action,
                current.as_ref(),
                Some(&plan),
                None,
            )?
            .context("automatic command must select execution")?,
        );
    }
    let terminal_id = format!(
        "plan_acceptance:{}",
        automatic_command
            .as_ref()
            .map_or("accept-while-planning", |command| command
                .operation_id
                .as_str())
    );
    let acceptance = tokio::spawn(async move {
        if let Some(automatic_command) = automatic_command {
            super::super::task_state::apply_command(
                &accepted_owner,
                accepted_owner.observer.session_id(),
                &automatic_command,
                None,
                8,
                &accepted_sink,
            )
            .await?;
        } else {
            accepted_owner
                .exchange_owner
                .execute_identified(command, accepted_sink)
                .await?;
        }
        Ok::<(), anyhow::Error>(())
    });
    tokio::time::timeout(Duration::from_secs(2), async {
        loop {
            if matches!(
                store.terminal_disposition(&session_id, &terminal_id)?,
                Some(crate::storage::TerminalDisposition::Pending)
            ) {
                break Ok::<(), anyhow::Error>(());
            }
            if acceptance.is_finished() {
                let decision = controller
                    .exchange_owner
                    .command_status(CommandId::new(
                        terminal_id.strip_prefix("plan_acceptance:").unwrap(),
                    )?)
                    .await?;
                anyhow::bail!("acceptance finished before the planning turn: {decision:?}");
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("approval did not reach its pending boundary")??;
    assert_eq!(
        controller.task_controller.current()?.unwrap().kind(),
        crate::task::TaskKind::Plan
    );
    assert!(!acceptance.is_finished());
    if cancel {
        tokio::time::timeout(
            Duration::from_secs(2),
            controller
                .exchange_owner
                .execute_command(Command::CancelExchange(Default::default())),
        )
        .await??;
        assert!(acceptance.await?.is_err());
        assert_eq!(
            controller.task_controller.current()?.unwrap().kind(),
            crate::task::TaskKind::Plan
        );
    } else {
        script
            .dispatch(
                &session_id,
                MockResponseCommand::Script {
                    script: TestPromptScript {
                        acceptance: TestInputAcceptance::BeforeResponse,
                        steps: vec![
                            TestPromptStep::Barrier {
                                id: TestHoldId::new("implement-ready")?,
                            },
                            TestPromptStep::ToolCall {
                                name: "plan_complete".into(),
                                arguments: json!({"summary":"Added the owner"}),
                            },
                            TestPromptStep::CollectionBarrier {
                                id: TestHoldId::new("implement-collected")?,
                            },
                            TestPromptStep::Barrier {
                                id: TestHoldId::new("implement-requested")?,
                            },
                            TestPromptStep::Message {
                                content: forge_provider_api::testing::TestMessageContent::Response,
                                text: "Implementation finished; Harness will check it.".into(),
                            },
                        ],
                        terminal: TestPromptTerminal::Completed,
                    },
                },
            )
            .await?;
        let duplicate_owner = controller.clone();
        let duplicate_sink = sink.clone();
        let mut duplicate_command = duplicate_command;
        let mut repeated_command = duplicate_command.clone();
        repeated_command.id = CommandId::new("repeat-committed-revision")?;
        duplicate_command.id = CommandId::new("same-approved-revision")?;
        let duplicate = tokio::spawn(async move {
            duplicate_owner
                .exchange_owner
                .execute_identified(duplicate_command, duplicate_sink)
                .await
        });
        let journal = crate::exchange::journal::CommandJournal::open_metadata(
            &controller.data_root,
            &session_id,
        )?;
        tokio::time::timeout(Duration::from_secs(2), async {
            loop {
                if journal
                    .lookup(&CommandId::new("same-approved-revision")?)?
                    .is_some_and(|record| {
                        matches!(
                            record.state,
                            crate::exchange::journal::CommandState::Active { .. }
                        )
                    })
                {
                    break Ok::<(), anyhow::Error>(());
                }
                anyhow::ensure!(
                    !duplicate.is_finished(),
                    "duplicate approval did not join the pending decision"
                );
                tokio::task::yield_now().await;
            }
        })
        .await??;
        script
            .dispatch(
                &session_id,
                MockResponseCommand::Release {
                    id: "planning-response".into(),
                },
            )
            .await?;
        tokio::time::timeout(Duration::from_secs(3), acceptance).await???;
        tokio::time::timeout(Duration::from_secs(3), duplicate).await???;
        let before = controller.task_controller.current()?.unwrap();
        let Command::Task(TaskCommand::ExecutePlan(original)) = &repeated_command.command else {
            unreachable!()
        };
        let accepted = store.load_plan(&plan.id)?.unwrap();
        let repeated_selection =
            PlanExecutionSelection::capture(&accepted, Some(&before), original.request().clone())?;
        let mut changed_settings = original.request().clone();
        changed_settings.approval_mode = Some(crate::session::ApprovalMode::Deny);
        let different =
            PlanExecutionSelection::capture(&accepted, Some(&before), changed_settings)?;
        assert!(
            store
                .committed_plan_acceptance(&session_id, &different)?
                .is_none()
        );
        repeated_command.command = Command::Task(TaskCommand::ExecutePlan(repeated_selection));
        controller
            .exchange_owner
            .execute_identified(repeated_command, sink.clone())
            .await?;
        assert_eq!(
            controller.task_controller.current()?.unwrap().revision,
            before.revision
        );

        let history = store.list_exchange(&session_id)?;
        assert_eq!(
            history
                .iter()
                .find(|exchange| exchange.ordinal == 1)
                .unwrap()
                .state(),
            crate::exchange::ExchangeState::Complete
        );
        assert!(matches!(
            store.terminal_disposition(&session_id, &terminal_id)?,
            Some(crate::storage::TerminalDisposition::Committed { .. })
        ));
        tokio::time::timeout(
            Duration::from_secs(2),
            script.dispatch(
                &session_id,
                MockResponseCommand::Wait {
                    id: "implement-ready".into(),
                },
            ),
        )
        .await??;
        std::fs::create_dir_all(root.path().join("src"))?;
        std::fs::write(
            root.path().join("src/owner.rs"),
            "/// Own state.\npub struct Owner;\n",
        )?;
        if scan {
            // Outside Verify a scan reports empty progress, so progress an earlier Verify scan
            // left behind is what the next scan changes.
            let task = controller.task_controller.current()?.unwrap();
            let crate::task::WorkflowSnapshot::Implement { execution } = &task.workflow else {
                anyhow::bail!("the Implement turn has no execution");
            };
            let mut stale = execution.record.clone();
            stale
                .progress
                .warning
                .push("Progress from an earlier Verify scan".into());
            controller.task_controller.apply(
                &mut SqliteStore::open(&controller.data_root)?,
                &task.permit(),
                crate::task::TaskEvent::ExecutionUpdated(Box::new(stale)),
                1,
            )?;
        }
        script
            .dispatch(
                &session_id,
                MockResponseCommand::Release {
                    id: "implement-ready".into(),
                },
            )
            .await?;
        let mut requested_progress = None;
        for barrier in ["implement-requested", "implement-collected"] {
            tokio::time::timeout(
                Duration::from_secs(2),
                script.dispatch(
                    &session_id,
                    MockResponseCommand::Wait { id: barrier.into() },
                ),
            )
            .await??;
            if scan {
                let task = controller.task_controller.current()?.unwrap();
                let crate::task::WorkflowSnapshot::Implement { execution } = &task.workflow else {
                    anyhow::bail!("phase request lost its execution");
                };
                let progress = &execution.record.progress;
                if barrier == "implement-requested" {
                    assert!(
                        progress
                            .warning
                            .iter()
                            .any(|text| text == "Progress from an earlier Verify scan")
                    );
                    requested_progress = Some(serde_json::to_vec(progress)?);
                    tokio::time::pause();
                    tokio::time::advance(Duration::from_secs(6)).await;
                    tokio::time::resume();
                } else {
                    // Reaching native collection proves the owner processed the turn after
                    // the interval elapsed. No periodic scan may rewrite pending evidence.
                    assert_eq!(requested_progress, Some(serde_json::to_vec(progress)?));
                }
            }
            assert_eq!(
                controller.task_controller.current()?.unwrap().phase(),
                crate::task::TaskPhase::Implement
            );
            assert_eq!(controller.coordinator.execution.available_permits(), 0);
            script
                .dispatch(
                    &session_id,
                    MockResponseCommand::Release { id: barrier.into() },
                )
                .await?;
        }
        tokio::time::timeout(Duration::from_secs(3), async {
            loop {
                if controller.task_controller.current()?.is_none()
                    && controller.coordinator.execution.available_permits() == 1
                {
                    break Ok::<(), anyhow::Error>(());
                }
                tokio::task::yield_now().await;
            }
        })
        .await
        .context("phase request did not finish through native collection and checking")??;
        // The execution settlement must publish completion and close the status split.
        // The bound only stops a hung test.
        let published_rows =
            |document: &forge_buffer::identity::DocumentId| -> Result<Vec<String>> {
                Ok(controller
                    .presentation
                    .lock()
                    .unwrap()
                    .snapshot(document)?
                    .block
                    .iter()
                    .flat_map(|block| block.text.rows().map(str::to_owned).collect::<Vec<_>>())
                    .collect())
            };
        let completed = tokio::time::timeout(Duration::from_secs(2), async {
            loop {
                let rows = published_rows(&transcript)?;
                if rows
                    .iter()
                    .any(|row| row.contains("◇ Plan complete: Structured plan"))
                    && published_rows(&status_document)?.is_empty()
                {
                    break Ok::<_, anyhow::Error>(rows);
                }
                tokio::task::yield_now().await;
            }
        })
        .await;
        let rows = match completed {
            Ok(rows) => rows?,
            Err(_) => anyhow::bail!(
                "execution settlement published no completion; transcript: {:#?}; status: {:#?}",
                published_rows(&transcript)?,
                published_rows(&status_document)?
            ),
        };
        assert_eq!(
            rows.iter()
                .filter(|row| row.contains("◇ Plan complete: Structured plan"))
                .count(),
            1,
            "the completed plan should have one transcript notice",
        );
        let execution = store
            .list_plan_execution(&session_id)?
            .into_iter()
            .find(|execution| execution.state == crate::plan::PlanExecutionState::Complete)
            .context("the completed task has no saved execution")?;
        let reference = execution
            .implementation_report
            .as_ref()
            .context("the completed execution has no saved report reference")?;
        let report = crate::plan::implementation_report::ImplementationReport::load(
            &store.objects,
            reference,
        )
        .context("the saved implementation report cannot be reopened")?;
        assert_eq!(report.accepted_revision, execution.revision);
        assert_eq!(report.file.len(), reference.files);
        let summary = reference.summary();
        assert!(
            rows.iter().any(|row| row.contains(&summary)),
            "the completed task published no implementation report row: {rows:#?}"
        );
        {
            let mut reopened = crate::buffer::session::SessionPresentation::new(session_id.clone());
            let document = forge_buffer::identity::DocumentId(
                "transcript:reopened-implementation-report".into(),
            );
            let view = forge_buffer::identity::ViewId("view:reopened-implementation-report".into());
            let width = forge_buffer::width::WidthProfile::default();
            let indexed = reopened.open_with_history(
                &store,
                document.clone(),
                view.clone(),
                width.clone(),
            )?;
            let heading = indexed
                .transcript
                .block
                .iter()
                .find(|block| block.text.rows().any(|row| row.contains(&summary)))
                .context(
                    "the saved implementation report is absent from reopened indexed history",
                )?;
            let node = heading
                .metadata
                .node
                .as_ref()
                .context("the reopened report has no expansion node")?;
            let revision_provenance = format!(
                "Original revision {} · accepted revision {}",
                report.original_revision, report.accepted_revision,
            );
            assert!(
                !indexed
                    .transcript
                    .block
                    .iter()
                    .flat_map(|block| block.text.rows())
                    .any(|row| row.contains(&revision_provenance)),
                "the unopened report should keep its body deferred"
            );
            reopened.dispatch(serde_json::from_value(json!({
                "operation": "node",
                "document": document,
                "view": view,
                "sequence": 1,
                "node": node.id,
                "generation": node.generation,
                "action": "set_expansion",
                "expanded": true,
                "rows": 64,
                "width": width,
            }))?)?;
            let details = reopened
                .snapshot(&document)?
                .block
                .iter()
                .flat_map(|block| block.text.rows())
                .collect::<Vec<_>>()
                .join("\n");
            assert!(
                details.contains(&revision_provenance),
                "reopened implementation report lost its revision provenance: {details}"
            );
        }
        assert!(controller.task_controller.current()?.is_none());
        assert!(
            store
                .list_exchange(&session_id)?
                .iter()
                .all(|exchange| exchange.state() == crate::exchange::ExchangeState::Complete)
        );
    }
    service.shutdown(Duration::from_secs(2)).await?;
    drop(sink);
    reader.await??;
    Ok(())
}

fn goal_command_request(transport: &str, command: &str, id: u64) -> Request {
    let operation = format!("{transport}-{command}-{id}");
    let text = if command == "goal" {
        "/goal Preserve the held provider".to_owned()
    } else {
        format!("/goal {command}")
    };
    let (method, params) = match transport {
        "transition" => (
            "session.command.apply".to_owned(),
            if command == "goal" {
                json!({"operation_id":operation,"action":"goal","text":"Preserve the held provider"})
            } else {
                json!({"operation_id":operation,"action":command})
            },
        ),
        "rpc" => (
            if command == "goal" {
                "session.goal.set".into()
            } else {
                format!("session.goal.{command}")
            },
            json!({"operation_id":operation,"objective":"Preserve the held provider"}),
        ),
        "prompt" => (
            "session.prompt.submit".into(),
            json!({"operation_id":operation,"text":text}),
        ),
        "steer" => (
            "session.turn.steer".into(),
            json!({"operation_id":operation,"text":text}),
        ),
        "input" => (
            "session.input.apply".into(),
            json!({"id":operation,"operation_id":operation,
            "action":{"kind":"submit","message":{"id":operation,"text":text,"intent":"auto","attachments":[]}}}),
        ),
        _ => unreachable!(),
    };
    Request { id, method, params }
}

#[tokio::test]
async fn task_control_aliases_collect_active_work_and_replay_owner_receipts_rpc_pause() -> Result<()>
{
    task_control_aliases_collect_active_work_and_replay_owner_receipts_case("rpc", "pause").await
}

/// Clearing a task during its running turn settles that turn's exchange before answering.
///
/// The clear collected the turn and parked its exchange for the next admission, which a cleared
/// task never schedules. The command answered success while the exchange still read `Paused` and
/// the status `◷ Paused`, and the `cleared` row appeared only after the next prompt.
#[tokio::test]
async fn task_control_aliases_collect_active_work_and_replay_owner_receipts_rpc_clear() -> Result<()>
{
    task_control_aliases_collect_active_work_and_replay_owner_receipts_case("rpc", "clear").await
}

/// Record the heading phases the stopped exchange passes through while `/task <action>` stops a
/// running goal turn, sampling the owner presentation at every scheduling point.
async fn task_control_heading_phases(action: &str) -> Result<Vec<String>> {
    use crate::provider::mock_response::MockResponseCommand;
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    controller.task_controller.change(
        &mut SqliteStore::open(&controller.data_root)?,
        None,
        crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
            "Stop the running goal turn".into(),
            Default::default(),
            1,
        ))),
        1,
    )?;
    let script = controller
        .provider_handle()
        .mock_response_control()
        .unwrap();
    let held = script
        .dispatch(
            &session_id,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let hold_id = held["id"].as_str().unwrap().to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    service
        .dispatch(
            Some(session_id.clone()),
            Request {
                id: 2,
                method: "session.input.apply".into(),
                params: json!({"id":"held-task-input","action":{"kind":"submit","message":{
            "id":"held-task-input","text":"Inspect startup","intent":"auto","attachments":[]}}}),
            },
            &sink,
        )
        .await?;
    script
        .dispatch(&session_id, MockResponseCommand::Wait { id: hold_id })
        .await?;
    let store = SqliteStore::read_only(&controller.data_root)?;
    let stopped = store.latest_exchange(&session_id)?.unwrap().id;
    // The heading reads the collection label first, then a paused clock after an interrupted
    // turn, then the exchange's terminal state.
    let heading = || -> Result<String> {
        let presentation = controller
            .presentation
            .lock()
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?;
        let Some(exchange) = presentation.resident_exchange(&stopped) else {
            drop(presentation);
            let settled = store
                .load_exchange_metadata(&stopped)?
                .filter(|exchange| exchange.is_finished())
                .context("an unfinished exchange disappeared from the owner presentation")?;
            return Ok(format!("{:?}", settled.state()).to_lowercase());
        };
        Ok(if exchange.collection.is_some() {
            "stopping".into()
        } else if exchange.activity() == crate::exchange::ExchangeActivity::Paused {
            "paused".into()
        } else if exchange.is_finished() {
            format!("{:?}", exchange.state()).to_lowercase()
        } else {
            "working".into()
        })
    };
    let mut phases = vec![heading()?];
    let request = goal_command_request("rpc", action, 10);
    let dispatched = service.dispatch(Some(session_id.clone()), request, &sink);
    let sampled = tokio::time::timeout(Duration::from_secs(4), async {
        loop {
            let current = heading()?;
            if phases.last() != Some(&current) {
                phases.push(current);
            }
            let task = controller.task_controller.current()?;
            let settled = if action == "pause" {
                task.is_some_and(|task| task.status() == crate::task::TaskStatus::Paused)
            } else {
                task.is_none()
            };
            if settled && controller.coordinator.execution.available_permits() == 1 {
                break Ok::<(), anyhow::Error>(());
            }
            tokio::task::yield_now().await;
        }
    });
    let (dispatched, sampled) = tokio::join!(dispatched, sampled);
    dispatched?;
    sampled.context("the task control never settled")??;
    let final_heading = heading()?;
    if phases.last() != Some(&final_heading) {
        phases.push(final_heading);
    }
    service.shutdown(Duration::from_secs(2)).await?;
    drop(sink);
    reader.await??;
    Ok(phases)
}

/// Clearing a running goal reads `Stopping` from the stop until the cleared exchange settles.
///
/// The stop's restart collection left the exchange with no collection label and an interrupted
/// turn, which reads as `Paused`, until the clear committed and closed it, so the status went
/// `Working → Stopping → Paused → Stopping → Idle` within a few hundred milliseconds.
#[tokio::test]
async fn task_clear_never_publishes_paused_while_stopping() -> Result<()> {
    let phases = task_control_heading_phases("clear").await?;
    assert_eq!(
        phases,
        ["working", "stopping", "cancelled"],
        "the clear passed through an intermediate state"
    );
    Ok(())
}

/// Pausing a running goal leaves the task paused and the old exchange cancelled.
#[tokio::test]
async fn task_pause_cancels_the_exchange_without_a_stopping_heading() -> Result<()> {
    let phases = task_control_heading_phases("pause").await?;
    assert_eq!(phases, ["working", "cancelled"]);
    Ok(())
}

/// A task control sent while `Ctrl-C` stops the running goal turn applies once the stop settles.
///
/// The control captured the task revision when it arrived. The stop then paused the task, which
/// advanced that revision, so the control was refused with "the selected task changed before the
/// command could apply" and the goal stayed paused.
async fn task_control_sent_while_stopping(action: &str) -> Result<Option<crate::task::Task>> {
    use crate::provider::mock_response::MockResponseCommand;
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    controller.task_controller.change(
        &mut SqliteStore::open(&controller.data_root)?,
        None,
        crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
            "Stop the running goal turn".into(),
            Default::default(),
            1,
        ))),
        1,
    )?;
    let script = controller
        .provider_handle()
        .mock_response_control()
        .unwrap();
    let held = script
        .dispatch(
            &session_id,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let hold_id = held["id"].as_str().unwrap().to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let frame_list = Arc::new(std::sync::Mutex::new(Vec::<serde_json::Value>::new()));
    let received = frame_list.clone();
    let reader = tokio::spawn(async move {
        while let Some(frame) = output.recv().await? {
            received
                .lock()
                .unwrap()
                .push(serde_json::from_slice(frame.bytes())?);
        }
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    service
        .dispatch(
            Some(session_id.clone()),
            Request {
                id: 2,
                method: "session.input.apply".into(),
                params: json!({"id":"held-task-input","action":{"kind":"submit","message":{
            "id":"held-task-input","text":"Inspect startup","intent":"auto","attachments":[]}}}),
            },
            &sink,
        )
        .await?;
    script
        .dispatch(&session_id, MockResponseCommand::Wait { id: hold_id })
        .await?;
    let running = controller.task_controller.current()?.unwrap();
    let cancel = service.dispatch(
        Some(session_id.clone()),
        Request {
            id: 9,
            method: "session.turn.cancel".into(),
            params: json!({"operation_id":"stop-before-control","restore_prompt_if_no_output":true}),
        },
        &sink,
    );
    let control = async {
        // Send the control only after the stop has been admitted, as a key typed during
        // `Stopping` does.
        tokio::task::yield_now().await;
        service
            .dispatch(
                Some(session_id.clone()),
                goal_command_request("transition", action, 10),
                &sink,
            )
            .await
    };
    let (cancelled, controlled) = tokio::join!(cancel, control);
    cancelled?;
    controlled?;
    let response = tokio::time::timeout(Duration::from_secs(4), async {
        loop {
            if let Some(frame) = frame_list
                .lock()
                .unwrap()
                .iter()
                .find(|frame| frame["id"] == 10)
            {
                break frame.clone();
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the task control was never answered")?;
    assert!(
        response.get("error").is_none(),
        "the control sent while stopping was refused: {response}"
    );
    tokio::time::timeout(Duration::from_secs(4), async {
        while controller.coordinator.execution.available_permits() != 1 {
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the stopped turn never released execution")?;
    let current = controller.task_controller.current()?;
    if let Some(task) = &current {
        assert_eq!(task.id, running.id, "the control replaced the task");
    }
    service.shutdown(Duration::from_secs(2)).await?;
    drop(sink);
    reader.abort();
    let _ = reader.await;
    Ok(current)
}

#[tokio::test]
async fn task_clear_sent_while_stopping_applies_after_the_stop() -> Result<()> {
    let current = task_control_sent_while_stopping("clear").await?;
    assert!(current.is_none(), "the goal survived its clear");
    Ok(())
}

#[tokio::test]
async fn task_pause_sent_while_stopping_applies_after_the_stop() -> Result<()> {
    let current = task_control_sent_while_stopping("pause").await?;
    assert_eq!(
        current.map(|task| task.status()),
        Some(crate::task::TaskStatus::Paused)
    );
    Ok(())
}

/// An output-free `Ctrl-C` of the turn that a task command started keeps that exchange.
///
/// The interrupt treated the task's first input like an unanswered prompt and deleted the exchange
/// with its task-start row, while the task stayed paused with its objective in neither the
/// composer nor the queue, so `/goal resume` later ran an objective the transcript no longer showed.
async fn interrupted_task_start_keeps_its_exchange(command: &str) -> Result<crate::task::Task> {
    use crate::provider::mock_response::MockResponseCommand;
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    let script = controller
        .provider_handle()
        .mock_response_control()
        .unwrap();
    let held = script
        .dispatch(
            &session_id,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let hold_id = held["id"].as_str().unwrap().to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    service
        .dispatch(
            Some(session_id.clone()),
            Request {
                id: 2,
                method: "session.prompt.submit".into(),
                params: json!({"operation_id":"start-task","text":command}),
            },
            &sink,
        )
        .await?;
    script
        .dispatch(&session_id, MockResponseCommand::Wait { id: hold_id })
        .await?;
    let store = SqliteStore::read_only(&controller.data_root)?;
    let started = store
        .latest_exchange(&session_id)?
        .context("the task start has no exchange")?;
    assert!(
        matches!(
            started.opening,
            crate::exchange::ExchangeOpening::TaskStarted { .. }
        ),
        "{:?}",
        started.opening
    );
    service
        .dispatch(
            Some(session_id.clone()),
            Request {
                id: 3,
                method: "session.turn.cancel".into(),
                params: json!({"operation_id":"interrupt-start","restore_prompt_if_no_output":true}),
            },
            &sink,
        )
        .await?;
    tokio::time::timeout(Duration::from_secs(4), async {
        loop {
            let settled = controller.coordinator.execution.available_permits() == 1
                && store
                    .load_exchange(&started.id)?
                    .is_none_or(|exchange| exchange.is_finished());
            if settled {
                break Ok::<(), anyhow::Error>(());
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the interrupt never settled")??;
    let exchange = store
        .load_exchange(&started.id)?
        .context("the interrupt deleted the exchange that started the task")?;
    assert_eq!(exchange.state(), crate::exchange::ExchangeState::Cancelled);
    let width = forge_buffer::width::WidthProfile {
        columns: 20,
        ..Default::default()
    };
    let summary = store
        .indexed_transcript_summary(&session_id, &started.id, &width)?
        .context("the task start has no settled transcript")?;
    let opening = summary
        .entry
        .block
        .iter()
        .find(|block| block.id.0.ends_with(":start"))
        .context("the settled transcript has no task opening")?;
    let rows = opening.text.wire_rows();
    assert!(rows.len() > 1 && rows[1].starts_with("  "), "{rows:?}");
    for fold in &opening.metadata.fold {
        assert_eq!(fold.start.row, rows.len(), "the fold hides a heading row");
    }
    assert_eq!(
        opening
            .metadata
            .layout
            .as_ref()
            .and_then(|layout| layout.marker.as_ref())
            .map(|marker| marker.text.as_str()),
        Some(if opening.metadata.fold.is_empty() {
            "◇"
        } else {
            "▸"
        })
    );
    let task = controller
        .task_controller
        .current()?
        .context("the interrupt removed the task")?;
    service.shutdown(Duration::from_secs(2)).await?;
    drop(sink);
    reader.abort();
    let _ = reader.await;
    Ok(task)
}

#[tokio::test]
async fn interrupted_goal_start_keeps_its_exchange_and_pauses() -> Result<()> {
    let task = interrupted_task_start_keeps_its_exchange("/goal Inspect startup").await?;
    assert_eq!(task.status(), crate::task::TaskStatus::Paused);
    Ok(())
}

#[tokio::test]
async fn interrupted_plan_start_keeps_its_exchange_and_pauses() -> Result<()> {
    let task = interrupted_task_start_keeps_its_exchange("/plan Inspect startup").await?;
    assert_eq!(task.status(), crate::task::TaskStatus::Paused);
    Ok(())
}

/// Resuming publishes the running task before returning its confirmed dispatch.
#[tokio::test]
async fn task_resume_publishes_the_resumed_task_before_dispatch_confirmation() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    let mut store = SqliteStore::open(&controller.data_root)?;
    controller.task_controller.change(
        &mut store,
        None,
        crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
            "Resume the paused goal".into(),
            Default::default(),
            1,
        ))),
        1,
    )?;
    let task = controller.task_controller.current()?.unwrap();
    controller.task_controller.change(
        &mut store,
        Some(&task.revision),
        crate::task::TaskChange::Pause,
        1,
    )?;
    let script = controller
        .provider_handle()
        .mock_response_control()
        .unwrap();
    script
        .dispatch(
            &session_id,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let published = Arc::new(std::sync::Mutex::new(Vec::<String>::new()));
    let recorded = published.clone();
    let reader = tokio::spawn(async move {
        while let Some(frame) = output.recv().await? {
            let event: serde_json::Value = serde_json::from_slice(frame.bytes())?;
            let entry = match event["event"].as_str() {
                Some("session_changed") => event["payload"]["snapshot"]["status"]["kind"]
                    .as_str()
                    .map(|kind| format!("status {kind}")),
                Some("input_changed")
                    if event["payload"]["snapshot"]["messages"]
                        .as_array()
                        .is_some_and(|messages| {
                            messages
                                .iter()
                                .any(|message| message["purpose"]["kind"] != "user")
                        }) =>
                {
                    Some("task input".to_owned())
                }
                _ if event["id"] == 10 && event["error"].is_null() => {
                    Some("task dispatched".into())
                }
                _ => None,
            };
            if let Some(entry) = entry {
                recorded.lock().unwrap().push(entry);
            }
        }
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    service
        .dispatch(
            Some(session_id.clone()),
            goal_command_request("transition", "resume", 10),
            &sink,
        )
        .await?;
    tokio::time::timeout(Duration::from_secs(4), async {
        loop {
            if published
                .lock()
                .unwrap()
                .iter()
                .any(|entry| entry == "task dispatched")
            {
                break;
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the resumed task never scheduled its input")?;
    let order = published.lock().unwrap().clone();
    let dispatched = order
        .iter()
        .position(|entry| entry == "task dispatched")
        .unwrap();
    assert!(
        order.iter().all(|entry| entry != "task input"),
        "resume published a queued task: {order:?}"
    );
    assert!(
        order[..dispatched]
            .iter()
            .any(|entry| entry.starts_with("status ") && entry != "status paused"),
        "the task input was published while the task still read paused: {order:?}"
    );
    service.shutdown(Duration::from_secs(2)).await?;
    drop(sink);
    reader.abort();
    let _ = reader.await;
    Ok(())
}

/// A continuation that `/goal pause` stops before the model produced anything leaves no row.
///
/// The pause parked the continuation exchange, and the next prompt closed it as a completed,
/// empty exchange: the transcript kept its continuation notice and an empty `Thought 0s` heading
/// above the new prompt.
#[tokio::test]
async fn paused_output_free_continuation_leaves_no_exchange() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    let mut writer = SqliteStore::open(&controller.data_root)?;
    controller.task_controller.change(
        &mut writer,
        None,
        crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
            "Continue the paused goal".into(),
            Default::default(),
            1,
        ))),
        1,
    )?;
    let task = controller.task_controller.current()?.unwrap();
    controller.task_controller.change(
        &mut writer,
        Some(&task.revision),
        crate::task::TaskChange::Pause,
        1,
    )?;
    drop(writer);
    let script = controller
        .provider_handle()
        .mock_response_control()
        .unwrap();
    let held = script
        .dispatch(
            &session_id,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let hold_id = held["id"].as_str().unwrap().to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    service
        .dispatch(
            Some(session_id.clone()),
            goal_command_request("transition", "resume", 10),
            &sink,
        )
        .await?;
    script
        .dispatch(&session_id, MockResponseCommand::Wait { id: hold_id })
        .await?;
    let store = SqliteStore::read_only(&controller.data_root)?;
    let continuation = store
        .latest_exchange(&session_id)?
        .context("the resumed goal has no exchange")?;
    assert!(
        matches!(
            continuation.opening,
            crate::exchange::ExchangeOpening::TaskContinuation { .. }
        ),
        "{:?}",
        continuation.opening
    );
    service
        .dispatch(
            Some(session_id.clone()),
            goal_command_request("transition", "pause", 11),
            &sink,
        )
        .await?;
    tokio::time::timeout(Duration::from_secs(4), async {
        loop {
            let paused = controller
                .task_controller
                .current()?
                .is_some_and(|task| task.status() == crate::task::TaskStatus::Paused);
            if paused && controller.coordinator.execution.available_permits() == 1 {
                break Ok::<(), anyhow::Error>(());
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the pause never settled")??;
    service
        .dispatch(
            Some(session_id.clone()),
            Request {
                id: 12,
                method: "session.prompt.submit".into(),
                params: json!({"operation_id":"after-pause","text":"Which file did you create last?"}),
            },
            &sink,
        )
        .await?;
    tokio::time::timeout(Duration::from_secs(4), async {
        loop {
            let answered = store
                .latest_exchange(&session_id)?
                .is_some_and(|latest| latest.id != continuation.id && latest.is_finished());
            if answered && controller.coordinator.execution.available_permits() == 1 {
                break Ok::<(), anyhow::Error>(());
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the prompt after the pause never settled")??;
    let remaining = store.load_exchange(&continuation.id)?;
    assert!(
        remaining.is_none(),
        "the output-free continuation stayed as {:?}",
        remaining.map(|exchange| exchange.state())
    );
    assert!(
        controller.task_controller.current()?.is_some(),
        "closing the continuation removed the paused goal"
    );
    service.shutdown(Duration::from_secs(2)).await?;
    drop(sink);
    reader.abort();
    let _ = reader.await;
    Ok(())
}

/// Run one transport and action variant of the scenario described above, each in its own test so a
/// variant reports independently and stays within the per-test time limit.
async fn task_control_aliases_collect_active_work_and_replay_owner_receipts_case(
    transport: &str,
    action: &str,
) -> Result<()> {
    use crate::buffer::session::PresentationRequest;
    use crate::provider::mock_response::MockResponseCommand;
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    controller.task_controller.change(
        &mut SqliteStore::open(&controller.data_root)?,
        None,
        crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
            "Collect selected task work".into(),
            Default::default(),
            1,
        ))),
        1,
    )?;
    let provider = controller.provider_handle();
    let script = provider.mock_response_control().unwrap();
    let held = script
        .dispatch(
            &session_id,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let hold_id = held["id"].as_str().unwrap().to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let transcript = forge_buffer::identity::DocumentId("active-task-clear".into());
    let opened_revision = if action == "clear" {
        let opened = service
            .document(
                Some(session_id.clone()),
                PresentationRequest::Open {
                    document: transcript.clone(),
                    view: forge_buffer::identity::ViewId("active-task-clear-view".into()),
                    width: forge_buffer::width::WidthProfile::default(),
                },
                &sink,
            )
            .await?;
        Some(serde_json::from_value(opened["transcript"]["revision"].clone())?)
    } else {
        None
    };
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    service
        .dispatch(
            Some(session_id.clone()),
            Request {
                id: 2,
                method: "session.input.apply".into(),
                params: json!({"id":"held-task-input","action":{"kind":"submit","message":{
            "id":"held-task-input","text":"Inspect startup","intent":"auto","attachments":[]}}}),
            },
            &sink,
        )
        .await?;
    script
        .dispatch(&session_id, MockResponseCommand::Wait { id: hold_id })
        .await?;
    let store = SqliteStore::open(&controller.data_root)?;
    let original = store.latest_exchange(&session_id)?.unwrap().id;
    let request = goal_command_request(transport, action, 10);
    service
        .dispatch(Some(session_id.clone()), request.clone(), &sink)
        .await?;
    async {
        loop {
            let current = controller.task_controller.current()?;
            let settled = if action == "pause" {
                current.is_some_and(|task| task.status() == crate::task::TaskStatus::Paused)
            } else {
                current.is_none()
            };
            if settled
                && controller.coordinator.execution.available_permits() == 1
                && controller
                    .coordinator
                    .submissions
                    .snapshot()?
                    .messages
                    .is_empty()
            {
                break;
            }
            tokio::task::yield_now().await;
        }
        Ok::<(), anyhow::Error>(())
    }
    .await?;
    let execution = controller.broker.lock().await.execution_registry();
    let active = execution
        .existing_owner(&crate::provider::ThreadOwner::root(&session_id))?
        .map(|engine| engine.active_invocation_snapshot())
        .transpose()?
        .flatten();
    assert!(active.is_none());
    assert!(Arc::ptr_eq(&provider, &controller.provider_handle()));
    let before = serde_json::to_value(controller.task_controller.current()?)?;
    let receipt_id =
        crate::exchange::command::CommandId::new(request.params["operation_id"].as_str().unwrap())?;
    assert!(
        controller
            .exchange_owner
            .command_status(receipt_id.clone())
            .await?
            .unwrap()
            .completion()
            .unwrap()
            .is_ok()
    );
    if let Some(revision) = opened_revision {
        let collected = store
            .load_exchange(&original)?
            .context("the cleared task lost its exchange")?;
        assert_eq!(
            collected.state(),
            crate::exchange::ExchangeState::Cancelled,
            "the cleared task's exchange did not settle before the command answered"
        );
        service
            .document(
                Some(session_id.clone()),
                PresentationRequest::Sync {
                    document: transcript.clone(),
                    revision,
                },
                &sink,
            )
            .await?;
        let snapshot = controller
            .presentation
            .lock()
            .unwrap()
            .snapshot(&transcript)?;
        let owners = snapshot
            .block
            .iter()
            .filter(|block| {
                block
                    .text
                    .rows()
                    .any(|row| row.contains("Goal cleared: Collect selected task work"))
            })
            .map(|block| block.metadata.transcript_exchange.as_deref())
            .collect::<Vec<_>>();
        let expected_owner = true.then_some(original.as_str());
        assert_eq!(
            owners,
            [expected_owner],
            "the synchronized transcript was missing the clear notice from its original exchange: {:?}",
            store.list_session_event(&session_id)?
        );
    }
    service
        .dispatch(Some(session_id.clone()), request, &sink)
        .await?;
    assert_eq!(
        serde_json::to_value(controller.task_controller.current()?)?,
        before,
        "{transport} {action} replay changed task authority"
    );
    let history = store.list_exchange(&session_id)?;
    assert_eq!(
        history.len(),
        1,
        "task control must not submit a replacement prompt"
    );
    assert_eq!(history[0].id, original);
    assert!(!*controller.cancellation.subscribe().borrow());
    service.shutdown(Duration::from_secs(2)).await?;
    drop(sink);
    reader.await??;

    Ok(())
}

#[tokio::test]
async fn task_creation_completes_at_dispatch_and_replay_preserves_replacement_goal() -> Result<()> {
    task_creation_completes_at_dispatch_and_replay_preserves_replacement_case(
        crate::task::TaskKind::Goal,
    )
    .await
}

async fn task_creation_completes_at_dispatch_and_replay_preserves_replacement_case(
    kind: crate::task::TaskKind,
) -> Result<()> {
    use crate::exchange::command::{
        Command, CommandId, CommandOutcome, CommandRequest, InputControl, NewGoal, NewPlan,
        TaskCommand, TaskCommandOutcome,
    };
    use crate::provider::mock_response::MockResponseCommand;
    {
        let root = tempfile::tempdir()?;
        crate::checks::configure_fixture(root.path());
        let service = service();
        service.open_session(1, initialize(&root, "mock")).await?;
        let registry = service.registry().await?;
        let session_id = registry.initial_session_id().to_owned();
        let controller = registry.resolve(&session_id).await?;
        let provider = controller.provider_handle();
        let script = provider.mock_response_control().unwrap();
        let (sink, mut output) = forge_protocol::outbound::channel();
        let reader = tokio::spawn(async move {
            while output.recv().await?.is_some() {}
            Ok::<(), anyhow::Error>(())
        });
        controller.attach_input(&sink).await?;
        let mut previous = None;
        let mut previous_plan: Option<String> = None;
        let mut first = None;
        for index in 1..=2 {
            let held = script
                .dispatch(
                    &session_id,
                    MockResponseCommand::Hold {
                        mode: None,
                        any_session: false,
                    },
                )
                .await?;
            let hold = held["id"].as_str().unwrap().to_owned();
            let request = CommandRequest {
                id: CommandId::new(format!("owned-task-{index}"))?,
                command: Command::Task(match kind {
                    crate::task::TaskKind::Goal => {
                        TaskCommand::StartGoal(NewGoal::new(format!("Goal {index}"))?)
                    }
                    crate::task::TaskKind::Plan => {
                        TaskCommand::StartPlan(NewPlan::new(format!("Plan {index}"))?)
                    }
                    crate::task::TaskKind::Implement => {
                        unreachable!("execution requires reviewed plan evidence")
                    }
                }),
                input_control: InputControl::AtExecution,
            };
            let completed = controller
                .exchange_owner
                .execute_identified(request.clone(), sink.clone())
                .await
                .with_context(|| {
                    format!(
                        "task creation kind={kind:?} index={index}; input={:?}; task={:?}",
                        controller.coordinator.submissions.snapshot(),
                        controller.task_controller.current()
                    )
                })?;
            let CommandOutcome::Task(TaskCommandOutcome::Started { task, input, .. }) =
                &completed.outcome
            else {
                anyhow::bail!("task startup did not confirm its initial input handoff")
            };
            script
                .dispatch(&session_id, MockResponseCommand::Wait { id: hold })
                .await?;
            let current = controller.task_controller.current()?.unwrap();
            assert_eq!(current.kind(), kind);
            if let Some(plan) = previous_plan.as_ref() {
                assert_eq!(
                    SqliteStore::read_only(&controller.data_root)?
                        .load_plan(plan)?
                        .unwrap()
                        .state,
                    crate::plan::PlanState::Cancelled
                );
            }
            if let crate::task::WorkflowSnapshot::Plan { plan } = &current.workflow {
                previous_plan = Some(plan.artifact.id.clone());
            }
            assert_eq!(&current.id, task.id());
            assert_eq!(current.entry.as_ref().unwrap().id, *input);
            if let Some(previous) = previous {
                assert_ne!(current.id, previous);
            }
            previous = Some(current.id.clone());
            assert!(
                !SqliteStore::read_only(&controller.data_root)?
                    .latest_exchange(&session_id)?
                    .unwrap()
                    .is_finished()
            );
            assert!(Arc::ptr_eq(&provider, &controller.provider_handle()));
            if first.is_none() {
                first = Some((request, completed));
            }
        }
        let before = controller.task_controller.current()?.unwrap();
        let (request, original) = first.unwrap();
        let replay = controller
            .exchange_owner
            .execute_identified(request, sink.clone())
            .await?;
        assert_eq!(original.sequence, replay.sequence);
        assert_eq!(
            controller.task_controller.current()?.unwrap().revision,
            before.revision
        );
        let store = SqliteStore::read_only(&controller.data_root)?;
        let exchanges = store.list_exchange(&session_id)?;
        assert_eq!(exchanges.len(), 2);
        assert!(matches!(
            exchanges[0].turn[0].state(),
            crate::turn::TurnState::Finished {
                outcome: forge_provider_api::turn::TurnOutcome::Interrupted,
            }
        ));
        {
            let replaced = store
                .list_session_event(&session_id)?
                .into_iter()
                .find(|event| {
                    matches!(
                        &event.detail,
                        crate::timeline::SessionEventKind::TaskFinished { outcome }
                            if outcome.summary == "Task replaced"
                    )
                })
                .context("replacing the running task should archive its outcome")?;
            assert_eq!(replaced.owner.exchange_id(), Some(exchanges[0].id.as_str()));
        }
        controller
            .exchange_owner
            .execute_command(Command::CancelExchange(Default::default()))
            .await?;
        service.shutdown(Duration::from_secs(2)).await?;
        drop(sink);
        reader.await??;
    }
    Ok(())
}

/// Reject `/goal continue` for a task that cannot continue without fencing the session.
///
/// Preparation refuses a paused goal. That refusal is a rejection of
/// the one command; reporting it as uncommitted storage closed every later command, Ctrl-C
/// included, for the session's lifetime.
#[tokio::test]
async fn goal_continue_on_paused_task_is_rejected_without_fencing_the_session() -> Result<()> {
    use crate::exchange::command::{
        CancelExchangeRequest, Command, CommandFailure, ExchangeContinuationSelection,
        ExecuteCommandError, TaskCommandFailure, WorkflowContinuationRequest,
        WorkflowContinuationTarget,
    };
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
    };
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?
        .dispatch(
            &session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps: vec![TestPromptStep::Message {
                        content: TestMessageContent::Response,
                        text: "Answered".into(),
                    }],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    service
        .dispatch(
            Some(session_id.clone()),
            Request {
                id: 2,
                method: "session.prompt.submit".into(),
                params: json!({"operation_id":"before-continue","text":"Answer once"}),
            },
            &sink,
        )
        .await?;
    let store = SqliteStore::open(&controller.data_root)?;
    let exchange = tokio::time::timeout(Duration::from_secs(2), async {
        loop {
            if let Some(exchange) = store.latest_exchange(&session_id)?
                && exchange.is_finished()
                && controller.coordinator.execution.available_permits() == 1
            {
                break Ok::<_, anyhow::Error>(exchange);
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the first prompt never settled")??;
    let installed = controller
        .task_controller
        .change(
            &mut SqliteStore::open(&controller.data_root)?,
            None,
            crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
                "A paused goal".into(),
                Default::default(),
                1,
            ))),
            1,
        )?
        .context("installed task is missing")?;
    let task = controller
        .task_controller
        .change(
            &mut SqliteStore::open(&controller.data_root)?,
            Some(&installed.revision),
            crate::task::TaskChange::Pause,
            2,
        )?
        .context("paused task is missing")?;
    assert_eq!(task.status(), crate::task::TaskStatus::Paused);
    let continued = controller
        .exchange_owner
        .execute_command(Command::ContinueWorkflow(WorkflowContinuationRequest {
            target: WorkflowContinuationTarget::Exchange(ExchangeContinuationSelection::capture(
                &exchange,
                Some(&task),
            )?),
            message: None,
        }))
        .await;
    assert!(
        matches!(
            continued,
            Err(ExecuteCommandError::Failed(CommandFailure::Task(
                TaskCommandFailure::Changed
            )))
        ),
        "{continued:?}"
    );
    let cancelled = controller
        .exchange_owner
        .execute_command(Command::CancelExchange(CancelExchangeRequest::default()))
        .await;
    assert!(cancelled.is_ok(), "{cancelled:?}");
    controller.finish_exchange_owner().await?;
    reader.abort();
    let result = reader.await;
    assert!(result.is_ok() || result.is_err_and(|error| error.is_cancelled()));
    Ok(())
}

/// A durable pause releases the command FIFO and replay never schedules goal work.
#[tokio::test]
async fn task_pause_completes_at_local_commit_and_replay_preserves_fifo() -> Result<()> {
    use crate::exchange::command::{
        Command, CommandId, CommandOutcome, CommandRequest, InputCommand, InputControl, InputId,
        InputSubmission, TaskCommand, TaskCommandOutcome, TaskSelection,
    };
    let root = tempfile::tempdir()?;
    let broker = HarnessBroker::initialize(initialize(&root, "mock"))?;
    let controller = SessionController::new(broker).await?;
    let task = controller
        .task_controller
        .change(
            &mut SqliteStore::open(&controller.data_root)?,
            None,
            crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
                "Retain the selected task".into(),
                Default::default(),
                1,
            ))),
            1,
        )?
        .context("installed task is missing")?;
    let request = CommandRequest {
        id: CommandId::new("owned-task-pause")?,
        command: Command::Task(TaskCommand::Pause(TaskSelection::capture(&task))),
        input_control: InputControl::AtExecution,
    };
    let (sink, _output) = forge_protocol::outbound::channel();
    let mut original = Box::pin(
        controller
            .exchange_owner
            .execute_identified(request.clone(), sink.clone()),
    );
    assert!(futures_util::poll!(original.as_mut()).is_pending());
    drop(original);
    let replay = controller
        .exchange_owner
        .execute_identified(request.clone(), sink.clone());
    let following =
        controller
            .exchange_owner
            .execute_command(Command::Input(InputCommand::Submit(InputSubmission {
                target: crate::exchange::command::InputSubmissionTarget::Conversation,
                id: InputId::new("after-task-pause")?,
                text: "Accept after the local pause commits".into(),
                attachments: Vec::new(),
                authored: None,
                config: None,
                intent: crate::input::InputIntent::Queue,
                turn: None,
            })));
    let (paused, accepted) = async { tokio::join!(replay, following) }.await;
    assert!(matches!(
        paused?.outcome,
        CommandOutcome::Task(TaskCommandOutcome::Paused { .. })
    ));
    assert!(matches!(accepted?.outcome, CommandOutcome::Input { .. }));
    assert_eq!(
        controller.task_controller.current()?.unwrap().status(),
        crate::task::TaskStatus::Paused
    );
    assert!(controller.coordinator.submissions.snapshot()?.suspended);
    let receipt = controller
        .exchange_owner
        .command_status(request.id)
        .await?
        .context("pause receipt missing")?;
    assert!(matches!(
        receipt.state,
        crate::exchange::journal::CommandState::Finished { .. }
    ));
    controller.finish_exchange_owner().await?;
    Ok(())
}

/// A turn that delivers a task's input keeps the task's change baseline.
///
/// Check selection compares the workspace with the first checkpoint of the task's change owner.
/// The exchange that resumes a goal starts while the task's input is still pending delivery; when
/// that exchange became its own change owner, it replaced the task's baseline with its own
/// starting checkpoint, so files an earlier, cancelled turn of the same goal had created no
/// longer counted as task changes and automatic checks reported "No matching task changes".
#[tokio::test]
async fn a_resumed_goal_turn_keeps_the_task_change_owner() -> Result<()> {
    // Checkpoints, and with them check change owners, exist only in a Git workspace.
    let root = crate::broker::test::git_repository();
    crate::checks::configure_fixture(root.path());
    let data = tempfile::tempdir()?;
    let mut request = initialize(&root, "mock");
    request.data_root = data.path().to_string_lossy().into_owned();
    let service = service();
    service.open_session(1, request).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    let mut store = SqliteStore::open(&controller.data_root)?;
    controller.task_controller.change(
        &mut store,
        None,
        crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
            "Keep the task change baseline".into(),
            Default::default(),
            1,
        ))),
        1,
    )?;
    let task = controller.task_controller.current()?.unwrap();
    controller.task_controller.change(
        &mut store,
        Some(&task.revision),
        crate::task::TaskChange::Pause,
        1,
    )?;
    let (sink, _output) = forge_protocol::outbound::channel();
    controller.attach_input(&sink).await?;
    service
        .dispatch(
            Some(session_id.clone()),
            goal_command_request("transition", "resume", 10),
            &sink,
        )
        .await?;
    let owner = tokio::time::timeout(Duration::from_secs(4), async {
        loop {
            if let Some(owner) = store
                .latest_exchange(&session_id)?
                .and_then(|exchange| exchange.check_owner)
            {
                return Ok::<_, anyhow::Error>(owner);
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the resumed goal turn never captured its starting checkpoint")??;
    assert_eq!(owner, task.id.as_str());
    service.shutdown(Duration::from_secs(2)).await?;
    Ok(())
}

/// A prompt that runs while its session's task is paused shows that turn in the status, not the
/// pause: the status row carries the turn's clock and interrupt key while it runs.
#[tokio::test]
async fn a_turn_that_runs_while_its_task_is_paused_reads_as_working() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use crate::session::state_machine::SessionPhase;
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    let mut writer = SqliteStore::open(&controller.data_root)?;
    controller.task_controller.change(
        &mut writer,
        None,
        crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
            "Keep the paused goal".into(),
            Default::default(),
            1,
        ))),
        1,
    )?;
    let task = controller.task_controller.current()?.unwrap();
    controller.task_controller.change(
        &mut writer,
        Some(&task.revision),
        crate::task::TaskChange::Pause,
        1,
    )?;
    drop(writer);
    let script = controller
        .provider_handle()
        .mock_response_control()
        .unwrap();
    let held = script
        .dispatch(
            &session_id,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let hold_id = held["id"].as_str().unwrap().to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    service
        .dispatch(
            Some(session_id.clone()),
            Request {
                id: 10,
                method: "session.prompt.submit".into(),
                params: json!({"operation_id":"while-paused","text":"Answer the lost question."}),
            },
            &sink,
        )
        .await?;
    script
        .dispatch(
            &session_id,
            MockResponseCommand::Wait {
                id: hold_id.clone(),
            },
        )
        .await?;

    let snapshot = controller.broker.lock().await.snapshot()?;
    assert_eq!(
        controller
            .task_controller
            .current()?
            .map(|task| task.status()),
        Some(crate::task::TaskStatus::Paused)
    );
    let status = snapshot
        .timeline
        .iter()
        .find_map(|entry| match entry {
            crate::timeline::TimelineEntry::Status { status, .. } => Some(status.clone()),
            _ => None,
        })
        .context("the running turn has no status entry")?;
    assert!(
        matches!(status, SessionPhase::Working { .. }),
        "a running turn of a paused task read {status:?}"
    );
    script
        .dispatch(&session_id, MockResponseCommand::Release { id: hold_id })
        .await?;
    service.shutdown(Duration::from_secs(2)).await?;
    drop(sink);
    reader.abort();
    let _ = reader.await;
    Ok(())
}

/// Own a goal session on a scripted provider whose first prompt never leaves the host.
///
/// The first prompt waits before dispatch until its turn is stopped, as a prompt does while the
/// provider is still opening its conversation. Every later prompt is accepted and then held until
/// it is interrupted.
struct StoppedGoalFixture {
    provider: Arc<crate::provider::Provider>,
    controller: Arc<SessionController>,
    /// Keeps the session output channel open for the owner.
    _sink: forge_protocol::outbound::MessageSender,
    reader: tokio::task::JoinHandle<Result<()>>,
    /// Signals each prompt that waits before dispatch.
    unsent: tokio::sync::mpsc::UnboundedReceiver<()>,
    /// Signals each prompt the provider accepted and now holds.
    accepted: tokio::sync::mpsc::UnboundedReceiver<()>,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    _root: tempfile::TempDir,
}

impl StoppedGoalFixture {
    /// Start the session with one paused goal and no provider work.
    async fn start() -> Result<Self> {
        use std::sync::atomic::{AtomicUsize, Ordering};
        let root = tempfile::tempdir()?;
        crate::checks::configure_fixture(root.path());
        let (accepted_sender, accepted) = tokio::sync::mpsc::unbounded_channel();
        let (unsent_sender, unsent) = tokio::sync::mpsc::unbounded_channel();
        let descriptor = forge_providers::registry::descriptor(
            &forge_providers::registry::nonselectable_id().unwrap(),
        )
        .unwrap();
        let native = crate::provider::test_support::EventFixtureProvider::new(
            descriptor,
            move |request, _sink, start, mut cancelled| {
                let accepted = accepted_sender.clone();
                async move {
                    start.observed(1).await?;
                    let _ = accepted.send(());
                    while !*cancelled.borrow() {
                        cancelled
                            .changed()
                            .await
                            .map_err(|_| crate::provider::ProviderError::Cancelled)?;
                    }
                    forge_provider_api::TurnResult::new(
                        forge_provider_api::turn::TurnOutcome::Interrupted,
                        2,
                        None,
                        vec![forge_provider_api::CoveredInput::new(
                            request.submission_id.clone(),
                            request.attempt_id.clone(),
                        )],
                        Vec::new(),
                        None,
                    )
                    .map_err(|_| {
                        crate::provider::ProviderError::Observation(
                            forge_provider_api::ObservationFailure::Protocol,
                        )
                    })
                }
            },
        );
        let prompts = Arc::new(AtomicUsize::new(0));
        native.with_pre_dispatch(move |_| {
            let first = prompts.fetch_add(1, Ordering::AcqRel) == 0;
            let unsent = unsent_sender.clone();
            async move {
                if first {
                    let _ = unsent.send(());
                    // Only the Stop ends this hold, so the prompt is never dispatched.
                    std::future::pending::<()>().await;
                }
                Ok(())
            }
        });
        native.with_models(vec![serde_json::from_value(json!({
            "id":"fixture-model", "reasoning":["low","medium","high"],
            "context_window":[], "vision":false, "is_default":true,
        }))?]);
        let mut broker = HarnessBroker::initialize(initialize(&root, "mock"))?;
        let provider = crate::provider::test_support::host_fixture_provider(
            &broker.data_root,
            broker.permission_coordinator(),
            broker.trace.clone(),
            native,
        );
        broker.set_provider_for_test(provider.clone());
        let controller = SessionController::new(broker).await?;
        controller
            .trace
            .configure_default(crate::trace::LogLevel::Trace)?;
        let mut store = SqliteStore::open(&controller.data_root)?;
        controller.task_controller.change(
            &mut store,
            None,
            crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
                "Resume the stopped goal".into(),
                Default::default(),
                1,
            ))),
            1,
        )?;
        let task = controller.task_controller.current()?.unwrap();
        controller.task_controller.change(
            &mut store,
            Some(&task.revision),
            crate::task::TaskChange::Pause,
            1,
        )?;
        drop(store);
        let (sink, mut output) = forge_protocol::outbound::channel();
        let reader = tokio::spawn(async move {
            while output.recv().await?.is_some() {}
            Ok::<(), anyhow::Error>(())
        });
        controller.start_provider(&sink).await;
        controller.attach_input(&sink).await?;
        Ok(Self {
            provider,
            controller,
            _sink: sink,
            reader,
            unsent,
            accepted,
            _root: root,
        })
    }

    /// Send `/goal resume` and return the task that reports its command result.
    fn resume(&self) -> Result<tokio::task::JoinHandle<ResumeResult>> {
        use crate::exchange::command::{Command, TaskCommand, TaskResumeRequest};
        let task = self
            .controller
            .task_controller
            .current()?
            .context("the goal disappeared")?;
        let request = TaskResumeRequest::capture(&task, &Default::default())?;
        let controller = self.controller.clone();
        Ok(tokio::spawn(async move {
            controller
                .exchange_owner
                .execute_command(Command::Task(TaskCommand::Resume(request)))
                .await
        }))
    }

    /// Press Stop and wait until the goal is paused and the owner holds no execution.
    async fn stop(&self) -> Result<()> {
        use crate::exchange::command::{CancelExchangeRequest, CancelledInputPolicy, Command};
        self.controller
            .exchange_owner
            .execute_command(Command::CancelExchange(CancelExchangeRequest {
                input: CancelledInputPolicy::RestoreIfUnconsumed,
                foreground: Default::default(),
                steering: Vec::new(),
            }))
            .await
            .context("Stop failed")?;
        loop {
            if self.status()? == Some(crate::task::TaskStatus::Paused)
                && self.controller.coordinator.execution.available_permits() == 1
            {
                return Ok(());
            }
            tokio::task::yield_now().await;
        }
    }

    /// Get the committed status of the goal.
    fn status(&self) -> Result<Option<crate::task::TaskStatus>> {
        Ok(self
            .controller
            .task_controller
            .current()?
            .map(|task| task.status()))
    }

    /// Stop the owner and the provider, preserving the result of the scenario.
    async fn finish(self, scenario: Result<()>) -> Result<()> {
        self.controller
            .input_stopping
            .store(true, std::sync::atomic::Ordering::Release);
        self.controller.coordinator.submissions.changed.notify_one();
        let failed = scenario.is_err();
        let teardown = async {
            self.controller.finish_exchange_owner().await?;
            self.provider.shutdown().await?;
            self.controller.finish_session_events().await
        };
        // A failed scenario can leave an owner that never stops, so its teardown is bounded.
        let teardown = if failed {
            tokio::time::timeout(Duration::from_secs(4), teardown)
                .await
                .unwrap_or_else(|_| Err(anyhow::anyhow!("the failed owner never stopped")))
        } else {
            teardown.await
        };
        self.reader.abort();
        scenario?;
        teardown
    }
}

/// Name the result of one owner command as its caller receives it.
type ResumeResult = std::result::Result<
    crate::exchange::command::CommandResult,
    crate::exchange::command::ExecuteCommandError,
>;

/// A goal whose first resumed turn was stopped before dispatch resumes again after a later Stop.
///
/// The stopped attempt left the entry of the goal pending and its receipt retired. The next resume
/// reused that entry, the provider accepted it, and the acknowledgement was dropped because the
/// revived receipt still carried the task authority of the stopped attempt. The entry therefore
/// stayed pending beside an accepted receipt: after one more Stop, `/goal resume` reused the entry
/// again, delivery completed it as already accepted without running a turn, and the command
/// failed with "initial task input could not be prepared for dispatch" while the goal read as
/// working.
#[tokio::test(start_paused = true)]
async fn goal_resumes_after_a_stop_that_followed_an_unsent_attempt() -> Result<()> {
    use crate::exchange::command::{
        CommandFailure, CommandOutcome, ExecuteCommandError, TaskCommandOutcome,
        TaskSynchronizationFailure,
    };
    let mut fixture = StoppedGoalFixture::start().await?;
    let scenario = async {
        let mut unsent = fixture.resume()?;
        tokio::select! {
            biased;
            held = fixture.unsent.recv() => {
                held.context("the first resume never reached the provider")?;
            }
            result = &mut unsent => {
                anyhow::bail!("the first resume settled before dispatch was held: {:?}",
                    result?.map(|result| result.outcome));
            }
        }
        fixture.stop().await?;
        anyhow::ensure!(
            matches!(
                unsent.await?,
                Err(ExecuteCommandError::Failed(
                    CommandFailure::TaskSynchronization {
                        failure: TaskSynchronizationFailure::Stopped,
                        ..
                    }
                ))
            ),
            "Stop did not retire the pending input of the first resume"
        );
        let running = fixture.resume()?.await??;
        fixture
            .accepted
            .recv()
            .await
            .context("the second resume never ran a turn")?;
        anyhow::ensure!(
            matches!(
                running.outcome,
                CommandOutcome::Task(TaskCommandOutcome::Started { .. })
            ),
            "the second resume reported {:?}",
            running.outcome
        );
        anyhow::ensure!(
            fixture
                .controller
                .coordinator
                .submissions
                .snapshot()?
                .suspended,
            "resuming the goal released the composer queue the Stop paused"
        );
        fixture.stop().await?;
        let resumed = fixture.resume()?.await?;
        anyhow::ensure!(
            matches!(
                &resumed,
                Ok(result) if matches!(
                    result.outcome,
                    CommandOutcome::Task(TaskCommandOutcome::Started { .. })
                )
            ),
            "the resume after the second Stop reported {:?} with the goal {:?}",
            resumed.map(|result| result.outcome),
            fixture.status()?
        );
        fixture
            .accepted
            .recv()
            .await
            .context("the resume after the second Stop never ran a turn")?;
        fixture.stop().await
    }
    .await;
    fixture.finish(scenario).await
}

/// A resume whose input cannot be scheduled leaves the goal paused and resumable.
///
/// The resume commits the task as active before it schedules the input that runs the task. When
/// scheduling failed, the goal stayed active with no turn: the winbar read `goal · work`, the
/// status row read `Working` with no clock, a second `/goal resume` was refused because the task
/// was not paused, and only `/goal clear` recovered the session. Another owner holds execution
/// here for longer than the command waits for it, which is one way scheduling fails.
#[tokio::test(start_paused = true)]
async fn resume_that_cannot_schedule_its_input_leaves_the_goal_paused() -> Result<()> {
    use crate::exchange::command::{
        Command, CommandFailure, CommandOutcome, ExecuteCommandError, TaskCommand,
        TaskCommandOutcome, TaskResumeRequest, TaskSynchronizationFailure,
    };
    use crate::provider::mock_response::MockResponseCommand;
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    let mut store = SqliteStore::open(&controller.data_root)?;
    controller.task_controller.change(
        &mut store,
        None,
        crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
            "Resume the paused goal".into(),
            Default::default(),
            1,
        ))),
        1,
    )?;
    let task = controller.task_controller.current()?.unwrap();
    controller.task_controller.change(
        &mut store,
        Some(&task.revision),
        crate::task::TaskChange::Pause,
        1,
    )?;
    drop(store);
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    let resume = || -> Result<Command> {
        let task = controller
            .task_controller
            .current()?
            .context("the goal disappeared")?;
        Ok(Command::Task(TaskCommand::Resume(
            TaskResumeRequest::capture(&task, &Default::default())?,
        )))
    };
    let held = controller
        .coordinator
        .execution
        .clone()
        .acquire_owned()
        .await
        .map_err(|_| anyhow::anyhow!("execution admission closed"))?;
    let failed = controller.exchange_owner.execute_command(resume()?).await;
    assert!(
        matches!(
            failed,
            Err(ExecuteCommandError::Failed(
                CommandFailure::TaskSynchronization {
                    failure: TaskSynchronizationFailure::InputPreparationUnavailable,
                    ..
                }
            ))
        ),
        "the resume reported {:?}",
        failed.map(|result| result.outcome)
    );
    assert_eq!(
        controller
            .task_controller
            .current()?
            .map(|task| task.status()),
        Some(crate::task::TaskStatus::Paused),
        "the failed resume left the goal active with nothing running"
    );
    drop(held);
    let script = controller
        .provider_handle()
        .mock_response_control()
        .unwrap();
    script
        .dispatch(
            &session_id,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let resumed = controller.exchange_owner.execute_command(resume()?).await?;
    assert!(
        matches!(
            resumed.outcome,
            CommandOutcome::Task(TaskCommandOutcome::Started { .. })
        ),
        "the resume after the failure reported {:?}",
        resumed.outcome
    );
    service.shutdown(Duration::from_secs(2)).await?;
    drop(sink);
    reader.abort();
    let _ = reader.await;
    Ok(())
}
