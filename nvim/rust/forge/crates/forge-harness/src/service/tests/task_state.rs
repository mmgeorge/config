use super::bootstrap::{initialize, service};
use crate::plan::WorkspaceDesign;
use crate::storage::SqliteStore;
use anyhow::{Context, Result};

use std::time::Duration;

/// Approval is acknowledged while the planning exchange still owns the next outcome.
#[test]
fn plan_acceptance_is_recorded_before_planning_exchange_close() -> Result<()> {
    run_plan_acceptance(false)
}

/// Stop after approval prevents the accepted plan from starting early.
#[test]
fn stop_after_plan_acceptance_does_not_start_execution() -> Result<()> {
    run_plan_acceptance(true)
}

/// Match the host worker stack for foreground settlement while retaining a pausable clock.
fn run_plan_acceptance(cancel: bool) -> Result<()> {
    std::thread::Builder::new()
        .stack_size(8 * 1024 * 1024)
        .spawn(move || {
            tokio::runtime::Builder::new_current_thread()
                .enable_all()
                .build()?
                .block_on(plan_acceptance_case(cancel))
        })?
        .join()
        .unwrap_or_else(|panic| std::panic::resume_unwind(panic))
}

/// Cross the scan interval during the pending handoff unless Stop cancels it.
async fn plan_acceptance_case(cancel: bool) -> Result<()> {
    #[derive(serde::Serialize)]
    struct CompletePlan {}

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
    let (sink, output) = forge_protocol::outbound::channel();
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
    let status_document = published.into_open()?.status.document;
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
    let planning = crate::task::TaskSnapshot::plan(plan.clone(), 1);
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
    let reader = super::bootstrap::drain_output(output);
    controller.attach_input(&sink).await?;
    service
        .dispatch(
            Some(session_id.clone()),
            forge_protocol::RpcRequest::into_request(
                crate::protocol::input::SubmitPrompt::identified(
                    "planning-response-input",
                    "Explain the proposed implementation.",
                )?,
                2,
            )?,
            &sink,
        )
        .await?;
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
    let duplicate_command = command.clone();
    let accepted_owner = controller.clone();
    let accepted_sink = sink.clone();
    let terminal_id = "plan_acceptance:accept-while-planning";
    let acceptance = tokio::spawn(async move {
        accepted_owner
            .exchange_owner
            .execute_identified(command, accepted_sink)
            .await?;
        Ok::<(), anyhow::Error>(())
    });
    tokio::time::timeout(Duration::from_secs(2), async {
        loop {
            if matches!(
                store.terminal_disposition(&session_id, terminal_id)?,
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
    tokio::time::timeout(Duration::from_secs(2), acceptance)
        .await
        .context("approval acknowledgement waited for exchange close")???;
    if cancel {
        tokio::time::timeout(
            Duration::from_secs(2),
            controller
                .exchange_owner
                .execute_command(Command::CancelExchange(Default::default())),
        )
        .await??;
        assert_eq!(
            controller.task_controller.current()?.unwrap().kind(),
            crate::task::TaskKind::Plan
        );
        assert!(matches!(
            store.terminal_disposition(&session_id, terminal_id)?,
            Some(crate::storage::TerminalDisposition::Rejected { .. })
        ));
        // Stop acknowledges before native collection releases the provider for shutdown.
        let permit = tokio::time::timeout(
            Duration::from_secs(2),
            controller.coordinator.execution.acquire(),
        )
        .await
        .context("the interrupted planning turn did not release execution")??;
        drop(permit);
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
                            TestPromptStep::tool("plan_complete", CompletePlan {})?,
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
        let mut duplicate_command = duplicate_command;
        let mut repeated_command = duplicate_command.clone();
        repeated_command.id = CommandId::new("repeat-committed-revision")?;
        duplicate_command.id = CommandId::new("same-approved-revision")?;
        let duplicate_owner = controller.clone();
        let duplicate_sink = sink.clone();
        let duplicate = tokio::spawn(async move {
            duplicate_owner
                .exchange_owner
                .execute_identified(duplicate_command, duplicate_sink)
                .await
        });
        tokio::time::timeout(Duration::from_secs(3), duplicate).await???;
        script
            .dispatch(
                &session_id,
                MockResponseCommand::Release {
                    id: "planning-response".into(),
                },
            )
            .await?;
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
        let before = controller.task_controller.current()?.unwrap();
        let crate::task::WorkflowSnapshot::Implement { execution } = &before.workflow else {
            anyhow::bail!("expected implementation");
        };
        std::fs::write(
            files
                .report_directory(&session_id, &execution.record.id)
                .join("implementation.md"),
            "Added the owner",
        )?;
        let Command::Task(TaskCommand::ExecutePlan(original)) = &repeated_command.command else {
            unreachable!()
        };
        let accepted = store.load_plan(&plan.id)?.unwrap();
        let repeated_selection =
            PlanExecutionSelection::capture(&accepted, Some(&before), original.request().clone())?;
        let mut changed_settings = original.request().clone();
        changed_settings.approval_mode = Some(crate::session::ApprovalMode::Deny);
        let mut changed_review = original.request().clone();
        changed_review.comment = Some("Different review".into());
        for request in [changed_settings, changed_review] {
            let different = PlanExecutionSelection::capture(&accepted, Some(&before), request)?;
            assert!(
                store
                    .committed_plan_acceptance(&session_id, &different)?
                    .is_none()
            );
        }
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
            store.terminal_disposition(&session_id, terminal_id)?,
            Some(crate::storage::TerminalDisposition::Committed { .. })
        ));
        std::fs::create_dir_all(root.path().join("src"))?;
        std::fs::write(
            root.path().join("src/owner.rs"),
            "/// Own state.\npub struct Owner;\n",
        )?;
        {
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
            {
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
                    requested_progress = Some(progress.clone());
                    tokio::time::pause();
                    tokio::time::advance(Duration::from_secs(6)).await;
                    tokio::time::resume();
                } else {
                    // Reaching native collection proves the owner processed the turn after
                    // the interval elapsed. No periodic scan may rewrite pending evidence.
                    assert_eq!(requested_progress, Some(progress.clone()));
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
        use crate::plan::implementation_report::ReportStore;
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
            reopened.dispatch(PresentationRequest::Node {
                request: crate::buffer::NodeRequest {
                    document: document.clone(),
                    view,
                    sequence: 1,
                    node: node.id.0.clone(),
                    generation: node.generation,
                    action: crate::buffer::NodeAction::SetExpansion { expanded: true },
                    rows: 64,
                    width,
                },
            })?;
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
