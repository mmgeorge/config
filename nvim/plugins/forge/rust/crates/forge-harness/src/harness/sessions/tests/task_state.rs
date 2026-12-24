use super::super::GoalFixture;
use super::bootstrap::{initialize, service};
use super::input::InputSession;
use crate::error::{Context, Result};
use crate::history::HistoryStore;
use crate::session::planning::WorkspaceDesign;

use std::time::Duration;

/// Approval is acknowledged while the planning exchange still owns the next outcome.
#[tokio::test]
async fn plan_acceptance_is_recorded_before_planning_exchange_close() -> Result<()> {
    plan_acceptance_case(false).await
}

/// Stop after approval prevents the accepted plan from starting early.
#[tokio::test]
async fn stop_after_plan_acceptance_does_not_start_implementation() -> Result<()> {
    plan_acceptance_case(true).await
}

/// Cross the scan interval during the pending handoff unless Stop cancels it.
async fn plan_acceptance_case(cancel: bool) -> Result<()> {
    #[derive(serde::Serialize)]
    struct CompletePlan {}

    use crate::session::command::{
        Command, CommandId, CommandRequest, PlanExecutionSelection, TaskCommand,
    };
    use crate::session::timeline::ViewRequest;
    use crate::session::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };
    let root = tempfile::tempdir()?;
    crate::session::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let handle = registry.resolve(&session_id).await?;
    // The editor draws what the timeline publishes, so the final notice is read from an open
    // transcript rather than from a fresh snapshot of durable state.
    let transcript = forge_buffer::identity::DocumentId("transcript:plan-acceptance".into());
    let (sink, output) = forge_protocol::outbound::channel();
    let published = service
        .document(
            Some(session_id.clone()),
            ViewRequest::Open {
                document: transcript.clone(),
                view: forge_buffer::identity::ViewId("view:plan-acceptance".into()),
                width: forge_buffer::width::WidthProfile::default(),
            },
            &sink,
        )
        .await?;
    let status_document = published.into_open()?.status.document;
    let files = crate::session::planning::PlanFileStore::new(&handle.services.observer.data_root, root.path())?;
    let mut document =
        crate::session::planning::test_fixture("acceptance-fixture", "Preserve plan state");
    let mut design = crate::session::planning::DeclarationDesign::open(root.path())?;
    design.document.objective = "Preserve plan state".into();
    design.document.background = "A native turn is still responding.".into();
    design.document.design = "Wait for the planning turn to finish before implementation.".into();
    design.proposed_source.insert(
        "src/season.rs".into(),
        "/// Represent the active season.\npub struct Season;\n".into(),
    );
    design.parsed =
        crate::session::planning::DeclarationDesign::scratch(design.proposed_source.clone())?
            .parsed;
    document.design = Some(design);
    let mut plan = files
        .prepare_entry(
            &session_id,
            "Preserve plan state".into(),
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
    plan.state = crate::session::planning::PlanState::AwaitingReview;
    let mut store = HistoryStore::open(&handle.services.observer.data_root)?;
    store.save_plan(&plan)?;
    handle.services.tasks.start_test_task(
        &mut store,
        crate::session::tasks::Task::plan(plan.clone(), 1)?,
        1,
    )?;
    let provider = handle.provider_handle();
    let script = provider
        .mock_response_control()
        .context("mock controls missing")?;
    script
        .apply_command(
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
    handle.attach_input(&sink).await?;
    service
        .handle_request(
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
        script.apply_command(
            &session_id,
            MockResponseCommand::Wait {
                id: "planning-response".into(),
            },
        ),
    )
    .await??;
    let current = handle.services.tasks.current()?;
    let selection = PlanExecutionSelection::capture(
        &plan,
        current.as_ref(),
        crate::session::tasks::command::ExecuteSelection {
            approval_mode: Some(crate::session::ApprovalMode::Allow),
            plan_compact: Some(false),
            ..Default::default()
        },
    )?;
    let command = CommandRequest {
        id: CommandId::new("accept-while-planning")?,
        command: Command::Task(TaskCommand::ExecutePlan(selection)),
    };
    let duplicate_command = command.clone();
    let accepting_session = handle.clone();
    let accepted_sink = sink.clone();
    let terminal_id = "plan_acceptance:accept-while-planning";
    let acceptance = tokio::spawn(async move {
        accepting_session
            .sender
            .execute_identified(command, accepted_sink)
            .await?;
        Ok::<(), crate::error::HarnessError>(())
    });
    tokio::time::timeout(Duration::from_secs(2), async {
        loop {
            if matches!(
                store.terminal_disposition(&session_id, terminal_id)?,
                Some(crate::history::TerminalDisposition::Pending)
            ) {
                break Ok::<(), crate::error::HarnessError>(());
            }
            if acceptance.is_finished() {
                let decision = handle
                    .sender
                    .command_status(CommandId::new(
                        terminal_id.strip_prefix("plan_acceptance:").unwrap(),
                    )?)
                    .await?;
                crate::error::bail!("acceptance finished before the planning turn: {decision:?}");
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("approval did not reach its pending boundary")??;
    assert_eq!(
        handle.services.tasks.current()?.unwrap().kind(),
        crate::session::tasks::TaskKind::Plan
    );
    tokio::time::timeout(Duration::from_secs(2), acceptance)
        .await
        .context("approval acknowledgement waited for exchange close")???;
    if cancel {
        tokio::time::timeout(
            Duration::from_secs(2),
            handle
                .sender
                .execute_command(Command::CancelExchange(Default::default())),
        )
        .await??;
        assert_eq!(
            handle.services.tasks.current()?.unwrap().kind(),
            crate::session::tasks::TaskKind::Plan
        );
        assert!(matches!(
            store.terminal_disposition(&session_id, terminal_id)?,
            Some(crate::history::TerminalDisposition::Rejected { .. })
        ));
        // Stop acknowledges before native collection releases the provider for shutdown.
        let permit = tokio::time::timeout(Duration::from_secs(2), handle.services.provider_slot.acquire())
            .await
            .context("the interrupted planning turn did not release the provider slot")??;
        drop(permit);
    } else {
        script
            .apply_command(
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
        let retrying_session = handle.clone();
        let duplicate_sink = sink.clone();
        let duplicate = tokio::spawn(async move {
            retrying_session
                .sender
                .execute_identified(duplicate_command, duplicate_sink)
                .await
        });
        tokio::time::timeout(Duration::from_secs(3), duplicate).await???;
        script
            .apply_command(
                &session_id,
                MockResponseCommand::Release {
                    id: "planning-response".into(),
                },
            )
            .await?;
        tokio::time::timeout(
            Duration::from_secs(2),
            script.apply_command(
                &session_id,
                MockResponseCommand::Wait {
                    id: "implement-ready".into(),
                },
            ),
        )
        .await??;
        let before = handle.services.tasks.current()?.unwrap();
        let crate::session::tasks::WorkflowSnapshot::Implement { execution } = &before.workflow
        else {
            crate::error::bail!("expected implementation");
        };
        std::fs::write(
            files
                .report_directory(&session_id, &execution.record.id)
                .join("implementation.md"),
            "Added the season type",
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
        handle
            .sender
            .execute_identified(repeated_command, sink.clone())
            .await?;
        assert_eq!(
            handle.services.tasks.current()?.unwrap().revision,
            before.revision
        );

        let history = store.list_exchange(&session_id)?;
        assert_eq!(
            history
                .iter()
                .find(|exchange| exchange.ordinal == 1)
                .unwrap()
                .state(),
            crate::session::ExchangeState::Complete
        );
        assert!(matches!(
            store.terminal_disposition(&session_id, terminal_id)?,
            Some(crate::history::TerminalDisposition::Committed { .. })
        ));
        std::fs::create_dir_all(root.path().join("src"))?;
        std::fs::write(
            root.path().join("src/season.rs"),
            "/// Represent the active season.\npub struct Season;\n",
        )?;
        {
            // Outside Verify a scan reports empty progress, so progress an earlier Verify scan
            // left behind is what the next scan changes.
            let task = handle.services.tasks.current()?.unwrap();
            let crate::session::tasks::WorkflowSnapshot::Implement { execution } = &task.workflow
            else {
                crate::error::bail!("the Implement turn has no execution");
            };
            let mut stale = execution.record.clone();
            stale
                .progress
                .warning
                .push("Progress from an earlier Verify scan".into());
            handle.services.tasks.apply(
                &mut HistoryStore::open(&handle.services.observer.data_root)?,
                &task.permit(),
                crate::session::tasks::TaskEvent::ExecutionUpdated(Box::new(stale)),
                1,
            )?;
        }
        script
            .apply_command(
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
                script.apply_command(
                    &session_id,
                    MockResponseCommand::Wait { id: barrier.into() },
                ),
            )
            .await??;
            {
                let task = handle.services.tasks.current()?.unwrap();
                let crate::session::tasks::WorkflowSnapshot::Implement { execution } =
                    &task.workflow
                else {
                    crate::error::bail!("phase request lost its execution");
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
                    // Reaching native collection proves the session processed the turn after
                    // the interval elapsed. No periodic scan may rewrite pending evidence.
                    assert_eq!(requested_progress, Some(progress.clone()));
                }
            }
            assert_eq!(
                handle.services.tasks.current()?.unwrap().phase(),
                crate::session::tasks::TaskPhase::Implement
            );
            assert_eq!(handle.services.provider_slot.available_permits(), 0);
            script
                .apply_command(
                    &session_id,
                    MockResponseCommand::Release { id: barrier.into() },
                )
                .await?;
        }
        tokio::time::timeout(Duration::from_secs(3), async {
            loop {
                if handle.services.tasks.current()?.is_none()
                    && handle.services.provider_slot.available_permits() == 1
                {
                    break Ok::<(), crate::error::HarnessError>(());
                }
                tokio::task::yield_now().await;
            }
        })
        .await
        .context("phase request did not finish through native collection and checking")??;
        // Settlement must publish the final notice and close the status split.
        // The bound only stops a hung test.
        let published_rows =
            |document: &forge_buffer::identity::DocumentId| -> Result<Vec<String>> {
                Ok(handle
                    .services.observer.timeline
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
                    break Ok::<_, crate::error::HarnessError>(rows);
                }
                tokio::task::yield_now().await;
            }
        })
        .await;
        let rows = match completed {
            Ok(rows) => rows?,
            Err(_) => crate::error::bail!(
                "implementation settlement published no final notice; transcript: {:#?}; status: {:#?}",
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
            .find(|execution| {
                execution.state == crate::session::planning::PlanExecutionState::Complete
            })
            .context("the completed task has no saved execution")?;
        let reference = execution
            .implementation_report
            .as_ref()
            .context("the completed execution has no saved report reference")?;
        use crate::session::planning::implementation_report::ReportStore;
        let report = crate::session::planning::implementation_report::ImplementationReport::load(
            &store.objects,
            reference,
        )
        .context("the saved implementation report cannot be reopened")?;
        assert_eq!(report.accepted_revision, execution.revision);
        assert_eq!(report.file.len(), reference.files);
        let summary = reference.summary();
        assert!(
            rows.iter().any(|row| row.contains(summary)),
            "the completed task published no implementation report row: {rows:#?}"
        );
        {
            let mut reopened =
                crate::session::timeline::SessionTimeline::new(session_id.clone());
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
                .find(|block| block.text.rows().any(|row| row.contains(summary)))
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
            let mut request = forge_transcript::nodes::NodeRequest {
                document: document.clone(),
                view,
                sequence: 1,
                node: node.id.0.clone(),
                generation: node.generation,
                action: forge_transcript::nodes::NodeAction::SetExpansion { expanded: true },
                rows: 64,
                width,
            };
            let reopened = std::sync::Mutex::new(reopened);
            use crate::session::timeline::SessionTimeline;
            SessionTimeline::apply_request(&reopened, ViewRequest::Node {
                request: request.clone(),
            })?;
            let expanded = reopened.lock().unwrap().snapshot(&document)?;
            let implementation = expanded
                .block
                .iter()
                .find(|block| block.text.rows().any(|row| row.ends_with("Implementation")))
                .and_then(|block| block.metadata.node.as_ref())
                .context("missing saved Implementation fold")?;
            request.sequence += 1;
            request.node = implementation.id.0.clone();
            request.generation = implementation.generation;
            SessionTimeline::apply_request(&reopened, ViewRequest::Node { request })?;
            let details = reopened.lock().unwrap()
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
        assert!(handle.services.tasks.current()?.is_none());
        assert!(
            store
                .list_exchange(&session_id)?
                .iter()
                .all(|exchange| exchange.state() == crate::session::ExchangeState::Complete)
        );
    }
    service.shutdown(Duration::from_secs(2)).await?;
    drop(sink);
    reader.await??;
    Ok(())
}

/// Charge the goal once after its opening turn and check response settle in one exchange.
#[tokio::test]
async fn goal_budget_waits_for_its_exchange_to_close() -> Result<()> {
    use crate::session::provider::mock_response::MockResponseCommand;
    use crate::session::tasks::WorkflowSnapshot;

    let fixture = InputSession::start("goal-budget").await?;
    let handle = &fixture.handle;
    let session = &fixture.session;
    let budget = || {
        let task = handle
            .services.tasks
            .current()?
            .context("missing goal task")?;
        let WorkflowSnapshot::Goal { goal } = &task.workflow else {
            crate::error::bail!("task is not a goal");
        };
        Ok::<_, crate::error::HarnessError>((goal.continuation.turn_count, task.turn.clone()))
    };
    let initial = fixture.hold().await?;
    let request = forge_protocol::message::Request::new(
        2,
        "session.active.goal.set",
        GoalFixture {
            operation_id: "goal-budget",
            objective: "Review the check result",
        },
    )?;
    let command = crate::session::tasks::command::SessionCommand::parse_request(
        &request,
        crate::session::tasks::command::TaskRoute::Goal,
    )?;
    super::super::task_state::apply_command(handle, &command, Some(request.id), &fixture.sink)
        .await?;
    fixture.wait(&initial).await?;
    let history = crate::history::ReadStore::current(&handle.services.observer.data_root)?;
    let original = fixture.started_exchange(&history).await?;
    let check = "goal-budget-check";
    let finish_check = crate::session::checks::hold_tool_check(
        handle.services.observer.check_runner.clone(),
        &original,
        &original.turn[0].provider().scope,
        check,
    )?;

    let answer = fixture.hold().await?;
    let successor = fixture.hold().await?;
    let permit = fixture.park_after_reply(&initial).await?;
    let waiting = fixture
        .live_exchange(&original.id)
        .context("waiting goal exchange")?;
    assert!(waiting.is_waiting());
    let (charged, turn) = budget()?;
    assert_eq!(charged, 0, "an open exchange spent goal allowance");
    assert!(
        turn.is_none_or(|turn| turn.continuation.is_none()),
        "an open exchange reserved a task successor"
    );
    finish_check()?;
    drop(permit);
    handle
        .sender
        .schedule_next_message(fixture.sink.clone())
        .await?;
    fixture.wait(&answer).await?;
    assert_eq!(
        budget()?.0,
        0,
        "the check follow-up spent allowance before close"
    );
    assert_eq!(
        history
            .latest_exchange(session)?
            .context("check exchange")?
            .id,
        original.id
    );
    fixture.release(&answer).await?;
    fixture.wait(&successor).await?;
    let closed = history
        .load_exchange(&original.id)?
        .context("closed goal exchange")?;
    assert_eq!(closed.state(), crate::session::ExchangeState::Complete);
    assert_eq!(closed.turn.len(), 2);
    assert_eq!(
        budget()?.0,
        1,
        "the two-turn exchange charged more than one allowance"
    );
    let mut store = HistoryStore::open(&handle.services.observer.data_root)?;
    assert!(
        store
            .exchange_close_commit(&closed, None, None, None)?
            .is_none()
    );
    assert_eq!(
        budget()?.0,
        1,
        "replaying the same exchange close charged allowance again"
    );
    drop(store);
    fixture
        .control(MockResponseCommand::Cancel { id: successor })
        .await?;
    fixture.finish().await
}
