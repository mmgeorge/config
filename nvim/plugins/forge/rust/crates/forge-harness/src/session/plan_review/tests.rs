use super::*;
use crate::task::ExecuteSelection;

fn accept_review(live: &mut Session, request: ExecuteSelection) -> Result<()> {
    let current = live.tasks.current()?;
    let now = live.clock.now_ms();
    let plan = live
        .store
        .load_plan(request.plan_id.as_deref().context("plan id is missing")?)?
        .context("reviewed plan is missing")?;
    let selection =
        crate::session::command::PlanExecutionSelection::capture(&plan, current.as_ref(), request)?;
    let plans = live.view.plans();
    let validated = plans.validate_plan_execution(
        &selection,
        &live.view.session_cache,
        live.view.execution_approval_modes()?,
    )?;
    let (next, records) = plans.prepare_execution(&validated, live.goal_max_turns, now)?;
    let decision = crate::session::tasks::ReviewTask::from_plan(current.as_ref(), next);
    live.store.commit_task(
        &live.info.id,
        crate::history::TaskFence::Revision(current.as_ref().map(|task| &task.revision)),
        now,
        |active| {
            *active = Some(match decision {
                crate::session::tasks::ReviewTask::Revise(next) => active
                    .as_ref()
                    .context("missing planning task")?
                    .revise(next, now)?,
                crate::session::tasks::ReviewTask::Start(next) => {
                    next.start(active.as_ref(), now)?
                }
                _ => unreachable!("acceptance produces a task"),
            });
            Ok(((), records))
        },
    )?;
    Ok(())
}
use crate::session::plan_execution::PlanToolOperation;

/// Create the submitted fixture plan with the given manual verification actions.
fn reviewed_execution_fixture_with(
    manual_checks: &[&str],
) -> Result<(tempfile::TempDir, tempfile::TempDir, Session, PlanRecord)> {
    let workspace = super::super::test::repository();
    let data = tempfile::tempdir()?;
    let mut live = super::super::test::fixture_state(workspace.path(), data.path());
    live.save_session()?;
    let mut document = crate::plan::test_fixture("review-plan", "Review ownership");
    let mut design = crate::plan::DeclarationDesign::open(workspace.path())?;
    design.document.overview = "# Review ownership\n\nKeep state in its owner.\n".into();
    if !manual_checks.is_empty() {
        design.document.overview.push_str("\n## Manual checks\n");
        for check in manual_checks {
            design.document.overview.push_str(&format!("- {check}\n"));
        }
    }
    design.proposed_source.insert(
        "src/owner.rs".into(),
        "/// Own application state.\npub struct Owner;\n".into(),
    );
    design.parsed = crate::plan::DeclarationDesign::scratch(design.proposed_source.clone())?.parsed;
    document.design = design;
    let mut plan = live
        .view
        .plan_file
        .prepare_entry(&live.info.id, "Review ownership".into(), Some(document), 1)?
        .record;
    let (document, _, digest) = live.view.plan_file.submit_document_revision(
        &live.info.id,
        &plan.id,
        1,
        plan.document_version,
    )?;
    plan.document_version = document.version;
    plan.submitted_version = Some(document.version);
    plan.model_revision = 1;
    plan.review_digest = Some(digest.clone());
    plan.state = PlanState::AwaitingReview;
    live.store.save_plan(&plan)?;
    live.snapshot()?;
    Ok((workspace, data, live, plan))
}

/// An execution in its Resolve phase with one accepted revision and a source exchange.
struct ResolvingExecution {
    live: Session,
    plan: PlanRecord,
    exchange: Exchange,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    _workspace: tempfile::TempDir,
    _data: tempfile::TempDir,
}

fn review_exchange(session_id: &str, id: &str, prompt: &str, ordinal: u64) -> Exchange {
    let mut exchange = super::super::test::completed_interaction(id, session_id, Vec::new());
    exchange.phase = crate::session::ExchangePhase::Running;
    exchange.ordinal = ordinal;
    exchange.prompt = prompt.into();
    exchange.opening = crate::session::ExchangeOpening::user_text(prompt.into());
    exchange.created_at_ms = if ordinal == 1 { 1 } else { 3 };
    exchange
}

/// Accept the reviewed fixture and enter Resolve, after writing `checkpointed_source` into the
/// workspace so the execution checkpoint contains it.
async fn resolving_execution(checkpointed_source: &[(&str, &str)]) -> Result<ResolvingExecution> {
    resolving_execution_with(checkpointed_source, &[]).await
}

/// Enter Resolve as `resolving_execution` does, for a plan with manual verification actions.
async fn resolving_execution_with(
    checkpointed_source: &[(&str, &str)],
    manual_checks: &[&str],
) -> Result<ResolvingExecution> {
    let (workspace, data, mut live, plan) = reviewed_execution_fixture_with(manual_checks)?;
    for (path, source) in checkpointed_source {
        let target = workspace.path().join(path);
        std::fs::create_dir_all(target.parent().context("source path has a parent")?)?;
        std::fs::write(target, source)?;
    }
    let digest = plan
        .review_digest
        .clone()
        .context("review digest missing")?;
    accept_review(
        &mut live,
        ExecuteSelection {
            plan_id: Some(plan.id.clone()),
            digest: Some(digest),
            approval_mode: Some(ApprovalMode::Ask),
            ..Default::default()
        },
    )?;
    let mut exchange = review_exchange(&live.info.id, "review-exchange", "Revise ownership", 1);
    let task = live
        .tasks
        .current()?
        .context("missing implementation task")?;
    let entry = task
        .pending_entry()
        .context("missing implementation prompt")?;
    exchange.input_message_id = Some(entry.id.as_str().to_owned());
    live.store
        .save_allocated_exchange_opening(&mut exchange, None, None)?;
    let mut active = crate::session::exchange::open_exchange::new_active_exchange(&live, &exchange)?;
    active.attach(Arc::new(exchange));
    let checkpoint = crate::session::plan_execution::prepare_workspace_capture(&live).run().await;
    crate::session::exchange::opening_checkpoint::save_active_checkpoint(&mut live, &mut active, checkpoint)?;
    let exchange = active.record().clone();
    let task = live.tasks.current()?.unwrap();
    accept_task_entry(&mut live, &task, 2)?;
    Ok(ResolvingExecution {
        _workspace: workspace,
        _data: data,
        live,
        plan,
        exchange,
    })
}

/// Record that the provider accepted the implementation prompt.
fn accept_task_entry(live: &mut Session, task: &crate::task::Task, now_ms: i64) -> Result<()> {
    live.store
        .commit_task_change(&live.info.id, Some(&task.revision), now_ms, |active| {
            let task = active.as_mut().context("missing implementation task")?;
            task.update(now_ms, |draft| {
                draft.entry.as_mut().unwrap().status = crate::task::TaskInputStatus::Accepted;
                Ok(())
            })
        })
}

#[tokio::test]
async fn pending_implementation_uses_its_opening_checkpoint() -> Result<()> {
    let fixture = resolving_execution(&[]).await?;
    let task = fixture
        .live
        .tasks
        .current()?
        .context("missing implementation task")?;
    let crate::task::WorkflowSnapshot::Implement { execution } = &task.workflow else {
        crate::error::bail!("review did not start implementation");
    };
    let opening = fixture
        .exchange
        .checkpoint_before
        .as_ref()
        .context("missing opening checkpoint")?;
    assert_eq!(execution.record.baseline_checkpoint.as_ref(), Some(opening));
    Ok(())
}

/// Record a fixture invocation through the ordinary indexed start boundary.
fn start_indexed_review_turn(
    live: &mut Session,
    exchange: &mut Exchange,
    now: i64,
) -> Result<crate::session::provider::TurnAddress> {
    use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

    let address = crate::history::test::allocate_fixture_turn(&live.store, exchange, now)?;
    crate::session::fixture::start(
        &mut live.store,
        exchange,
        &address.scope.clone().into(),
        &ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(now)),
        },
    )?;
    Ok(address)
}

/// Apply normal collection to the retained fixture turn before settlement.
fn complete_indexed_review_turn(
    exchange: &mut Exchange,
    address: &crate::session::provider::TurnAddress,
    now: i64,
) -> Result<()> {
    let result = forge_provider_api::TurnResult::new(
        forge_exchange::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        },
        now,
        None,
        Vec::new(),
        Vec::new(),
        None,
    )?;
    let completed =
        crate::session::provider::test_support::completed_turn(address.scope.clone(), result)?;
    let terminal = exchange
        .prepare_terminal_turn(address, &completed, now)?
        .context("fixture native turn was not available for collection")?;
    exchange.apply_terminal_turn(&terminal);
    Ok(())
}

/// Close the fixture source that entered review, keeping its committed amendment visible.
fn close_indexed_review_source(fixture: &mut ResolvingExecution) -> Result<()> {
    {
        if let Some(address) = fixture
            .exchange
            .turn
            .last()
            .map(|turn| turn.provider().clone())
        {
            complete_indexed_review_turn(&mut fixture.exchange, &address, 5)?;
        }
        fixture
            .exchange
            .finish(crate::session::ExchangeOutcome::Complete, 6)?;
        crate::history::test::close_exchange(&mut fixture.live.store, &fixture.exchange)?;
    }
    Ok(())
}

/// A native completion cannot certify workspace content changed after validation.
#[tokio::test]
async fn finish_phase_rejects_workspace_changed_after_request() -> Result<()> {
    finish_phase_case(false).await?;
    finish_phase_case(true).await
}

async fn finish_phase_case(changed: bool) -> Result<()> {
    let mut fixture = resolving_execution(&[]).await?;
    std::fs::create_dir_all(fixture._workspace.path().join("src"))?;
    std::fs::write(
        fixture._workspace.path().join("src/owner.rs"),
        "pub struct Owner;\n",
    )?;
    let live = &mut fixture.live;
    let address = start_indexed_review_turn(live, &mut fixture.exchange, 3)?;
    let task = live.tasks.current()?.unwrap();
    let execution = live.current_execution()?.unwrap();
    let evidence = crate::session::plan_execution::plan_tool_job(live,
            &task.permit(),
            PlanToolOperation::Complete {
                markdown: "Implementation is ready".into(),
            },
            &fixture.exchange,
            &address.scope,
        )?
        .run()
        .await?;
    use super::super::plan_execution::PlanToolStage;

    let PlanToolStage::FinishRequested(pending) =
        crate::session::plan_execution::apply_plan_tool(live, evidence, &mut fixture.exchange)?
    else {
        crate::error::bail!("matched completion must capture a report");
    };
    assert!(matches!(
        pending.acknowledgement(),
        crate::session::PlanToolReply::Requested { .. }
    ));
    let current = live.current_execution()?.unwrap();
    assert_eq!(current.state, PlanExecutionState::Active);
    assert_eq!(current.generation, execution.generation);
    assert!(
        crate::session::plan_execution::validate_phase_report(live, &pending, &fixture.exchange)
            .is_err()
    );
    assert_eq!(
        live.current_execution()?.unwrap().state,
        PlanExecutionState::Active
    );
    complete_indexed_review_turn(&mut fixture.exchange, &address, 5)?;
    if changed {
        std::fs::write(
            fixture._workspace.path().join("after-request.txt"),
            "late writer",
        )?;
    }
    fixture
        .exchange
        .begin_finalization(crate::session::ExchangeOutcome::Complete, 6)?;
    crate::history::exchange::writes::begin_exchange_close(&mut live.store, &fixture.exchange, 6)?;
    let prepared = crate::session::plan_execution::validate_phase_report(live, &pending, &fixture.exchange);
    if changed {
        assert!(
            prepared
                .err()
                .context("changed workspace passed validation")?
                .to_string()
                .contains("Workspace changed")
        );
        assert_eq!(
            live.current_execution()?.unwrap().state,
            PlanExecutionState::Active
        );
        return Ok(());
    }
    let (phase, reservation) = prepared?;
    assert!(
        crate::session::checks::CheckReservation::acquire(
            &live.view.data_root,
            fixture._workspace.path(),
            crate::workspace_lock::RepositoryAccess::Write,
        )
        .is_err()
    );
    fixture
        .exchange
        .finish(crate::session::ExchangeOutcome::Complete, 7)?;
    assert_eq!(
        crate::history::task::close_exchange(&mut live.store, &fixture.exchange, None, &[], |active, workspace_changed| {
                crate::session::tasks::task_outcome_apply(
                    active,
                    &fixture.exchange,
                    workspace_changed,
                    None,
                    Some(&phase),
                )
            })?,
        Some(crate::task::TaskKind::Implement),
    );
    assert!(live.tasks.current()?.is_none());
    let saved = live
        .store
        .load_exchange(&fixture.exchange.id)?
        .context("completed exchange")?;
    assert!(saved.has_content_node(phase.report.id()));

    // Retrying the same close reports that it already committed.
    assert!(
        crate::history::task::close_exchange(&mut live.store, &fixture.exchange, None, &[], |active, workspace_changed| {
                crate::session::tasks::task_outcome_apply(
                    active,
                    &fixture.exchange,
                    workspace_changed,
                    None,
                    Some(&phase),
                )
            })?
            .is_none()
    );
    drop(reservation);
    let _writer = crate::session::checks::CheckReservation::acquire(
        &live.view.data_root,
        fixture._workspace.path(),
        crate::workspace_lock::RepositoryAccess::Write,
    )?;
    Ok(())
}

/// Draft and submit one execution-owned revision, returning the stored plan it produced.
async fn submit_execution_revision(
    execution_fixture: &mut ResolvingExecution,
    revision: u32,
) -> Result<PlanRecord> {
    let ResolvingExecution {
        live,
        plan,
        exchange,
        ..
    } = execution_fixture;
    let task = live.tasks.current()?.unwrap();
    let mut document = live
        .view
        .plan_file
        .read_working_document(&live.info.id, &plan.id)?;
    document.version += 1;
    document
        .design
        .document
        .overview
        .push_str(&format!("\nRevision {revision}.\n"));
    let baseline = live
        .view
        .plan_file
        .read_working_document(&live.info.id, &plan.id)?;
    let address = start_indexed_review_turn(live, exchange, 4)?;
    let evidence = crate::session::plan_execution::plan_tool_job(live,
            &task.permit(),
            PlanToolOperation::Submit {
                baseline: Box::new(baseline),
                document: Box::new(document),
                reason: "Clarify ownership".into(),
                resolution_remaining: crate::plan::resolution_deadline::LIMIT,
            },
            exchange,
            &address.scope,
        )?
        .run()
        .await?;
    assert!(matches!(
        crate::session::plan_execution::apply_plan_tool(live, evidence, exchange)?,
        crate::session::plan_execution::PlanToolStage::Amendment(_),
    ));
    Ok(live.store.load_plan(&plan.id)?.unwrap())
}

/// A file first captured during Resolve takes its baseline from the execution checkpoint
/// through the same capture as planning, so its declarations describe
/// the checkpointed source rather than the edited workspace.
#[tokio::test]
async fn resolve_draft_recaptures_new_baselines_from_the_checkpoint() -> Result<()> {
    let checkpointed =
        "/// Help once.\nfn helper() {}\n/// Run the helper.\nfn run() {\n    helper();\n}\n";
    let mut execution_fixture = resolving_execution(&[("src/extra.rs", checkpointed)]).await?;
    close_indexed_review_source(&mut execution_fixture)?;
    let ResolvingExecution {
        live,
        _workspace: workspace,
        ..
    } = &mut { execution_fixture };
    std::fs::write(
        workspace.path().join("src/extra.rs"),
        "/// Help once.\nfn helper() {}\n/// Run the helper twice.\nfn run() {\n    helper();\n    helper();\n}\n",
    )?;
    let execution = live.current_execution()?.unwrap();
    let scope = crate::session::plan_execution::amendment_scope(live, &execution)?;
    scope.prepare_capture("src/extra.rs")?()?;
    let (_, saved) = scope.snapshot()?;
    let design = saved.design;
    let expected = design.capture_baseline("src/extra.rs", checkpointed)?;
    assert_eq!(design.baseline["src/extra.rs"], expected);
    assert_eq!(design.proposed_source["src/extra.rs"], expected.text);
    Ok(())
}

/// Acceptance gives the revised contract to a fresh Implement turn and fences the submitter.
#[tokio::test]
async fn accepting_a_submitted_amendment_fences_the_old_turn() -> Result<()> {
    let mut execution_fixture = resolving_execution(&[]).await?;
    close_indexed_review_source(&mut execution_fixture)?;
    execution_fixture.exchange = review_exchange(
        &execution_fixture.live.info.id,
        "resolve-exchange",
        "Resolve the plan",
        2,
    );
    {
        execution_fixture
            .live
            .store
            .save_allocated_exchange_opening(&mut execution_fixture.exchange, None, None)?;
    }
    std::fs::create_dir_all(execution_fixture._workspace.path().join("src"))?;
    std::fs::write(
        execution_fixture._workspace.path().join("src/owner.rs"),
        "/// Implemented.\npub fn owner() {}\n",
    )?;
    let submitted = submit_execution_revision(&mut execution_fixture, 2).await?;
    // The active exchange must carry the review even when the editor has no live timeline.
    let exchange = &execution_fixture.exchange;
    assert!(matches!(
        exchange.node_list.last(),
        Some(crate::session::ExchangeNode::PlanEvent { event })
            if event.node_count == exchange.source_node_count()
                && matches!(&event.content,
                    crate::plan::PlanEventContent::Execution {
                        event: crate::plan::PlanExecutionLifecycleEvent::Review {
                            revision: 2, ..
                        },
                    })
    ));
    let ResolvingExecution { live, plan, .. } = &mut execution_fixture;
    let before = live.tasks.current()?.unwrap();
    accept_review(
        live,
        ExecuteSelection {
            plan_id: Some(plan.id.clone()),
            digest: submitted.review_digest.clone(),
            approval_mode: Some(ApprovalMode::Ask),
            ..Default::default()
        },
    )?;
    assert_eq!(
        live.store.load_plan(&plan.id)?.unwrap().state,
        PlanState::Accepted
    );
    let after = live.tasks.current()?.unwrap();
    assert_ne!(after.revision, before.revision);
    let generation = |task: &crate::task::Task| match &task.workflow {
        crate::task::WorkflowSnapshot::Implement { execution } => execution.record.generation,
        _ => unreachable!(),
    };
    assert!(generation(&after) > generation(&before));
    assert_ne!(
        after.entry.as_ref().map(|entry| &entry.id),
        before.entry.as_ref().map(|entry| &entry.id)
    );
    assert!(
        after
            .entry
            .as_ref()
            .unwrap()
            .instruction
            .label()
            .contains("accepted")
    );
    Ok(())
}

/// A Resolve revision accepted after the execution was paused and resumed reuses the tool
/// approval chosen when the plan entered execution instead of asking for it again.
///
/// The choice lived only on the execution's first task entry, and resuming the execution
/// replaced that entry, so accepting the revision opened "How should execution handle tool
/// approval?" a second time.
#[tokio::test]
async fn resolve_revision_after_resume_reuses_the_execution_tool_approval() -> Result<()> {
    let mut execution_fixture = resolving_execution(&[]).await?;
    {
        let live = &mut execution_fixture.live;
        let running = live.tasks.current()?.unwrap();
        let paused = live.tasks.pause(&mut live.store, &running.revision, 3)?;
        live.store
            .commit_task_change(&live.info.id, Some(&paused.revision), 4, |active| {
                let instruction =
                    crate::plan::task_step(forge_provider_api::forge::TaskStep::ExecuteContinue);
                active
                    .as_mut()
                    .context("missing implementation task")?
                    .resume(Some(instruction), 4)
            })?;
        let resumed = live.tasks.current()?.unwrap();
        accept_task_entry(live, &resumed, 5)?;
    }
    let submitted = submit_execution_revision(&mut execution_fixture, 2).await?;
    close_indexed_review_source(&mut execution_fixture)?;
    let ResolvingExecution { live, .. } = &mut execution_fixture;
    let current = live.tasks.current()?;
    let selection = crate::session::command::PlanExecutionSelection::capture(
        &submitted,
        current.as_ref(),
        crate::task::ExecuteSelection {
            plan_id: Some(submitted.id.clone()),
            digest: submitted.review_digest.clone(),
            ..Default::default()
        },
    )?;
    let decision = live.view.plans().resolve_plan_execution(
        &selection,
        6,
        &live.view.session_cache,
        live.view.execution_approval_modes()?,
    )?;
    let PlanExecutionDecision::Ready(validated) = decision else {
        panic!("accepting the Resolve revision asked the execution questions again");
    };
    assert_eq!(validated.request().approval_mode, Some(ApprovalMode::Ask));
    Ok(())
}
