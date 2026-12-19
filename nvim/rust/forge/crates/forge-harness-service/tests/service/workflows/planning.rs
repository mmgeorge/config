use super::super::plan_review::submit_plan;
use super::*;
use forge_harness::plan::{PlanFileStore, PlanRecord, PlanState};
use forge_harness::protocol::SessionCommand;
use forge_harness::protocol::configuration::ConfigureSession;
use forge_harness::protocol::configuration::{PermissionChange, PermissionCommand};
use forge_harness::protocol::plan::{ExecuteSelection, PlanReviewRequest};
use forge_harness::task::TaskStatus;
use forge_protocol::message::Response;
use forge_provider_api::{ProviderFailureKind, testing::TestPromptTerminal};
use forge_test::provider::step;
use serde::Deserialize;

fn active_status(state: &forge_harness::protocol::input::ActiveState) -> Result<TaskStatus> {
    state.task_status().context("missing planning task")
}

fn plan_workspace(state: &forge_test::TestState, session: &str) -> std::path::PathBuf {
    forge_harness_storage::state::directory(&state.path().join("data"))
        .join("plan-workspaces")
        .join(session)
}

#[tokio::test]
async fn plan_draft_edits_have_a_fold_live_and_after_reopening_history() -> Result<()> {
    use super::super::projection::{Transcript, text};

    let mut test = Test::new().await?;
    let plan = submit_plan(&mut test).await?;
    let session = test.session.clone();
    let state = test.state.clone();
    let path = plan_workspace(&state, &session).join(&plan.id).join("docs/overview.md");
    let live = Transcript::open(&test, Default::default()).await?;
    let heading = "Edits · plan files";
    let previous_fold_count = text(&live.snapshot().await?).matches(heading).count();
    test.provider()
        .turn([
            step::write_file(path, "# Rename the callable\n\n## Objective\nRename the callable.\n\n## Design\nApply the rename at its owning boundary.\n"),
            step::barrier("draft-written"),
            step::submit_plan(&plan.id, None),
        ])
        .await?;
    test.client
        .rpc(
            Some(&session),
            SessionCommand::request_changes(
                "edit-draft",
                PlanReviewRequest::comment(&plan, "Record the revision."),
            ),
        )
        .await?;
    test.client.wait(&session, "draft-written").await?;
    while text(&live.snapshot().await?).matches(heading).count() <= previous_fold_count {
        tokio::task::yield_now().await;
    }
    test.client.release(&session, "draft-written").await?;
    let revision = &settled(&test.store, &session, 2).await?[1].id;
    let fold = format!("{revision}:results:plan-edits");
    test.shutdown().await?;

    let resumed = Test::new().state(state).resume(session).await?;
    let transcript = Transcript::open(&resumed, Default::default()).await?;
    let frame = transcript.snapshot().await?;
    assert!(text(&frame).contains(heading), "{}", text(&frame));
    transcript.expand(&frame, 1, |node| node.id.0 == fold).await?;
    let expanded = text(&transcript.snapshot().await?);
    assert!(expanded.contains("<session>/docs/overview.md"), "{expanded}");
    resumed.shutdown().await
}

async fn accept(client: &mut Client, session: &str, plan: &PlanRecord) -> Result<()> {
    client
        .rpc(
            Some(session),
            ExecuteSelection {
                approval_mode: Some(forge_harness::session::ApprovalMode::Allow),
                plan_compact: Some(false),
                ..ExecuteSelection::for_plan(plan)
            },
        )
        .await?;
    Ok(())
}
async fn answer(client: &mut Client, session: &str, plan: &PlanRecord) -> Result<Response> {
    let questions = plan
        .review_questions()
        .context("missing acceptance questions")?;
    use forge_harness::protocol::question::{
        AnswerPlanQuestion, ContinueQuestion, PlanQuestionOwner, PlanQuestionTarget,
    };
    let target = PlanQuestionTarget {
        owner: PlanQuestionOwner::PlanReview,
        id: plan.id.clone(),
        set_id: questions.question_set.id.clone(),
        revision: questions.revision,
    };
    for question in &questions.question_set.questions {
        let option = question.options.first().context("missing option")?;
        client
            .rpc(
                Some(session),
                AnswerPlanQuestion {
                    operation_id: format!("answer-{}", question.id),
                    target: target.clone(),
                    question_id: question.id.clone(),
                    response: forge_harness::plan::PlanQuestionResponse::Selected {
                        option: option.label.clone(),
                        feedback: None,
                    },
                    attachments: Vec::new(),
                    answer_order: None,
                },
            )
            .await?;
    }
    client
        .rpc_response(
            Some(session),
            ContinueQuestion {
                operation_id: Some("continue".into()),
                target: Some(target),
                message: None,
                completed_turn: None,
            },
        )
        .await
}

#[tokio::test]
async fn a_stale_acceptance_reports_the_conflict_and_withdraws_questions() -> Result<()> {
    let mut test = Test::new().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    client
        .rpc(Some(session), ExecuteSelection::for_plan(&plan))
        .await?;
    let pending = store.load_plan(&plan.id)?.context("missing plan")?;
    let questions = pending
        .review_questions()
        .context("missing acceptance questions")?;
    let response = client
        .rpc_response(Some(session), SessionCommand::resume("resume"))
        .await?;
    let error = response.error().context("resumed before answering")?;
    assert_eq!(error.code, "task_awaiting_answer");
    #[derive(Deserialize)]
    struct AwaitingAnswer {
        question_set: String,
    }
    let pending_set = error
        .details::<AwaitingAnswer>()?
        .context("missing question identity")?;
    assert_eq!(pending_set.question_set, questions.question_set.id);
    std::fs::create_dir_all(test.state.path().join("src"))?;
    std::fs::write(
        test.state.path().join("src/change.rs"),
        "pub fn requested_change() {}\n",
    )?;
    let refused = answer(client, session, &pending).await?;
    assert!(
        refused
            .error()
            .context("accepted stale plan")?
            .message
            .contains("already exists"),
        "{refused:?}"
    );
    let current = store.load_plan(&plan.id)?.context("lost plan")?;
    assert_eq!(current.state, PlanState::AwaitingReview);
    assert!(current.review_questions().is_none());
    test.shutdown().await
}

#[tokio::test]
async fn acceptance_keeps_a_pause_set_before_review() -> Result<()> {
    check_paused_acceptance(true).await
}

#[tokio::test]
async fn acceptance_keeps_a_pause_set_during_review() -> Result<()> {
    check_paused_acceptance(false).await
}

async fn check_paused_acceptance(before: bool) -> Result<()> {
    let mut test = Test::new().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    let owner = Some(session.as_str());
    let pause = SessionCommand::pause("pause");
    let resume = SessionCommand::resume("resume");
    if before {
        client.rpc(owner, pause.clone()).await?;
    }
    client.rpc(owner, ExecuteSelection::for_plan(&plan)).await?;
    if before {
        assert_eq!(
            active_status(&client.state(session).await?)?,
            TaskStatus::Paused
        );
        client.rpc(owner, resume.clone()).await?;
    } else {
        client.rpc(owner, pause).await?;
    }
    let pending = store.load_plan(&plan.id)?.context("missing plan")?;
    assert!(store.list_plan_execution(session)?.is_empty());
    let reply = answer(client, session, &pending).await?;
    assert!(reply.error().is_none(), "{reply:?}");
    if !before {
        assert_eq!(
            active_status(&client.state(session).await?)?,
            TaskStatus::Paused
        );
        client.rpc(owner, resume).await?;
    }
    while store.list_plan_execution(session)?.is_empty() {
        tokio::task::yield_now().await;
    }
    assert_eq!(store.list_plan_execution(session)?.len(), 1);
    test.shutdown().await
}

#[tokio::test]
async fn failed_draft_retries_and_review_survives_idle_stop_and_restart() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    client
        .provider(&session)
        .outcome(
            [],
            TestPromptTerminal::Failed(ProviderFailureKind::Protocol),
        )
        .await?;
    client
        .rpc(
            Some(&session),
            SessionCommand::plan("start", "Add an isolated callable"),
        )
        .await?;
    assert_eq!(
        settled(&store, &session, 1).await?[0].state(),
        ExchangeState::Failed
    );
    client
        .rpc(Some(&session), SessionCommand::resume("retry"))
        .await?;
    while store.list_plan(&session)?.pop().context("lost plan")?.state != PlanState::AwaitingReview
    {
        tokio::task::yield_now().await;
    }
    client.cancel_turn(&session).await?;
    assert_eq!(
        active_status(&client.state(&session).await?)?,
        TaskStatus::Waiting
    );
    host.sessions.shutdown(Duration::from_secs(5)).await?;
    let reopened = service();
    let mut options = initialize(&root)?;
    options.session_id = Some(session);
    let snapshot = reopened.open_session(1, options).await?;
    assert_eq!(
        snapshot
            .decode_result::<forge_harness::protocol::session::SessionSnapshot>()?
            .context("failed to reopen")?
            .session
            .active_task
            .context("missing planning task")?
            .status(),
        TaskStatus::Waiting
    );
    reopened.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn cancelled_plan_reopens_with_unsubmitted_draft_text() -> Result<()> {
    let mut test = Test::new().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    let workspace = plan_workspace(&test.state, session);
    let overview = workspace.join(&plan.id).join("docs/overview.md");
    let draft = format!(
        "{}\n## Follow-up\n\nKeep the note.\n",
        std::fs::read_to_string(&overview)?
    );
    std::fs::write(&overview, &draft)?;
    client
        .rpc(Some(session), SessionCommand::clear("clear"))
        .await?;
    assert_eq!(std::fs::read_to_string(&overview)?, draft);
    let listed = client
        .rpc(
            Some(session),
            forge_harness::protocol::history::ListPlans {},
        )
        .await?;
    assert_eq!(listed[0].id, plan.id);
    assert_eq!(listed[0].state, PlanState::Cancelled);
    let hold = client.hold(session).await?;
    client
        .rpc(Some(session), SessionCommand::fork("reopen", &plan.id))
        .await?;
    client.wait(session, &hold).await?;
    let reopened = store
        .list_plan(session)?
        .into_iter()
        .find(|other| other.id != plan.id)
        .context("draft did not reopen")?;
    assert_eq!(
        std::fs::read_to_string(workspace.join(reopened.id).join("docs/overview.md"))?,
        draft
    );
    test.shutdown().await
}

#[tokio::test]
async fn revision_delivers_drift_annotations_skills_and_sources_to_the_planner() -> Result<()> {
    use forge_harness::protocol::settings::{ApplyImport, PreviewImport, ResourceSelection, SetSkillEnabled};
    use forge_harness::settings::{ImportKind, SettingScope};

    let root = forge_test::TestState::new()?;
    let skill = root.path().join(".mock/skills/review-draft");
    std::fs::create_dir_all(&skill)?;
    std::fs::write(
        skill.join("SKILL.md"),
        "---\nname: review-draft\ndescription: Review saved evidence.\n---\nInspect the selected evidence.\n",
    )?;
    std::fs::write(root.path().join("review-source.txt"), "Selected evidence")?;
    std::fs::write(root.path().join("replacement.txt"), "Replacement evidence")?;
    let mut test = Test::new().state(root).await?;
    // Review annotations are text-only. Supply their expansion source explicitly.
    let preview = PreviewImport {
        target: Default::default(),
        kind: ImportKind::Skills,
        source: skill,
        scope: SettingScope::Workspace,
    };
    let report = test.client.rpc(None, preview.clone()).await?;
    let id = report.candidate.first().context("missing review skill")?.id.clone();
    test.client.rpc(None, ApplyImport {
        preview,
        fingerprint: report.fingerprint,
        selected: vec![id.clone()],
        expected_revision: report.revision,
        operation_id: None,
    }).await?;
    test.client.rpc(None, SetSkillEnabled(ResourceSelection::new(
        SettingScope::Workspace, "review-draft", Some(id), true,
    ))).await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;

    let client = &mut test.client;
    std::fs::create_dir_all(test.state.path().join("src"))?;
    std::fs::write(
        test.state.path().join("src/change.rs"),
        "pub fn workspace_change() {}\n",
    )?;
    let hold = client.hold(session).await?;
    let review = PlanReviewRequest {
        attachments: vec!["replacement.txt".into()],
        annotations: vec![forge_harness::plan::PlanAnnotationInput {
            start_line: 1,
            end_line: 1,
            body: "$review-draft Revise this change".into(),
            attachments: vec!["review-source.txt".into()],
            thread_context: Some("Previous discussion\n".into()),
            diff: None,
        }],
        ..PlanReviewRequest::comment(&plan, "Rename the callable")
    };
    client
        .rpc(
            Some(session),
            SessionCommand::request_changes("review-draft-revision", review),
        )
        .await?;
    let submitted = client.wait(session, &hold).await?;
    let prompt = submitted;
    for expected in [
        "Previous discussion",
        "Inspect the selected evidence.",
        "Revise this change",
        "review-source.txt",
        "replacement.txt",
        "Rename the callable",
        "src/change.rs",
        "reconcile",
        "resubmit",
    ] {
        assert!(prompt.contains(expected), "missing {expected}: {prompt}");
    }
    test.shutdown().await
}

#[tokio::test]
async fn implementor_cannot_start_before_acceptance() -> Result<()> {
    let mut test = Test::new().await?;
    submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    let owner = Some(session.as_str());
    client
        .rpc(owner, ConfigureSession::default().subagent_tools(true))
        .await?;
    let assignment =
        forge_harness::protocol::agent::StartAgent::new("premature", implementor_assignment());
    assert!(client.rpc(owner, assignment).await.is_err());
    assert!(store.list_agent_task(session)?.is_empty());
    test.shutdown().await
}

fn implementor_assignment() -> forge_harness::agent::SpawnAgentRequest {
    forge_harness::agent::SpawnAgentRequest {
        profile: Some("plan-implementor".into()),
        text: "Inspect the proposed declaration.".into(),
        access: None,
    }
}

#[tokio::test]
async fn delegated_implementation_reuses_the_worker_and_accepted_snapshot() -> Result<()> {
    use super::super::coordination::wait_for_children;
    let mut test = Test::new().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    client
        .rpc(
            Some(session),
            ConfigureSession::default().subagent_tools(true),
        )
        .await?;
    let mut children = test.providers.hold_children();
    client
        .provider(session)
        .turn([
            step::tool("agent_spawn", implementor_assignment()),
            step::tool(
                "agent_followup",
                forge_harness::agent::AgentInstruction {
                    target: "/root/plan-implementor-1".into(),
                    message: "Identify the planned test.".into(),
                },
            ),
        ])
        .await?;
    accept(client, session, &plan).await?;
    let child = children.recv().await.context("missing plan implementor")?;
    drop(children);
    child.release().await?;
    let tasks = wait_for_children(store, session, 2).await?;
    assert!(
        tasks
            .iter()
            .all(|task| task.state == ExchangeState::Complete),
        "{tasks:?}"
    );
    assert_eq!(tasks[0].agent_id, tasks[1].agent_id);
    let inputs = child.control.submitted_inputs(&child.thread);
    assert_eq!(inputs.len(), 2);
    let snapshot = std::path::Path::new(&plan.working_path)
        .with_file_name("revisions")
        .join("submitted-0001.json");
    for input in inputs {
        let forge_provider_api::forge::TurnKind::AgentTask { task } = input.turn.kind() else {
            forge_harness::bail!("implementor received a non-agent turn");
        };
        let prompt = task
            .builtin_prompt
            .as_deref()
            .context("missing implementor instructions")?;
        assert!(
            prompt.contains(&format!("Submitted plan snapshot: {}", snapshot.display())),
            "{prompt}"
        );
        assert!(prompt.contains("Accepted revision: 1"), "{prompt}");
    }
    test.shutdown().await
}

#[tokio::test]
async fn planner_submits_an_uncaptured_workspace_with_wildcard_exports() -> Result<()> {
    let mut test = Test::new().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    let workspace = plan_workspace(&test.state, session).join(&plan.id);
    client.provider(session).turn([
        step::write_file(workspace.join("files/Cargo.toml"), "[workspace]\nmembers = []\n"),
        step::write_file(workspace.join("files/engine/src/lib.rs"), "pub use bridge::AppDefinition;\npub use runtime::{executor::*, fetch::*, macros::*};\n"),
        step::submit_plan(&plan.id, None),
    ]).await?;
    client
        .rpc(
            Some(session),
            SessionCommand::request_changes(
                "wildcard-revision",
                PlanReviewRequest::comment(&plan, "Expose the bridge type."),
            ),
        )
        .await?;
    while store
        .load_plan(&plan.id)?
        .context("lost plan")?
        .model_revision
        < 2
    {
        tokio::task::yield_now().await;
    }
    let files = PlanFileStore::new(test.state.path().join("data"), test.state.path())?;
    let document = files.read_submitted_document(session, &plan.id, 2)?;
    let design = document.design.context("missing declaration design")?;
    assert!(design.proposed_source["engine/src/lib.rs"].contains("executor::*"));
    test.shutdown().await
}

#[tokio::test]
async fn automatic_execution_waits_for_resubmission_and_keeps_the_approval_policy() -> Result<()> {
    revised_plan(true).await
}

#[tokio::test]
async fn manual_acceptance_waits_for_revision_close() -> Result<()> {
    revised_plan(false).await
}

async fn revised_plan(automatic: bool) -> Result<()> {
    let mode = if automatic {
        forge_harness::session::ApprovalMode::Deny
    } else {
        forge_harness::session::ApprovalMode::Allow
    };

    let mut test = Test::new().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    let owner = Some(session.as_str());
    if automatic {
        client
            .rpc(owner, SessionCommand::automatic_acceptance("auto", true))
            .await?;
    }
    assert_eq!(
        store.load_plan(&plan.id)?.unwrap().state,
        PlanState::AwaitingReview
    );
    assert_eq!(store.list_exchange(session)?.len(), 1);
    let workspace = plan_workspace(&test.state, session).join(&plan.id);
    client.provider(session).turn([
        step::write_file(workspace.join("docs/overview.md"), "# Rename the callable\n\n## Objective\nRename the callable.\n\n## Design\nApply the rename at its owning boundary.\n"),
        step::submit_plan(&plan.id, None),
        step::collection_barrier("submitted"),
    ]).await?;
    client
        .rpc(
            owner,
            SessionCommand::request_changes(
                "resubmit",
                PlanReviewRequest::comment(&plan, "Rename the callable"),
            ),
        )
        .await?;
    client.wait(session, "submitted").await?;
    let submitted = store.load_plan(&plan.id)?.context("revision missing")?;
    assert_eq!(submitted.model_revision, 2);
    let transcript = client.transcript(session).await?;
    assert!(
        transcript
            .lines()
            .any(|line| line.contains("Plan submitted") && line.contains("revision 2")),
        "{transcript}"
    );
    if !automatic {
        client
            .rpc(
                owner,
                SessionCommand::execute(
                    "approve",
                    ExecuteSelection {
                        approval_mode: Some(forge_harness::session::ApprovalMode::Allow),
                        ..ExecuteSelection::for_plan(&submitted)
                    },
                ),
            )
            .await?;
    }
    client
        .rpc(
            owner,
            PermissionCommand::identified("approval", PermissionChange::SetApproval { mode }),
        )
        .await?;
    assert!(store.list_plan_execution(session)?.is_empty());
    let hold = client.hold(session).await?;
    client.release(session, "submitted").await?;
    if automatic {
        while !store.list_exchange(session)?[1].is_finished() {
            tokio::task::yield_now().await;
        }
        assert_eq!(store.load_plan(&plan.id)?.unwrap().accepted_revision, Some(2));
    }
    client.wait(session, &hold).await?;
    let revised = store.load_plan(&plan.id)?.context("plan missing")?;
    assert!(revised.review_questions().is_none());
    assert_eq!(revised.accepted_revision, Some(2));
    assert_eq!(store.load_session(session)?.unwrap().approval_mode, mode);
    client.provider(session).cancel_hold(&hold).await?;
    test.shutdown().await
}

#[derive(Clone, Copy)]
enum Decision {
    Automatic,
    Failed,
    Paused,
    Rejected,
}

#[tokio::test]
async fn automatic_amendment_requires_a_successful_submitting_turn() -> Result<()> {
    amendment(Decision::Automatic).await
}

#[tokio::test(start_paused = true)]
async fn failed_amendment_keeps_the_previous_contract() -> Result<()> {
    amendment(Decision::Failed).await
}

#[tokio::test]
async fn deciding_an_amendment_preserves_review_history_and_runs_the_selected_revision()
-> Result<()> {
    amendment(Decision::Paused).await
}

#[tokio::test]
async fn rejecting_an_amendment_restarts_the_original_contract() -> Result<()> {
    amendment(Decision::Rejected).await
}
async fn amendment(decision: Decision) -> Result<()> {
    let mut test = Test::new().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    let owner = Some(session.as_str());
    let failed = matches!(decision, Decision::Failed);
    let automatic = matches!(decision, Decision::Automatic | Decision::Failed);
    let terminal = if failed {
        TestPromptTerminal::Failed(ProviderFailureKind::Protocol)
    } else {
        TestPromptTerminal::Completed
    };
    client
        .provider(session)
        .outcome(
            [
                step::barrier("before"),
                step::submit_plan(&plan.id, Some("Rename the callable.")),
                step::barrier("after"),
            ],
            terminal,
        )
        .await?;
    accept(client, session, &plan).await?;
    client.wait(session, "before").await?;
    if automatic {
        client
            .rpc(owner, SessionCommand::automatic_acceptance("auto", true))
            .await?;
    }
    let path = forge_harness_storage::state::directory(&test.state.path().join("data"))
        .join("plan-workspaces")
        .join(session)
        .join("amendments/1")
        .join(&plan.id)
        .join("files/src/change.rs");
    std::fs::write(
        path,
        "/// Apply the requested behavior.\npub fn apply_change();\n",
    )?;
    std::fs::create_dir_all(test.state.path().join("src"))?;
    std::fs::write(
        test.state.path().join("src/change.rs"),
        "pub fn apply_change() {}\n",
    )?;
    client.release(session, "before").await?;
    client.wait(session, "after").await?;
    let pending = store.load_plan(&plan.id)?.context("missing amendment")?;
    assert_eq!(
        (pending.model_revision, pending.accepted_revision),
        (2, Some(1))
    );
    if failed {
        client.release(session, "after").await?;
        loop {
            let history = store.list_exchange(session)?;
            if history.last().is_some_and(|last| last.is_finished()) {
                assert_eq!(history.last().unwrap().state(), ExchangeState::Failed);
                break;
            }
            tokio::task::yield_now().await;
        }
        assert_eq!(
            store.load_plan(&plan.id)?.unwrap().accepted_revision,
            Some(1)
        );
        client
            .rpc(owner, SessionCommand::clear("clear-failed-amendment"))
            .await?;
        return test.shutdown().await;
    }
    let hold = client.hold(session).await?;
    // The amendment is held, so any buffered idle event belongs to the initial plan.
    client.discard_buffered_notifications();
    client.release(session, "after").await?;
    if !automatic {
        client.wait_for_idle_event().await?;
        let mut history = store.list_exchange(session)?;
        assert_eq!(history.len(), 2);
        let review = history.pop().unwrap();
        assert_eq!(review.state(), ExchangeState::Complete);
        if matches!(decision, Decision::Paused) {
            client.rpc(owner, SessionCommand::pause("pause")).await?;
        }
        if matches!(decision, Decision::Rejected) {
            client
                .rpc(
                    owner,
                    forge_harness::protocol::plan::CancelPlan {
                        plan_id: plan.id.clone(),
                        digest: pending.review_digest.clone(),
                    },
                )
                .await?;
        } else {
            client
                .rpc(
                    owner,
                    SessionCommand::execute(
                        "accept-amendment",
                        ExecuteSelection::for_plan(&pending),
                    ),
                )
                .await?;
        }
        client.wait(session, &hold).await?;
        let history = store.list_exchange(session)?;
        assert_eq!(history.len(), 3);
        assert_eq!(history[1].id, review.id);
        assert_eq!(history[1].turn.len(), review.turn.len());
    } else {
        while !store.list_exchange(session)?[1].is_finished() {
            tokio::task::yield_now().await;
        }
        assert_eq!(store.load_plan(&plan.id)?.unwrap().accepted_revision, Some(2));
        client.wait(session, &hold).await?;
    }
    let expected = if matches!(decision, Decision::Rejected) {
        1
    } else {
        2
    };
    assert_eq!(store.list_plan_execution(session)?[0].revision, expected);
    client.provider(session).cancel_hold(&hold).await?;
    test.shutdown().await
}

#[tokio::test]
async fn resubmission_refreshes_changed_sources_without_reviving_deleted_proposals() -> Result<()> {
    let mut test = Test::new().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let client = &mut test.client;
    let source = test.state.path().join("existing.rs");
    let config = test.state.path().join("settings.toml");
    let obsolete = test.state.path().join("obsolete.rs");
    std::fs::write(&source, "pub fn existing() { configure_color(); }\n")?;
    std::fs::write(&config, "size = 1\n")?;
    std::fs::write(&obsolete, "pub fn obsolete() {}\n")?;
    let submit = step::submit_plan(&plan.id, None);
    client
        .provider(session)
        .turn([
            step::capture_plan_file("existing.rs"),
            step::capture_plan_file("settings.toml"),
            step::capture_plan_file("obsolete.rs"),
            step::barrier("captured"),
            submit.clone(),
            submit,
        ])
        .await?;
    client
        .rpc(
            Some(session),
            SessionCommand::request_changes(
                "revise",
                PlanReviewRequest::comment(&plan, "Resubmit the draft."),
            ),
        )
        .await?;
    client.wait(session, "captured").await?;
    let proposals = plan_workspace(&test.state, session)
        .join(&plan.id)
        .join("files");
    let proposed = "/// Existing callable.\npub fn existing();\n/// Add a callable.\npub fn added();\nAlgorithm\n  return true\n";
    std::fs::write(proposals.join("existing.rs"), proposed)?;
    std::fs::write(&source, "pub fn existing() {}\n")?;
    std::fs::remove_file(proposals.join("settings.toml"))?;
    std::fs::write(&config, "size = 2\n")?;
    std::fs::remove_file(proposals.join("obsolete.rs"))?;
    std::fs::remove_file(obsolete)?;
    // The capture barrier keeps the revision turn active while we discard the first
    // turn's idle notice. Wait for the owner to settle the revision without polling history.
    client.discard_buffered_notifications();
    client.release(session, "captured").await?;
    client.wait_for_idle_event().await?;
    let exchanges = test.store.list_exchange(session)?;
    assert_eq!(exchanges.len(), 2);
    assert!(exchanges.iter().all(|exchange| exchange.is_finished()));
    let files = PlanFileStore::new(test.state.path().join("data"), test.state.path())?;
    let design = files
        .read_submitted_document(session, &plan.id, 2)?
        .design
        .context("missing declaration design")?;
    assert_eq!(design.proposed_source["existing.rs"], proposed);
    assert!(!proposals.join("settings.toml").exists());
    assert!(!design.proposed_source.contains_key("settings.toml"));
    assert!(!design.baseline.contains_key("obsolete.rs"));
    let text = client.transcript(session).await?;
    for expected in [
        "Draft not submitted",
        "-size = 1",
        "+size = 2",
        "resubmit it as is",
    ] {
        assert!(text.contains(expected), "missing {expected}: {text}");
    }
    test.shutdown().await
}

#[tokio::test]
async fn manual_acceptance_requests_revision_for_a_saved_comment() -> Result<()> {
    check_commented_acceptance(false).await
}

#[tokio::test]
async fn automatic_acceptance_requests_revision_for_a_saved_comment() -> Result<()> {
    check_commented_acceptance(true).await
}

async fn check_commented_acceptance(automatic: bool) -> Result<()> {
    let mut test = Test::new().await?;
    let plan = submit_plan(&mut test).await?;
    super::super::plan_review::save_comment(&test, &plan, "Rename the callable to compute_total")
        .await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    if automatic {
        client
            .rpc(
                Some(session),
                SessionCommand::automatic_acceptance("auto", true),
            )
            .await?;
    }
    let hold = client.hold(session).await?;
    accept(client, session, &plan).await?;
    let revision = client.wait(session, &hold).await?;
    assert!(revision.contains("compute_total"), "{revision}");
    assert!(store.list_plan_execution(session)?.is_empty());
    assert_eq!(store.load_plan(&plan.id)?.unwrap().accepted_revision, None);
    client.provider(session).cancel_hold(&hold).await?;
    test.shutdown().await
}

#[tokio::test]
async fn undo_preserves_a_review_until_the_plan_start_is_removed() -> Result<()> {
    let mut test = Test::new().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    client
        .provider(session)
        .respond("The callable applies changes.")
        .await?;
    client
        .submit(session, "discuss", "Explain the proposed callable.")
        .await?;
    let history = settled(store, session, 2).await?;
    super::super::history::undo(client, session, &history[1].id, &history[1].id).await?;
    assert_eq!(
        store.load_plan(&plan.id)?.unwrap().state,
        PlanState::AwaitingReview
    );
    assert_eq!(
        active_status(&client.state(session).await?)?,
        TaskStatus::Waiting
    );
    let hold = client.hold(session).await?;
    accept(client, session, &plan).await?;
    client.wait(session, &hold).await?;
    client.cancel_turn(session).await?;
    let history = store.list_exchange(session)?;
    super::super::history::undo(client, session, &history[0].id, &history.last().unwrap().id)
        .await?;
    let state = client.state(session).await?;
    assert!(state.artifact.iter().all(|entry| entry.id != plan.id));
    test.shutdown().await
}

#[tokio::test]
async fn compaction_restarts_revision_in_the_original_exchange() -> Result<()> {
    restart_plan_turn(true).await
}

#[tokio::test]
async fn effort_change_restarts_implementation_in_the_original_exchange() -> Result<()> {
    restart_plan_turn(false).await
}

async fn restart_plan_turn(revision: bool) -> Result<()> {
    let mut test = Test::new().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    let before = client.hold(session).await?;
    let owner = Some(session.as_str());
    let feedback = "Name the leftover rule in the summary.";
    if revision {
        client
            .rpc(
                owner,
                SessionCommand::request_changes(
                    "revise",
                    PlanReviewRequest::comment(&plan, feedback),
                ),
            )
            .await?;
    } else {
        accept(client, session, &plan).await?;
    }
    client.wait(session, &before).await?;
    let original = store.list_exchange(session)?.pop().unwrap();
    let after = client.hold(session).await?;
    if revision {
        client
            .rpc(
                owner,
                forge_harness::protocol::input::ContextCommand::Compact {
                    operation_id: "compact".into(),
                },
            )
            .await?;
    } else {
        client
            .rpc(owner, ConfigureSession::default().effort("high")?)
            .await?;
    }
    let resumed = client.wait(session, &after).await?;
    client.cancel_turn(session).await?;
    let current = store.list_exchange(session)?.pop().unwrap();
    assert_eq!(current.id, original.id);
    assert_eq!(current.turn.len(), 2);
    if revision {
        assert!(resumed.contains(feedback), "{resumed}");
    } else {
        assert_eq!(client.state(session).await?.session.effort, "high");
    }
    test.shutdown().await
}

#[tokio::test]
async fn undoing_a_check_selection_does_not_revise_the_accepted_contract() -> Result<()> {
    let mut test = Test::new().checks(["build"]).await?;
    let mut plan = submit_plan(&mut test).await?;
    use forge_protocol::checks::{Invocation, Operation, Selector};
    let build = Invocation {
        check: "build".into(),
        operation: Operation::Run,
        select: Selector::All,
    };
    for invocations in [vec![build], Vec::new()] {
        test.client
            .rpc(
                Some(&test.session),
                forge_harness::protocol::plan::UpdatePlanChecks {
                    plan_id: plan.id.clone(),
                    digest: plan.review_digest.clone(),
                    expected_version: plan.document_version,
                    invocations,
                },
            )
            .await?;
        plan = test
            .store
            .load_plan(&plan.id)?
            .context("review disappeared")?;
    }
    let hold = test.client.hold(&test.session).await?;
    accept(&mut test.client, &test.session, &plan).await?;
    test.client.wait(&test.session, &hold).await?;
    assert_eq!(
        test.store.load_plan(&plan.id)?.unwrap().accepted_revision,
        Some(1)
    );
    test.provider().cancel_hold(&hold).await?;
    test.shutdown().await
}
