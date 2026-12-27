use super::super::plan_review::submit_plan;
use super::*;
use forge_buffer::{
    block::TextPosition,
    identity::{InputSequence, ViewId},
    input::DocumentInput,
};
use forge_harness::plan::{PlanFileStore, PlanRecord, PlanState};
use forge_harness::protocol::configuration::{PermissionChange, SetPermission};
use forge_harness::protocol::plan::{ExecuteSelection, PlanReviewRequest};
use forge_harness::session::timeline::ViewRequest;
use forge_harness::task::TaskStatus;
use forge_protocol::message::Response;
use forge_provider_api::{ProviderErrorKind, testing::TestPromptTerminal};
use forge_test::protocol::plan::{plan_acceptance, plan_comment};
use forge_test::protocol::settings::ConfigureSession;
use forge_test::protocol::task::TaskCommand;
use forge_test::provider::step;
use serde::Deserialize;

fn active_status(state: &forge_test::protocol::input::ActiveState) -> Result<TaskStatus> {
    state.task_status().context("missing planning task")
}

fn plan_workspace(state: &forge_test::TestState, session: &str) -> std::path::PathBuf {
    forge_history::state::directory(&state.path().join("data"))
        .join("plan-workspaces")
        .join(session)
}

#[tokio::test]
async fn plan_draft_edits_have_a_fold_live_and_after_reopening_history() -> Result<()> {
    use super::super::transcript::{Transcript, text};

    let mut test = SessionFixture::builder().open().await?;
    let plan = submit_plan(&mut test).await?;
    let session = test.session.clone();
    let state = test.state.clone();
    let path = plan_workspace(&state, &session)
        .join(&plan.id)
        .join("docs/overview.md");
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
            TaskCommand::request_changes("edit-draft", plan_comment(&plan, "Record the revision.")),
        )
        .await?;
    test.client.wait(&session, "draft-written").await?;
    let frame = loop {
        let frame = live.snapshot().await?;
        if text(&frame).matches(heading).count() > previous_fold_count {
            break frame;
        }
        tokio::task::yield_now().await;
    };
    let plan_fold = frame
        .block
        .iter()
        .rev()
        .filter_map(|block| block.metadata.node.as_ref())
        .find(|node| node.id.0.ends_with(":results:plan-edits"))
        .context("missing live plan edits")?;
    let opened = live.expand(&frame, 1, |node| node.id == plan_fold.id).await;
    let expanded = live.snapshot().await;
    test.client.release(&session, "draft-written").await?;
    opened?;
    let expanded = text(&expanded?);
    assert!(
        expanded.contains("<session>/docs/overview.md"),
        "{expanded}"
    );
    let revision = &settled(&test.store, &session, 2).await?[1].id;
    let fold = format!("{revision}:results:plan-edits");
    test.shutdown().await?;

    let resumed = SessionFixture::builder()
        .state(state)
        .resume(session)
        .open()
        .await?;
    let transcript = Transcript::open(&resumed, Default::default()).await?;
    let frame = transcript.snapshot().await?;
    assert!(text(&frame).contains(heading), "{}", text(&frame));
    transcript
        .expand(&frame, 1, |node| node.id.0 == fold)
        .await?;
    let expanded = text(&transcript.snapshot().await?);
    assert!(
        expanded.contains("<session>/docs/overview.md"),
        "{expanded}"
    );
    resumed.shutdown().await
}

async fn accept(client: &mut Client, session: &str, plan: &PlanRecord) -> Result<()> {
    client
        .rpc(
            Some(session),
            ExecuteSelection {
                approval_mode: Some(forge_harness::session::ApprovalMode::Allow),
                ..plan_acceptance(plan)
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
        AnswerPlanQuestion, ContinueQuestion, PlanQuestionTarget,
    };
    let target = PlanQuestionTarget {
        id: plan.id.clone(),
        set_id: questions.question_set.id.clone(),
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
                operation_id: "continue".into(),
                target,
            },
        )
        .await
}

#[tokio::test]
async fn a_failed_closing_checkpoint_does_not_stall_plan_implementation() -> Result<()> {
    let workspace = forge_test_support::git_repository();
    let data = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let mut options = initialize(&data)?;
    options.workspace = workspace.path().to_string_lossy().into_owned();
    forge_test::checks::empty_config(&workspace)?;
    let (id, store) = client.open_with(options).await?;
    let session = &id;
    let plan = super::super::plan_review::submit_plan_for(&mut client, session, &store).await?;
    // A fifth unchanged exchange would stall implementation. A failed capture leaves progress unknown.
    for _ in 0..4 {
        client
            .provider(session)
            .respond("Reviewed the outline")
            .await?;
    }
    client
        .provider(session)
        .turn([
            step::barrier("closing"),
            step::response("Revised the outline"),
        ])
        .await?;
    accept(&mut client, session, &plan).await?;
    client.wait(session, "closing").await?;
    std::fs::write(workspace.path().join("outline.txt"), "Opening scene\n")?;
    let failure =
        forge_test::storage::WriteFailure::ClosingCheckpoint.install(data.path().join("data"))?;
    let next = client.hold(session).await?;
    client.release(session, "closing").await?;
    loop {
        let exchanges = store.list_exchange(session)?;
        if let Some(closed) = exchanges.get(5).filter(|item| item.is_finished()) {
            assert!(closed.checkpoint_before.is_some() && closed.checkpoint_after.is_none());
            assert!(
                closed
                    .finalization_error
                    .as_deref()
                    .is_some_and(|error| error.contains("test refused closing checkpoint"))
            );
            break;
        }
        tokio::task::yield_now().await;
    }
    failure.restore()?;
    assert_eq!(
        active_status(&client.state(session).await?)?,
        TaskStatus::Running
    );
    client.provider(session).cancel_hold(&next).await?;
    host.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn a_stale_acceptance_reports_the_conflict_and_withdraws_questions() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    client.rpc(Some(session), plan_acceptance(&plan)).await?;
    let pending = store.load_plan(&plan.id)?.context("missing plan")?;
    let questions = pending
        .review_questions()
        .context("missing acceptance questions")?;
    let response = client
        .rpc_response(Some(session), TaskCommand::resume("resume"))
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
    let mut test = SessionFixture::builder().open().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    let session_id = Some(session.as_str());
    let pause = TaskCommand::pause("pause");
    let resume = TaskCommand::resume("resume");
    if before {
        client.rpc(session_id, pause.clone()).await?;
    }
    client.rpc(session_id, plan_acceptance(&plan)).await?;
    if before {
        assert_eq!(
            active_status(&client.state(session).await?)?,
            TaskStatus::Paused
        );
        client.rpc(session_id, resume.clone()).await?;
    } else {
        client.rpc(session_id, pause).await?;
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
        client.rpc(session_id, resume).await?;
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
        .outcome([], TestPromptTerminal::Failed(ProviderErrorKind::Protocol))
        .await?;
    client
        .rpc(
            Some(&session),
            TaskCommand::plan("start", "Add an isolated callable"),
        )
        .await?;
    assert_eq!(
        settled(&store, &session, 1).await?[0].state(),
        ExchangeState::Failed
    );
    client
        .rpc(Some(&session), TaskCommand::resume("retry"))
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
    host.shutdown(Duration::from_secs(5)).await?;
    let reopened = service();
    let mut options = initialize(&root)?;
    options.session_id = Some(session);
    let snapshot = forge_test::open_session(&reopened, options).await?;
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
    reopened.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn cancelled_plan_reopens_with_unsubmitted_draft_text() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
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
        .rpc(Some(session), TaskCommand::clear("clear"))
        .await?;
    assert_eq!(std::fs::read_to_string(&overview)?, draft);
    let listed = client
        .rpc(Some(session), forge_test::protocol::history::ListPlans {})
        .await?;
    assert_eq!(listed[0].id, plan.id);
    assert_eq!(listed[0].state, PlanState::Cancelled);
    let hold = client.hold(session).await?;
    client
        .rpc(Some(session), TaskCommand::fork("reopen", &plan.id))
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
async fn revision_supplies_drift_annotations_and_sources_to_the_planner() -> Result<()> {
    let root = forge_test::TestState::new()?;
    std::fs::write(root.path().join("review-source.txt"), "Selected evidence")?;
    std::fs::write(root.path().join("replacement.txt"), "Replacement evidence")?;
    let mut test = SessionFixture::builder().state(root).open().await?;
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
            review: None,
            diff: None,
        }],
        ..plan_comment(&plan, "Rename the callable")
    };
    client
        .rpc(
            Some(session),
            TaskCommand::request_changes("review-draft-revision", review),
        )
        .await?;
    let submitted = client.wait(session, &hold).await?;
    let prompt = submitted;
    for expected in [
        "Previous discussion",
        "$review-draft Revise this change",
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
async fn planner_submits_an_uncaptured_workspace_with_wildcard_exports() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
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
            TaskCommand::request_changes(
                "wildcard-revision",
                plan_comment(&plan, "Expose the bridge type."),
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
    let design = document.design;
    assert!(design.proposed_source["engine/src/lib.rs"].contains("executor::*"));
    test.shutdown().await
}

#[tokio::test]
async fn plan_references_show_the_saved_type_use_and_jump_to_its_display_column() -> Result<()> {
    use forge_harness::harness::sessions::ReviewResponse;
    use super::super::plan_review::{open_review, review_response};

    let mut test = SessionFixture::builder().open().await?;
    let plan = submit_plan(&mut test).await?;
    let file = plan_workspace(&test.state, &test.session).join(&plan.id).join("files/src/change.rs");
    test.provider().turn([
        step::write_file(file, "/// A published timetable.\npub struct Timetable;\n\n/// Find the next stop.\npub fn next_stop(\n    schedule: Timetable,\n);\n"),
        step::submit_plan(&plan.id, None),
    ]).await?;
    test.client.rpc(
        Some(&test.session),
        TaskCommand::request_changes("schedule", plan_comment(&plan, "Describe the timetable.")),
    ).await?;
    settled(&test.store, &test.session, 2).await?;
    let plan = test.store.load_plan(&plan.id)?.context("missing revised timetable")?;
    let snapshot = open_review(&test, &plan, "schedule", Some(2)).await?.snapshot;
    let definition = snapshot.block.iter()
        .find(|block| block.text.row(0).is_some_and(|line| line.contains("struct Timetable")))
        .context("missing timetable definition")?;
    let column = definition.text.row(0).unwrap().find("Timetable").unwrap();
    let mut input = DocumentInput {
        document: snapshot.document.clone(),
        view: ViewId("plan".into()),
        revision: snapshot.revision,
        sequence: InputSequence(1),
        action: "references".into(),
        block: definition.id.clone(),
        position: TextPosition { row: 0, column },
        target: Some(definition.metadata.target[0].id.clone()),
    };
    let reply = test.client.service.view(
        Some(test.session.clone()),
        ViewRequest::PlanAction { input: input.clone(), selected_blocks: None },
    ).await?;
    let ReviewResponse::ReferenceList(list) = review_response(reply)? else {
        forge_harness::error::bail!("expected timetable references")
    };
    #[derive(Deserialize)]
    struct References {
        references: Vec<Reference>,
    }
    #[derive(Deserialize)]
    struct Reference {
        id: String,
        text: String,
        text_highlight: Vec<forge_buffer::block::Decoration>,
    }
    let list: References = serde_json::from_value(serde_json::to_value(list)?)?;
    let usage = list.references.iter().find(|reference| reference.text.contains("schedule: Timetable"))
        .context("missing timetable parameter")?;
    assert!(!usage.text_highlight.is_empty());
    input.sequence = InputSequence(2);
    input.action = format!("reveal_reference:{}", usage.id);
    let reply = test.client.service.view(
        Some(test.session.clone()),
        ViewRequest::PlanAction { input, selected_blocks: None },
    ).await?;
    let ReviewResponse::ReviewAction(action) = review_response(reply)? else {
        forge_harness::error::bail!("expected a jump to the visible parameter")
    };
    #[derive(Deserialize)]
    struct Destination {
        jump: forge_buffer::block::BlockAnchor,
    }
    let Destination { jump } = serde_json::from_value(serde_json::to_value(action)?)?;
    let block = snapshot.block.iter().find(|block| block.id == jump.block).context("missing parameter row")?;
    let line = block.text.row(jump.position.row).context("missing parameter text")?;
    assert!(line[jump.position.column..].starts_with("Timetable"));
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

    let mut test = SessionFixture::builder().open().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    let session_id = Some(session.as_str());
    if automatic {
        client
            .rpc(session_id, TaskCommand::automatic_acceptance("auto", true))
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
            session_id,
            TaskCommand::request_changes("resubmit", plan_comment(&plan, "Rename the callable")),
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
                session_id,
                TaskCommand::execute(
                    "approve",
                    ExecuteSelection {
                        approval_mode: Some(forge_harness::session::ApprovalMode::Allow),
                        ..plan_acceptance(&submitted)
                    },
                ),
            )
            .await?;
    }
    client
        .rpc(
            session_id,
            SetPermission::new("approval", PermissionChange::SetApproval { mode }),
        )
        .await?;
    assert!(store.list_plan_execution(session)?.is_empty());
    let hold = client.hold(session).await?;
    client.release(session, "submitted").await?;
    if automatic {
        while !store.list_exchange(session)?[1].is_finished() {
            tokio::task::yield_now().await;
        }
        assert_eq!(
            store.load_plan(&plan.id)?.unwrap().accepted_revision,
            Some(2)
        );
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

#[tokio::test]
async fn automatic_amendment_waits_until_a_saved_comment_reaches_the_planner() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let plan = submit_plan(&mut test).await?;
    let session = test.session.clone();
    let session_id = Some(session.as_str());
    test.provider()
        .turn([
            step::barrier("before"),
            step::submit_plan(&plan.id, Some("Rename the callable.")),
        ])
        .await?;
    accept(&mut test.client, &session, &plan).await?;
    test.client.wait(&session, "before").await?;
    test.client
        .rpc(session_id, TaskCommand::automatic_acceptance("auto", true))
        .await?;
    let accepted = test
        .store
        .load_plan(&plan.id)?
        .context("missing accepted plan")?;
    super::super::plan_review::save_comment(&test, &accepted, "Round to two places").await?;
    draft_amendment(
        &test.state,
        &session,
        &plan,
        "Apply the requested behavior.",
    )?;
    // The amendment is held, so any buffered idle event belongs to the initial plan.
    test.client.discard_buffered_notifications();
    test.client.release(&session, "before").await?;
    test.client.wait_for_idle_event().await?;
    let pending = test
        .store
        .load_plan(&plan.id)?
        .context("missing amendment")?;
    assert_eq!(pending.state, PlanState::AwaitingReview);
    assert_eq!(
        (pending.model_revision, pending.accepted_revision),
        (2, Some(1))
    );

    test.provider()
        .turn([
            step::barrier("revising"),
            step::submit_plan(&plan.id, Some("Round the result.")),
        ])
        .await?;
    // Accepting a plan with a saved comment sends the comment back to the planner.
    accept(&mut test.client, &session, &pending).await?;
    let revision = test.client.wait(&session, "revising").await?;
    assert!(revision.contains("Round to two places"), "{revision}");
    draft_amendment(&test.state, &session, &plan, "Round to two places.")?;
    let hold = test.client.hold(&session).await?;
    test.client.release(&session, "revising").await?;
    test.client.wait(&session, &hold).await?;
    assert_eq!(
        test.store.load_plan(&plan.id)?.unwrap().accepted_revision,
        Some(3)
    );
    test.provider().cancel_hold(&hold).await?;
    test.shutdown().await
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

/// Edit the amendment draft and the workspace file it describes.
fn draft_amendment(
    state: &forge_test::TestState,
    session: &str,
    plan: &PlanRecord,
    behavior: &str,
) -> Result<()> {
    let draft = plan_workspace(state, session)
        .join("amendments/1")
        .join(&plan.id)
        .join("files/src/change.rs");
    std::fs::write(draft, format!("/// {behavior}\npub fn apply_change();\n"))?;
    std::fs::create_dir_all(state.path().join("src"))?;
    std::fs::write(
        state.path().join("src/change.rs"),
        "pub fn apply_change() {}\n",
    )?;
    Ok(())
}

async fn amendment(decision: Decision) -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    let session_id = Some(session.as_str());
    let failed = matches!(decision, Decision::Failed);
    let automatic = matches!(decision, Decision::Automatic | Decision::Failed);
    let terminal = if failed {
        TestPromptTerminal::Failed(ProviderErrorKind::Protocol)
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
            .rpc(session_id, TaskCommand::automatic_acceptance("auto", true))
            .await?;
    }
    draft_amendment(&test.state, session, &plan, "Apply the requested behavior.")?;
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
            .rpc(session_id, TaskCommand::clear("clear-failed-amendment"))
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
            client.rpc(session_id, TaskCommand::pause("pause")).await?;
        }
        if matches!(decision, Decision::Rejected) {
            client
                .rpc(
                    session_id,
                    forge_test::protocol::plan::CancelPlan {
                        plan_id: plan.id.clone(),
                        digest: pending.review_digest.clone(),
                    },
                )
                .await?;
        } else {
            client
                .rpc(
                    session_id,
                    TaskCommand::execute("accept-amendment", plan_acceptance(&pending)),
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
        assert_eq!(
            store.load_plan(&plan.id)?.unwrap().accepted_revision,
            Some(2)
        );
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
    let mut test = SessionFixture::builder().open().await?;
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
            TaskCommand::request_changes("revise", plan_comment(&plan, "Resubmit the draft.")),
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
    // turn's idle notice. Wait for the session to settle the revision without polling history.
    client.discard_buffered_notifications();
    client.release(session, "captured").await?;
    client.wait_for_idle_event().await?;
    let exchanges = test.store.list_exchange(session)?;
    assert_eq!(exchanges.len(), 2);
    assert!(exchanges.iter().all(|exchange| exchange.is_finished()));
    let files = PlanFileStore::new(test.state.path().join("data"), test.state.path())?;
    let design = files.read_submitted_document(session, &plan.id, 2)?.design;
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
    let mut test = SessionFixture::builder().open().await?;
    let plan = submit_plan(&mut test).await?;
    super::super::plan_review::save_comment(&test, &plan, "Rename the callable to compute_total")
        .await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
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
async fn a_running_plan_is_compared_with_the_workspace_each_time_its_review_opens() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let plan = submit_plan(&mut test).await?;
    let session = test.session.clone();
    let hold = test.client.hold(&session).await?;
    accept(&mut test.client, &session, &plan).await?;
    test.client.wait(&session, &hold).await?;
    let accepted = test.store.load_plan(&plan.id)?.context("plan missing")?;
    let missing = "Missing: src/change.rs";

    let before = open_execution_review(&test, &accepted, "before").await?;
    assert!(before.contains(missing), "{before}");
    std::fs::create_dir_all(test.state.path().join("src"))?;
    std::fs::write(
        test.state.path().join("src/change.rs"),
        "pub fn apply_change() {}\n",
    )?;
    let reopened = open_execution_review(&test, &accepted, "reopened").await?;
    assert!(!reopened.contains(missing), "{reopened}");
    assert!(reopened.contains("src/change.rs"), "{reopened}");

    let execution = test.store.list_plan_execution(&session)?;
    assert_eq!(execution[0].progress, Default::default());
    test.provider().cancel_hold(&hold).await?;
    test.shutdown().await
}

/// Open the plan's review and get the rows that describe its execution.
async fn open_execution_review(
    test: &SessionFixture,
    plan: &PlanRecord,
    name: &str,
) -> Result<String> {
    let snapshot = super::super::plan_review::open_review(test, plan, name, None)
        .await?
        .snapshot;
    let heading = snapshot
        .block
        .iter()
        .find(|block| block.id.0 == "plan:execution:heading")
        .context("the review does not describe its execution")?;
    // The section opens closed, so its rows arrive with the change that expands it.
    let expand = ViewRequest::PlanAction {
        input: DocumentInput {
            document: snapshot.document.clone(),
            view: ViewId("plan".into()),
            revision: snapshot.revision,
            sequence: InputSequence(1),
            action: "toggle_declaration".into(),
            block: heading.id.clone(),
            position: TextPosition { row: 0, column: 0 },
            target: None,
        },
        selected_blocks: None,
    };
    let expanded = test
        .client
        .service
        .view(Some(test.session.clone()), expand)
        .await?;
    Ok(serde_json::to_string(&expanded)?)
}

#[tokio::test]
async fn undo_preserves_a_review_until_the_plan_start_is_removed() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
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
    let mut test = SessionFixture::builder().open().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    let before = "indexing";
    let after = "rechecking";
    client
        .provider(session)
        .turn(held_plan_turn(before))
        .await?;
    let session_id = Some(session.as_str());
    let feedback = "Name the leftover rule in the summary.";
    if revision {
        client
            .rpc(
                session_id,
                TaskCommand::request_changes("revise", plan_comment(&plan, feedback)),
            )
            .await?;
    } else {
        accept(client, session, &plan).await?;
    }
    wait_for_plan_turn(client, session, before).await?;
    let original = store.list_exchange(session)?.pop().unwrap();
    client.provider(session).turn(held_plan_turn(after)).await?;
    if revision {
        client
            .rpc(
                session_id,
                forge_test::protocol::input::CompactContext {
                    operation_id: "compact".into(),
                },
            )
            .await?;
    } else {
        client
            .rpc(session_id, ConfigureSession::default().effort("high"))
            .await?;
    }
    let resumed = wait_for_plan_turn(client, session, after).await?;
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

fn held_plan_turn(progress: &str) -> [forge_provider_api::testing::TestPromptStep; 2] {
    use forge_provider_api::testing::{TestMessageContent, TestPromptStep};
    [
        TestPromptStep::Message {
            content: TestMessageContent::Reasoning(forge_provider_api::ReasoningKind::Summary),
            text: progress.to_owned(),
        },
        step::barrier(progress),
    ]
}

/// Wait for the session to apply the turn start before Stop can interrupt it.
async fn wait_for_plan_turn(client: &mut Client, session: &str, progress: &str) -> Result<String> {
    use forge_harness::protocol::input::SessionStatus;
    let prompt = client.wait(session, progress).await?;
    loop {
        if let SessionStatus::Working {
            reasoning_summary: Some(summary),
            ..
        } = client.state(session).await?.status
            && summary == progress
        {
            return Ok(prompt);
        }
        tokio::task::yield_now().await;
    }
}

#[tokio::test]
async fn undoing_a_check_selection_does_not_revise_the_accepted_contract() -> Result<()> {
    let mut test = SessionFixture::builder().checks(["build"]).open().await?;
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

#[tokio::test]
async fn an_accepted_plan_can_start_again_after_its_task_is_cleared() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    let hold = client.hold(session).await?;
    client
        .rpc(Some(session), TaskCommand::execute("first", allowed(&plan)))
        .await?;
    client.wait(session, &hold).await?;
    client.provider(session).cancel_hold(&hold).await?;
    client.cancel_turn(session).await?;
    client
        .rpc(Some(session), TaskCommand::clear("clear"))
        .await?;
    assert!(client.state(session).await?.session.active_task.is_none());

    let hold = client.hold(session).await?;
    client
        .rpc(
            Some(session),
            TaskCommand::execute("second", allowed(&plan)),
        )
        .await?;
    client.wait(session, &hold).await?;
    assert_eq!(store.list_plan_execution(session)?.len(), 2);
    client.provider(session).cancel_hold(&hold).await?;
    test.shutdown().await
}

#[tokio::test]
async fn repeating_an_acceptance_after_a_restart_keeps_its_execution() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    client
        .rpc(
            Some(&session),
            TaskCommand::plan("start", "Add an isolated callable"),
        )
        .await?;
    settled(&store, &session, 1).await?;
    let plan = store.list_plan(&session)?.pop().context("lost plan")?;
    let hold = client.hold(&session).await?;
    client
        .rpc(
            Some(&session),
            TaskCommand::execute("first", allowed(&plan)),
        )
        .await?;
    client.wait(&session, &hold).await?;
    client.provider(&session).cancel_hold(&hold).await?;
    client.cancel_turn(&session).await?;
    host.shutdown(Duration::from_secs(5)).await?;

    let reopened = service();
    let mut options = initialize(&root)?;
    options.session_id = Some(session.clone());
    forge_test::open_session(&reopened, options)
        .await?
        .decode_result::<forge_harness::protocol::session::SessionSnapshot>()?
        .context("failed to reopen")?;
    let mut client = Client::new(&reopened);
    client
        .rpc(
            Some(&session),
            TaskCommand::execute("again", allowed(&plan)),
        )
        .await?;
    assert_eq!(store.list_plan_execution(&session)?.len(), 1);
    reopened.shutdown(Duration::from_secs(5)).await
}

/// Accept the reviewed revision without opening its approval question.
fn allowed(plan: &PlanRecord) -> ExecuteSelection {
    ExecuteSelection {
        approval_mode: Some(forge_harness::session::ApprovalMode::Allow),
        ..plan_acceptance(plan)
    }
}
