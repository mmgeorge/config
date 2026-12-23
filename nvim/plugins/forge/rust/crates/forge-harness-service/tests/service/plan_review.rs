//! Exercise review admission and persisted progress through the production service router.

use super::settled;
use forge_harness::error::{Context, Result};
use forge_harness::protocol::SessionCommand;
use forge_harness::protocol::plan::{ExecuteSelection, PlanReviewRequest};
use forge_harness::{
    session::ExchangeState,
    session::planning::{PlanRecord, PlanState},
};

const PLAN_REQUEST: &str = "Add an isolated callable\nKeep the rounding rule.";

pub(super) async fn submit_plan(test: &mut forge_test::SessionFixture) -> Result<PlanRecord> {
    submit_plan_for(&mut test.client, &test.session, &test.store).await
}

async fn submit_plan_for(
    client: &mut super::Client,
    session: &str,
    store: &forge_harness::history::SqliteStore,
) -> Result<PlanRecord> {
    client
        .rpc(Some(session), SessionCommand::plan("plan-1", PLAN_REQUEST))
        .await?;
    settled(store, session, 1).await?;
    let plan = store
        .list_plan(session)?
        .pop()
        .context("missing submitted plan")?;
    assert_eq!(plan.state, PlanState::AwaitingReview);
    Ok(plan)
}

#[tokio::test]
async fn plan_submission_preserves_cargo_check_scopes() -> Result<()> {
    let state = forge_test::TestState::new()?;
    std::fs::create_dir_all(state.path().join(".forge"))?;
    std::fs::write(
        state.path().join(".forge/checks.toml"),
        "[[checks]]\nname = 'build'\nbuiltin = 'rust-build'\n\
         [[checks]]\nname = 'lint'\nbuiltin = 'rust-clippy'\n\
         [[checks]]\nname = 'typecheck'\nbuiltin = 'rust-check'\n",
    )?;
    let mut test = forge_test::SessionFixture::builder()
        .state(state)
        .open()
        .await?;
    submit_plan(&mut test).await?;
    test.shutdown().await
}

#[tokio::test]
async fn refused_review_commands_leave_the_submitted_revision_intact() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let plan = submit_plan(&mut test).await?;
    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    let owner = Some(session.as_str());
    let empty = client
        .rpc_response(
            owner,
            SessionCommand::request_changes(
                "empty-change",
                PlanReviewRequest::comment(&plan, "  "),
            ),
        )
        .await?;
    assert_eq!(
        empty.error().context("accepted an empty change")?.code,
        "plan_revision_empty"
    );
    let resume = client
        .rpc_response(owner, SessionCommand::resume("resume"))
        .await?;
    assert!(
        resume
            .error()
            .context("unexpected resume")?
            .message
            .contains("nothing to resume"),
        "{resume:?}"
    );

    assert_eq!(
        store.load_plan(&plan.id)?.unwrap().user_revision,
        plan.user_revision
    );
    assert_eq!(store.list_exchange(session)?.len(), 1);
    test.shutdown().await
}

#[tokio::test]
async fn stale_acceptance_reports_changed_paths_without_revising_the_plan() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let plan = submit_plan(&mut test).await?;
    let owner = Some(test.session.as_str());
    let client = &mut test.client;
    let selection = forge_harness::protocol::plan::PlanFreshness {
        plan_id: plan.id.clone(),
        digest: plan.review_digest.clone().context("missing digest")?,
    };
    let fresh = client.rpc(owner, selection.clone()).await?;
    assert!(fresh.paths.is_empty());
    std::fs::create_dir(test.state.path().join("src"))?;
    std::fs::write(
        test.state.path().join("src/change.rs"),
        "pub fn existing() {}\n",
    )?;
    let stale = client.rpc(owner, selection.clone()).await?;
    let paths = ["src/change.rs"];
    assert_eq!(stale.paths, paths);
    let refused = client
        .rpc_response(owner, ExecuteSelection::for_plan(&plan))
        .await?;
    let error = refused.error().context("accepted a stale plan")?;
    assert_eq!(error.code, "plan_stale");
    let stale: forge_harness::protocol::plan::StalePaths =
        error.details()?.context("missing stale paths")?;
    assert_eq!(stale.paths[0], paths[0]);
    let current = test
        .store
        .load_plan(&plan.id)?
        .context("plan disappeared")?;
    assert_eq!(current.state, PlanState::AwaitingReview);
    assert_eq!(current.user_revision, plan.user_revision);
    assert!(current.review_questions().is_none());
    assert_eq!(test.store.list_exchange(&test.session)?.len(), 1);
    test.shutdown().await
}

/// Preserve slash spellings as ordinary prompt text on direct and queued submissions.
#[tokio::test]
async fn raw_task_slash_text_is_delivered_as_prompts() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;

    let session = &test.session;
    let store = &test.store;
    let client = &mut test.client;
    let direct = "/plan Add a loyalty points field";
    let queued = "/goal Inspect the loyalty points field";
    client
        .rpc(
            Some(session),
            forge_harness::protocol::input::SubmitPrompt::identified("prompt-2", direct)?,
        )
        .await?;
    client.queue(session, "queued-slash-text", queued).await?;
    let exchanges = settled(store, session, 2).await?;
    for text in [direct, queued] {
        assert!(
            exchanges
                .iter()
                .any(|exchange| exchange.prompt == text
                    && exchange.state() == ExchangeState::Complete),
            "{text}"
        );
    }
    assert!(store.list_plan(session)?.is_empty());
    test.shutdown().await
}

async fn exhaust_revision(
    test: &mut forge_test::SessionFixture,
    plan: &PlanRecord,
) -> Result<PlanRecord> {
    let budget = &plan.generation.budget;
    for _ in 0..budget
        .max_turn_count
        .min(u32::from(budget.max_consecutive_no_progress))
    {
        test.provider().respond("No changes needed.").await?;
    }
    test.client
        .rpc(
            Some(&test.session),
            SessionCommand::request_changes(
                "revise",
                PlanReviewRequest::comment(plan, "Rename the callable"),
            ),
        )
        .await?;
    loop {
        let current = test
            .store
            .load_plan(&plan.id)?
            .context("plan disappeared")?;
        if current.user_revision > plan.user_revision && current.state == PlanState::AwaitingReview
        {
            return Ok(current);
        }
        // Drain session publications while the revision consumes its continuation budget.
        test.client.state(&test.session).await?;
    }
}

#[tokio::test]
async fn abandoned_revision_preserves_the_draft_and_saved_comments() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder()
        .goal_max_turns(1)
        .open()
        .await?;
    let plan = submit_plan(&mut test).await?;
    let working = std::path::Path::new(&plan.working_path).with_file_name("working.json");
    let working_digest = forge_plan::digest(&std::fs::read(&working)?);
    save_comment(&test, &plan, "Rename the callable").await?;
    let current = exhaust_revision(&mut test, &plan).await?;
    assert_eq!(current.model_revision, plan.model_revision);
    assert_eq!(current.review_digest, plan.review_digest);
    assert_eq!(
        forge_plan::digest(&std::fs::read(&working)?),
        working_digest
    );
    let reopened = open_review(&test, &current, "recovered", None).await?;
    assert_eq!(reopened.annotation.len(), 1);
    assert_eq!(reopened.annotation[0].source.body, "Rename the callable");

    test.shutdown().await
}

#[tokio::test]
async fn abandoned_revision_owns_a_separate_exchange_from_the_discussion() -> Result<()> {
    use forge_harness::{session::ExchangeOpening, session::planning::PlanLifecycleKind};
    let mut test = forge_test::SessionFixture::builder()
        .goal_max_turns(1)
        .open()
        .await?;
    let plan = submit_plan(&mut test).await?;
    let rows = test
        .client
        .rpc(
            Some(&test.session),
            forge_harness::protocol::history::ListExchanges {},
        )
        .await?;
    assert_eq!(rows[0].task_command, Some(format!("/plan {PLAN_REQUEST}")));
    use tokio::time::{Duration, timeout};
    let guard = Duration::from_secs(2);
    test.provider()
        .respond("The callable rounds the total.")
        .await?;
    let previous = timeout(guard, test.chat("Explain the proposed callable."))
        .await
        .context("discussion did not settle")??;
    assert_eq!(previous.state(), ExchangeState::Complete);
    timeout(guard, exhaust_revision(&mut test, &plan))
        .await
        .context("revision did not return to review")??;
    let exchanges = test.store.list_exchange(&test.session)?;
    let reloaded = exchanges
        .iter()
        .find(|exchange| exchange.id == previous.id)
        .context("discussion disappeared")?;
    assert_eq!(reloaded.turn.len(), previous.turn.len());
    assert_eq!(reloaded.state(), previous.state());
    assert_eq!(reloaded.completed_at_ms(), previous.completed_at_ms());
    let revision = exchanges
        .iter()
        .find(|exchange| exchange.ordinal == previous.ordinal + 1)
        .context("the revision did not start its own exchange")?;
    assert_eq!(
        revision.opening,
        ExchangeOpening::task_continuation("Revision requested")
    );
    let events = test.store.list_plan_lifecycle(&test.session)?;
    assert_eq!(
        events
            .iter()
            .filter(|record| record.kind == PlanLifecycleKind::RevisionStopped)
            .count(),
        1
    );
    let anchor = events
        .iter()
        .find(|record| record.kind == PlanLifecycleKind::ChangesRequested)
        .and_then(|record| record.anchor.as_ref())
        .context("revision request has no exchange")?;
    assert_eq!(anchor.exchange_id, revision.id);
    assert_eq!(anchor.node_count, 0);
    test.shutdown().await
}

use forge_buffer::{
    identity::{DocumentId, InputSequence, ViewId},
    input::DocumentInput,
    patch::BufferSnapshot,
};
use forge_harness::session::presentation::session::PresentationRequest;

/// Save a real review comment against the currently displayed draft.
pub(super) async fn save_comment(
    test: &forge_test::SessionFixture,
    plan: &PlanRecord,
    body: &str,
) -> Result<()> {
    use forge_harness::session::planning::{PlanAnnotationInput, ReviewAnnotation};
    let opened = open_review(test, plan, "comments", None).await?;
    test.client
        .service
        .document(
            Some(test.session.clone()),
            PresentationRequest::PlanSaveAnnotations {
                saved_source_digest: opened.saved_source_digest().to_owned(),
                document: opened.snapshot.document,
                annotation: vec![ReviewAnnotation {
                    id: "comment-1".into(),
                    parent_id: None,
                    source: PlanAnnotationInput {
                        start_line: 1,
                        end_line: 1,
                        body: body.into(),
                        thread_context: None,
                        review: None,
                        diff: None,
                        attachments: Vec::new(),
                    },
                    attachments: Vec::new(),
                    anchor: None,
                }],
            },
        )
        .await?;
    Ok(())
}

async fn open_review(
    test: &forge_test::SessionFixture,
    plan: &PlanRecord,
    name: &str,
    revision: Option<u32>,
) -> Result<forge_harness::harness::sessions::OpenedReview> {
    let open = PresentationRequest::PlanOpen {
        document: DocumentId(name.into()),
        view: ViewId("plan".into()),
        plan_id: plan.id.clone(),
        digest: plan.review_digest.clone().unwrap(),
        revision,
        width: Default::default(),
        expanded_files: if revision.is_some() {
            [format!(
                "plan:design:file:{}",
                forge_plan::digest(b"src/change.rs")
            )]
            .into()
        } else {
            Default::default()
        },
        focused_annotation: None,
        saved_source_digest: None,
    };

    let client = &test.client;
    let opened = client
        .service
        .document(Some(test.session.clone()), open)
        .await?;
    opened
        .into_review()?
        .into_opened()
        .context("missing opened review")
}

fn file_heading(snapshot: &BufferSnapshot, viewed: bool) -> &forge_buffer::block::BufferBlock {
    let boundary = snapshot
        .block
        .iter()
        .position(|block| block.id.0 == "plan:section:changes:viewed")
        .expect("missing Viewed Changes");
    let (index, file) = snapshot
        .block
        .iter()
        .enumerate()
        .find(|(_, block)| block.id.0.starts_with("plan:design:file:"))
        .expect("missing changed file");
    assert_eq!(index > boundary, viewed);
    assert!(file.text.row(0).unwrap().ends_with(" +1"));
    file
}

async fn mark_file(
    test: &forge_test::SessionFixture,
    snapshot: &BufferSnapshot,
    heading: &forge_buffer::block::BufferBlock,
    action: &str,
) -> Result<()> {
    let target = &heading.metadata.target[0];
    let input = DocumentInput {
        document: snapshot.document.clone(),
        view: ViewId("plan".into()),
        revision: snapshot.revision,
        sequence: InputSequence(1),
        action: action.into(),
        block: heading.id.clone(),
        position: target.range.start,
        target: Some(target.id.clone()),
    };
    let client = &test.client;
    client
        .service
        .document(
            Some(test.session.clone()),
            PresentationRequest::PlanAction {
                input,
                selected_blocks: None,
            },
        )
        .await?;
    client
        .service
        .document(
            Some(test.session.clone()),
            PresentationRequest::PlanClose {
                document: snapshot.document.clone(),
            },
        )
        .await?;
    Ok(())
}

#[tokio::test]
async fn old_review_markers_do_not_prevent_reopening_or_saving_new_progress() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let plan = submit_plan(&mut test).await?;
    let session = test.session.clone();
    let working = std::path::Path::new(&plan.working_path).with_file_name("working.json");
    let digest = forge_plan::digest(&std::fs::read(&working)?);
    let legacy = working.with_file_name(format!("review-viewed-{digest}.json"));
    let previous = serde_json::to_vec(&[format!(
        "plan:design:file:{}",
        forge_plan::digest(b"src/change.rs")
    )])?;
    std::fs::write(&legacy, &previous)?;

    let first = open_review(&test, &plan, "first", None).await?.snapshot;
    mark_file(&test, &first, file_heading(&first, false), "viewed").await?;
    let state = test.state.clone();
    test.shutdown().await?;

    let test = forge_test::SessionFixture::builder()
        .state(state)
        .resume(session)
        .open()
        .await?;
    let history = open_review(&test, &plan, "history", Some(1))
        .await?
        .snapshot;
    assert!(
        history
            .block
            .iter()
            .filter_map(|block| block.text.row(0))
            .any(|text| text.starts_with("@@ +") && text.split_whitespace().count() == 3)
    );
    mark_file(&test, &history, file_heading(&history, true), "unviewed").await?;
    let reopened = open_review(&test, &plan, "reopened", None).await?.snapshot;
    file_heading(&reopened, false);
    assert_eq!(std::fs::read(legacy)?, previous);
    assert_eq!(
        test.store.list_session(None)?.len(),
        1,
        "review forked the conversation"
    );
    test.shutdown().await
}

/// A settings refresh under Deny must keep the amendment writable outside the repository.
#[tokio::test]
async fn amendment_write_survives_settings_refresh_under_deny() -> Result<()> {
    use forge_harness::settings::{SettingScope, SettingsStore};
    use forge_test::provider::step::{submit_plan as submit_draft, write_file};

    let storage = tempfile::tempdir()?;
    let root = tempfile::tempdir()?;
    forge_test::checks::empty_config(&root)?;
    let mut options = super::initialize(&root)?;
    options.data_root = storage.path().display().to_string();
    let host = super::service();
    let mut client = super::Client::new(&host);
    let (session, store) = client.open_with(options).await?;
    let plan = submit_plan_for(&mut client, &session, &store).await?;

    // Change the persisted session layer while the live session still has its old revision.
    let saved = store.load_session(&session)?.context("missing session")?;
    let mut settings = SettingsStore::open(storage.path())?;
    let revision = settings.get(&saved.workspace, &session, "mock")?.revision;
    let mut layer = settings.layer_settings(SettingScope::Session, &saved.workspace, &session)?;
    layer.access = Some(saved.access);
    settings.update(
        revision,
        SettingScope::Session,
        &saved.workspace,
        &session,
        &layer,
    )?;

    let source = root.path().join("src/change.rs");
    let amendment = forge_harness::history::state::directory(storage.path())
        .join("plan-workspaces")
        .join(&session)
        .join("amendments/1")
        .join(&plan.id)
        .join("files/src/change.rs");
    let declaration = "/// Apply the requested behavior.\npub fn apply_change();\n";
    client
        .provider(&session)
        .turn([
            write_file(&source, "pub fn apply_change() {}\n"),
            write_file(&amendment, declaration),
            submit_draft(&plan.id, Some("Rename the callable.")),
        ])
        .await?;
    client
        .rpc(
            Some(&session),
            ExecuteSelection {
                approval_mode: Some(forge_harness::session::ApprovalMode::Deny),
                plan_compact: Some(false),
                ..ExecuteSelection::for_plan(&plan)
            },
        )
        .await?;
    settled(&store, &session, 2).await?;
    assert_eq!(std::fs::read_to_string(amendment)?, declaration);
    assert_eq!(
        std::fs::read_to_string(source)?,
        "pub fn apply_change() {}\n"
    );
    let submitted = store.load_plan(&plan.id)?.context("missing plan")?;
    assert_eq!(submitted.model_revision, 2);
    host.sessions
        .shutdown(std::time::Duration::from_secs(5))
        .await
}
