//! Exercise review admission and persisted progress through the production service router.

use super::{Client, initialize, service, settled};
use anyhow::{Context, Result};
use forge_harness::{
    exchange::ExchangeState,
    plan::{PlanRecord, PlanState},
    session::SessionStore,
    storage::SqliteStore,
};
use serde_json::json;
use std::time::Duration;

async fn open(root: &tempfile::TempDir, client: &Client<'_>) -> Result<(String, SqliteStore)> {
    let options = initialize(root)?;
    let opened = client.service.open_session(1, options.clone()).await?;
    let session = opened.result().context("session did not open")?["session"]["id"]
        .as_str()
        .context("session identity missing")?
        .to_owned();
    #[expect(
        clippy::disallowed_methods,
        reason = "verify the service's durable plan and exchange records from another reader"
    )]
    let store = SqliteStore::read_only(std::path::Path::new(&options.data_root))?;
    Ok((session, store))
}

pub(super) async fn submit_plan(
    root: &tempfile::TempDir,
    client: &mut Client<'_>,
) -> Result<(String, SqliteStore, PlanRecord)> {
    std::fs::write(root.path().join(".forge.json"), r#"{"checks":[]}"#)?;
    let (session, store) = open(root, client).await?;
    client
        .call(
            Some(&session),
            "session.active.command.apply",
            json!({
                "operation_id":"plan-1", "action":"plan", "text":"Add an isolated callable"
            }),
        )
        .await?;
    settled(&store, &session, 1).await?;
    let plan = store
        .list_plan(&session)?
        .pop()
        .context("missing submitted plan")?;
    assert_eq!(plan.state, PlanState::AwaitingReview);
    Ok((session, store, plan))
}

#[tokio::test]
async fn refused_review_commands_leave_the_submitted_revision_intact() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store, plan) = submit_plan(&root, &mut client).await?;
    let owner = Some(session.as_str());
    let empty = client.request(owner, "session.active.command.apply", json!({
        "action":"request_changes","operation_id":"empty-change","plan_id":plan.id,"comment":"  "
    })).await?;
    assert_eq!(empty["error"]["code"], "plan_revision_empty", "{empty}");
    let resume = client
        .request(
            owner,
            "session.active.goal.resume",
            json!({"operation_id":"resume"}),
        )
        .await?;
    assert!(
        resume["error"]["message"]
            .as_str()
            .is_some_and(|message| message.contains("nothing to resume")),
        "{resume}"
    );

    let selection = json!({"plan_id":plan.id,"digest":plan.review_digest});
    let fresh = client
        .call(owner, "session.active.plan.freshness", selection.clone())
        .await?;
    assert_eq!(fresh["paths"], json!([]));
    std::fs::create_dir(root.path().join("src"))?;
    std::fs::write(root.path().join("src/change.rs"), "pub fn existing() {}\n")?;
    let stale = client
        .call(owner, "session.active.plan.freshness", selection.clone())
        .await?;
    let paths = json!(["src/change.rs"]);
    assert_eq!(stale["paths"], paths);
    let refused = client
        .request(owner, "session.active.plan.accept", selection)
        .await?;
    assert_eq!(refused["error"]["code"], "plan_stale", "{refused}");
    assert_eq!(refused["error"]["data"]["paths"], paths, "{refused}");
    let current = store.load_plan(&plan.id)?.context("plan disappeared")?;
    assert_eq!(current.state, PlanState::AwaitingReview);
    assert_eq!(current.user_revision, plan.user_revision);
    assert!(current.review_questions().is_none());
    assert_eq!(store.list_exchange(&session)?.len(), 1);
    host.sessions.shutdown(Duration::from_secs(2)).await?;
    Ok(())
}

/// Preserve slash spellings as ordinary prompt text on direct and queued submissions.
#[tokio::test]
async fn raw_task_slash_text_is_delivered_as_prompts() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = open(&root, &client).await?;
    let direct = "/plan Add a loyalty points field";
    let queued = "/goal Inspect the loyalty points field";
    client
        .call(
            Some(&session),
            "session.active.prompt.submit",
            json!({
                "operation_id":"prompt-2","text":direct
            }),
        )
        .await?;
    client
        .call(
            Some(&session),
            "session.active.input.apply",
            json!({
                "id":"queued-slash-text","action":{"kind":"submit","message":{
                    "id":"queued-slash-text","text":queued,"intent":"queue","attachments":[]
                }}
            }),
        )
        .await?;
    let exchanges = settled(&store, &session, 2).await?;
    for text in [direct, queued] {
        assert!(
            exchanges
                .iter()
                .any(|exchange| exchange.prompt == text
                    && exchange.state() == ExchangeState::Complete),
            "{text}"
        );
    }
    assert!(store.list_plan(&session)?.is_empty());
    host.sessions.shutdown(Duration::from_secs(2)).await?;
    Ok(())
}

/// A review discussion stays finished when a revision starts, even if the planner
/// exhausts its continuation budget without resubmitting the draft.
#[tokio::test]
async fn abandoned_revision_preserves_the_discussion_and_saved_comments() -> Result<()> {
    use forge_harness::{exchange::ExchangeOpening, plan::PlanLifecycleKind};
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store, plan) = submit_plan(&root, &mut client).await?;
    for _ in 0..=plan.generation.budget.max_consecutive_no_progress {
        client
            .mock(
                &session,
                json!({"operation":"script","script":{
                    "steps":[{"kind":"message","content":"response","text":"No changes needed."}],
                    "terminal":"completed"
                }}),
            )
            .await?;
    }
    client
        .call(
            Some(&session),
            "session.active.prompt.submit",
            json!({
                "operation_id":"discuss","text":"Explain the proposed callable."
            }),
        )
        .await?;
    let previous = settled(&store, &session, 2)
        .await?
        .into_iter()
        .find(|exchange| exchange.ordinal == 2)
        .context("missing discussion")?;
    let working = std::path::Path::new(&plan.working_path).with_file_name("working.json");
    let working_digest = forge_plan::digest(&std::fs::read(&working)?);
    let comment_path = working.with_file_name(format!("annotations-{working_digest}.json"));
    let comments = json!({"source_digest":working_digest,"annotation":[
        {"id":"comment-1","source":{"start_line":1,"end_line":1,"body":"Rename the callable"}}
    ]});
    std::fs::write(&comment_path, serde_json::to_vec(&comments)?)?;
    client.call(Some(&session), "session.active.command.apply", json!({
        "action":"request_changes","operation_id":"revise","plan_id":plan.id,"comment":"Rename the callable"
    })).await?;
    let current = loop {
        let current = store.load_plan(&plan.id)?.context("plan disappeared")?;
        if current.user_revision > plan.user_revision && current.state == PlanState::AwaitingReview
        {
            break current;
        }
        tokio::task::yield_now().await;
    };
    assert_eq!(current.model_revision, plan.model_revision);
    assert_eq!(current.review_digest, plan.review_digest);
    assert_eq!(
        forge_plan::digest(&std::fs::read(&working)?),
        working_digest
    );
    assert_eq!(
        serde_json::from_slice::<serde_json::Value>(&std::fs::read(&comment_path)?)?,
        comments
    );

    let exchanges = store.list_exchange(&session)?;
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
    let events = store.list_plan_lifecycle(&session)?;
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
    host.sessions.shutdown(Duration::from_secs(2)).await?;
    Ok(())
}

/// Read file review progress from the opening snapshot after replacing the session owner.
#[tokio::test]
async fn old_review_markers_do_not_prevent_reopening_or_saving_new_progress() -> Result<()> {
    use forge_buffer::identity::{DocumentId, ViewId};
    use forge_buffer::patch::BufferSnapshot;
    use forge_harness::buffer::session::PresentationRequest;

    let root = tempfile::tempdir()?;
    let mut host = service();
    let mut client = Client::new(&host);
    let (session, store, plan) = submit_plan(&root, &mut client).await?;
    let working = std::path::Path::new(&plan.working_path).with_file_name("working.json");
    let digest = forge_plan::digest(&std::fs::read(&working)?);
    let legacy = working.with_file_name(format!("review-viewed-{digest}.json"));
    let previous = serde_json::to_vec(&[format!(
        "plan:design:file:{}",
        forge_plan::digest(b"src/change.rs")
    )])?;
    std::fs::write(&legacy, &previous)?;
    let open = |name: &str, revision| PresentationRequest::PlanOpen {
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
    for (index, (name, revision, expected, action)) in [
        ("first", None, false, Some("viewed")),
        ("history", Some(1), true, Some("unviewed")),
        ("reopened", None, false, None),
    ]
    .into_iter()
    .enumerate()
    {
        if index == 1 {
            host.sessions.shutdown(Duration::from_secs(2)).await?;
            drop(client);
            host = service();
            client = Client::new(&host);
            let mut options = initialize(&root)?;
            options.session_id = Some(session.clone());
            host.open_session(2, options)
                .await?
                .result()
                .context("session restart failed")?;
        }
        let opened = host
            .document(Some(session.clone()), open(name, revision), &client.sink)
            .await?;
        let snapshot: BufferSnapshot = serde_json::from_value(opened["snapshot"].clone())?;
        let file = snapshot
            .block
            .iter()
            .position(|block| block.id.0.starts_with("plan:design:file:"))
            .context("missing changed file")?;
        let viewed = snapshot
            .block
            .iter()
            .position(|block| block.id.0 == "plan:section:changes:viewed")
            .context("missing Viewed Changes")?;
        assert_eq!(file > viewed, expected, "{name}");
        assert!(
            snapshot.block[file].text.row(0).unwrap().ends_with(" +1"),
            "{name}"
        );
        if revision.is_some() {
            assert!(
                snapshot
                    .block
                    .iter()
                    .filter_map(|block| block.text.row(0))
                    .any(|text| text.starts_with("@@ +") && text.split_whitespace().count() == 3)
            );
        }
        if let Some(action) = action {
            let heading = &snapshot.block[file];
            let target = &heading.metadata.target[0];
            let input = serde_json::from_value(
                json!({"document":name,"view":"plan","revision":snapshot.revision,
                "sequence":1,"action":action,"block":heading.id,"position":target.range.start,"target":target.id}),
            )?;
            host.document(
                Some(session.clone()),
                PresentationRequest::PlanAction {
                    input,
                    selected_blocks: None,
                },
                &client.sink,
            )
            .await?;
        }
        host.document(
            Some(session.clone()),
            PresentationRequest::PlanClose {
                document: DocumentId(name.into()),
            },
            &client.sink,
        )
        .await?;
    }
    assert_eq!(std::fs::read(legacy)?, previous);
    assert_eq!(
        store.list_session(None)?.len(),
        1,
        "review forked the conversation"
    );
    host.sessions.shutdown(Duration::from_secs(2)).await?;
    Ok(())
}
