use super::super::plan_review::submit_plan;
use super::*;
use forge_harness::plan::{PlanFileStore, PlanRecord, PlanState};
const COMMAND: &str = "session.active.command.apply";
const ACCEPT: &str = "session.active.plan.accept";
async fn accept(client: &mut Client<'_>, session: &str, plan: &PlanRecord) -> Result<()> {
    client.call(Some(session),ACCEPT,json!({
        "plan_id":plan.id,"digest":plan.review_digest,"approval_mode":"allow","plan_compact":false
    })).await?;
    Ok(())
}
async fn answer(client: &mut Client<'_>, session: &str, plan: &PlanRecord) -> Result<Value> {
    let questions = plan
        .review_questions()
        .context("missing acceptance questions")?;
    let target = json!({"owner":"plan_review","id":plan.id,"set_id":questions.question_set.id,"revision":questions.revision});
    for question in &questions.question_set.questions {
        let option = question.options.first().context("missing option")?;
        client.call(Some(session),"session.active.question.answer",json!({
            "operation_id":format!("answer-{}",question.id),"target":target,"question_id":question.id,
            "response":{"kind":"selected","option":option.label}
        })).await?;
    }
    client
        .request(
            Some(session),
            "session.active.question.continue",
            json!({"operation_id":"continue","target":target}),
        )
        .await
}

#[tokio::test]
async fn a_stale_acceptance_reports_the_conflict_and_withdraws_questions() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store, plan) = submit_plan(&root, &mut client).await?;
    client
        .call(
            Some(&session),
            ACCEPT,
            json!({"plan_id":plan.id,"digest":plan.review_digest}),
        )
        .await?;
    let pending = store.load_plan(&plan.id)?.context("missing plan")?;
    let questions = pending
        .review_questions()
        .context("missing acceptance questions")?;
    let response = client
        .request(
            Some(&session),
            "session.active.goal.resume",
            json!({"operation_id":"resume"}),
        )
        .await?;
    assert_eq!(
        response["error"]["code"], "task_awaiting_answer",
        "{response}"
    );
    assert_eq!(
        response["error"]["data"]["question_set"],
        questions.question_set.id
    );
    std::fs::create_dir_all(root.path().join("src"))?;
    std::fs::write(
        root.path().join("src/change.rs"),
        "pub fn requested_change() {}\n",
    )?;
    let refused = answer(&mut client, &session, &pending).await?;
    assert!(
        refused["error"]["message"]
            .as_str()
            .is_some_and(|text| text.contains("already exists")),
        "{refused}"
    );
    let current = store.load_plan(&plan.id)?.context("lost plan")?;
    assert_eq!(current.state, PlanState::AwaitingReview);
    assert!(current.review_questions().is_none());
    host.sessions.shutdown(Duration::from_secs(5)).await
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
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store, plan) = submit_plan(&root, &mut client).await?;
    let owner = Some(session.as_str());
    let pause = json!({"operation_id":"pause"});
    let resume = json!({"operation_id":"resume"});
    if before {
        client
            .call(owner, "session.active.goal.pause", pause.clone())
            .await?;
    }
    client
        .call(
            owner,
            ACCEPT,
            json!({"plan_id":plan.id,"digest":plan.review_digest}),
        )
        .await?;
    if before {
        assert_eq!(
            client.state(&session).await?["session"]["active_task"]["status"],
            "paused"
        );
        client
            .call(owner, "session.active.goal.resume", resume.clone())
            .await?;
    } else {
        client
            .call(owner, "session.active.goal.pause", pause)
            .await?;
    }
    let pending = store.load_plan(&plan.id)?.context("missing plan")?;
    assert!(store.list_plan_execution(&session)?.is_empty());
    let reply = answer(&mut client, &session, &pending).await?;
    assert!(reply["error"].is_null(), "{reply}");
    if !before {
        assert_eq!(
            client.state(&session).await?["session"]["active_task"]["status"],
            "paused"
        );
        client
            .call(owner, "session.active.goal.resume", resume)
            .await?;
    }
    while store.list_plan_execution(&session)?.is_empty() {
        tokio::task::yield_now().await;
    }
    assert_eq!(store.list_plan_execution(&session)?.len(), 1);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn failed_draft_retries_and_review_survives_idle_stop_and_restart() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    client
        .script(&session, json!([]), json!({"failed":"protocol"}))
        .await?;
    client
        .call(
            Some(&session),
            COMMAND,
            json!({"action":"plan","text":"Add an isolated callable","operation_id":"start"}),
        )
        .await?;
    assert_eq!(
        settled(&store, &session, 1).await?[0].state(),
        ExchangeState::Failed
    );
    client
        .call(
            Some(&session),
            "session.active.goal.resume",
            json!({"operation_id":"retry"}),
        )
        .await?;
    while store.list_plan(&session)?.pop().context("lost plan")?.state != PlanState::AwaitingReview
    {
        tokio::task::yield_now().await;
    }
    client.cancel_turn(&session).await?;
    assert_eq!(
        client.state(&session).await?["session"]["active_task"]["status"],
        "waiting"
    );
    host.sessions.shutdown(Duration::from_secs(5)).await?;
    let reopened = service();
    let mut options = initialize(&root)?;
    options.session_id = Some(session);
    let snapshot = reopened.open_session(1, options).await?;
    assert_eq!(
        snapshot.result().context("failed to reopen")?["session"]["active_task"]["status"],
        "waiting"
    );
    reopened.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn cancelled_plan_reopens_with_unsubmitted_draft_text() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store, plan) = submit_plan(&root, &mut client).await?;
    let workspace = forge_harness_storage::state::directory(&root.path().join("data"))
        .join("plan-workspaces")
        .join(&session);
    let overview = workspace.join(&plan.id).join("docs/overview.md");
    let draft = format!(
        "{}\n## Follow-up\n\nKeep the note.\n",
        std::fs::read_to_string(&overview)?
    );
    std::fs::write(&overview, &draft)?;
    client
        .call(
            Some(&session),
            "session.active.goal.clear",
            json!({"operation_id":"clear"}),
        )
        .await?;
    assert_eq!(std::fs::read_to_string(&overview)?, draft);
    let listed = client
        .call(Some(&session), "session.plan.list", json!({}))
        .await?;
    assert_eq!(listed[0]["id"], plan.id);
    assert_eq!(listed[0]["state"], "cancelled");
    let hold = client.hold(&session).await?;
    client
        .call(
            Some(&session),
            COMMAND,
            json!({"action":"fork","plan_id":plan.id,"operation_id":"reopen"}),
        )
        .await?;
    client.wait(&session, &hold).await?;
    let reopened = store
        .list_plan(&session)?
        .into_iter()
        .find(|other| other.id != plan.id)
        .context("draft did not reopen")?;
    assert_eq!(
        std::fs::read_to_string(workspace.join(reopened.id).join("docs/overview.md"))?,
        draft
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn revision_delivers_drift_annotations_skills_and_sources_to_the_planner() -> Result<()> {
    let root = tempfile::tempdir()?;
    let skill = root.path().join(".rulesync/skills/review-draft");
    std::fs::create_dir_all(&skill)?;
    std::fs::write(
        skill.join("SKILL.md"),
        "---\nname: review-draft\ndescription: Review saved evidence.\n---\nInspect the selected evidence.\n",
    )?;
    std::fs::write(root.path().join("review-source.txt"), "Selected evidence")?;
    std::fs::write(root.path().join("replacement.txt"), "Replacement evidence")?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, _, plan) = submit_plan(&root, &mut client).await?;
    std::fs::create_dir_all(root.path().join("src"))?;
    std::fs::write(
        root.path().join("src/change.rs"),
        "pub fn workspace_change() {}\n",
    )?;
    let hold = client.hold(&session).await?;
    client.call(Some(&session),COMMAND,json!({
        "action":"request_changes","operation_id":"review-draft-revision","plan_id":plan.id,
        "comment":"Rename the callable", "attachments":["replacement.txt"],
        "annotations":[{"start_line":1,"end_line":1,"body":"$review-draft Revise this change",
            "attachments":["review-source.txt"],"thread_context":"Previous discussion\n"}]
    })).await?;
    let submitted = client.wait(&session, &hold).await?;
    let prompt = submitted["prompt"]
        .as_str()
        .context("missing revision prompt")?;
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
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn delegated_implementation_reuses_the_worker_and_accepted_snapshot() -> Result<()> {
    use super::super::coordination::{hold_children, wait_for_children};
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store, plan) = submit_plan(&root, &mut client).await?;
    let owner = Some(session.as_str());
    client
        .call(
            owner,
            "session.active.configure",
            json!({"subagent_tools":true}),
        )
        .await?;
    let assignment =
        json!({"profile":"plan-implementor","text":"Inspect the proposed declaration."});
    let denied = client
        .request(owner, "session.active.agent.start", assignment.clone())
        .await?;
    assert!(denied.get("error").is_some(), "{denied}");
    assert!(store.list_agent_task(&session)?.is_empty());
    let (registration, mut children) = hold_children(&root);
    client.script(&session,json!([
        {"kind":"tool_call","name":"agent_spawn","arguments":assignment},
        {"kind":"tool_call","name":"agent_followup","arguments":{"target":"/root/plan-implementor-1","message":"Identify the planned test."}}
    ]),json!("completed")).await?;
    accept(&mut client, &session, &plan).await?;
    let child = children.recv().await.context("missing plan implementor")?;
    drop(registration);
    child.release().await?;
    let tasks = wait_for_children(&store, &session, 2).await?;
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
        let turn = serde_json::to_value(&input.turn)?;
        let prompt = turn["kind"]["task"]["builtin_prompt"]
            .as_str()
            .context("missing implementor instructions")?;
        assert!(
            prompt.contains(&format!("Submitted plan snapshot: {}", snapshot.display())),
            "{prompt}"
        );
        assert!(prompt.contains("Accepted revision: 1"), "{prompt}");
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn planner_submits_an_uncaptured_workspace_with_wildcard_exports() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store, plan) = submit_plan(&root, &mut client).await?;
    let workspace = forge_harness_storage::state::directory(&root.path().join("data"))
        .join("plan-workspaces")
        .join(&session)
        .join(&plan.id);
    client.script(&session,json!([
        {"kind":"file_write","path":workspace.join("files/Cargo.toml"),"text":"[workspace]\nmembers = []\n"},
        {"kind":"file_write","path":workspace.join("files/engine/src/lib.rs"),"text":"pub use bridge::AppDefinition;\npub use runtime::{executor::*, fetch::*, macros::*};\n"},
        {"kind":"tool_call","name":"plan_submit","arguments":{"plan_id":plan.id}}
    ]),json!("completed")).await?;
    client.call(Some(&session),COMMAND,json!({"action":"request_changes","operation_id":"wildcard-revision","plan_id":plan.id,"comment":"Expose the bridge type."})).await?;
    while store
        .load_plan(&plan.id)?
        .context("lost plan")?
        .model_revision
        < 2
    {
        tokio::task::yield_now().await;
    }
    let files = PlanFileStore::new(root.path().join("data"), root.path())?;
    let document = files.read_submitted_document(&session, &plan.id, 2)?;
    let design = document.design.context("missing declaration design")?;
    assert!(design.proposed_source["engine/src/lib.rs"].contains("executor::*"));
    host.sessions.shutdown(Duration::from_secs(5)).await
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
    let mode = if automatic { "deny" } else { "allow" };
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store, plan) = submit_plan(&root, &mut client).await?;
    let owner = Some(session.as_str());
    if automatic {
        client
            .call(
                owner,
                COMMAND,
                json!({"operation_id":"auto","action":"plan_accept","enabled":true}),
            )
            .await?;
    }
    assert_eq!(
        store.load_plan(&plan.id)?.unwrap().state,
        PlanState::AwaitingReview
    );
    assert_eq!(store.list_exchange(&session)?.len(), 1);
    let workspace = forge_harness_storage::state::directory(&root.path().join("data"))
        .join("plan-workspaces")
        .join(&session)
        .join(&plan.id);
    client.script(&session,json!([
            {"kind":"file_write","path":workspace.join("docs/overview.md"),"text":"# Rename the callable\n\n## Objective\nRename the callable.\n\n## Design\nApply the rename at its owning boundary.\n"},
            {"kind":"tool_call","name":"plan_submit","arguments":{"plan_id":plan.id}},
            {"kind":"collection_barrier","id":"submitted"}
        ]),json!("completed")).await?;
    client.call(owner,COMMAND,json!({
            "action":"request_changes","operation_id":"resubmit","plan_id":plan.id,"comment":"Rename the callable"
        })).await?;
    client.wait(&session, "submitted").await?;
    let submitted = store.load_plan(&plan.id)?.context("revision missing")?;
    assert_eq!(submitted.model_revision, 2);
    let transcript = client.transcript(&session).await?;
    assert!(
        transcript
            .lines()
            .any(|line| line.contains("Plan submitted") && line.contains("revision 2")),
        "{transcript}"
    );
    if !automatic {
        client
            .call(
                owner,
                COMMAND,
                json!({"action":"execute","operation_id":"approve",
                "plan_id":plan.id,"digest":submitted.review_digest,"approval_mode":"allow"}),
            )
            .await?;
    }
    client
        .call(
            owner,
            COMMAND,
            json!({"action":"permission",
                "operation_id":"approval","change":{"kind":"set_approval","mode":mode}
            }),
        )
        .await?;
    assert!(store.list_plan_execution(&session)?.is_empty());
    let hold = client.hold(&session).await?;
    client.release(&session, "submitted").await?;
    client.wait(&session, &hold).await?;
    let revised = store.load_plan(&plan.id)?.context("plan missing")?;
    assert!(revised.review_questions().is_none());
    assert_eq!(revised.accepted_revision, Some(2));
    assert_eq!(
        serde_json::to_value(store.load_session(&session)?.unwrap().approval_mode)?,
        mode
    );
    client
        .mock(&session, json!({"operation":"cancel","id":hold}))
        .await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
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
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store, plan) = submit_plan(&root, &mut client).await?;
    let owner = Some(session.as_str());
    let failed = matches!(decision, Decision::Failed);
    let automatic = matches!(decision, Decision::Automatic | Decision::Failed);
    client.script(&session,json!([
        {"kind":"barrier","id":"before"},
        {"kind":"tool_call","name":"plan_submit","arguments":{"plan_id":plan.id,"reason":"Rename the callable."}},
        {"kind":"barrier","id":"after"}
    ]),if failed {json!({"failed":"protocol"})} else {json!("completed")}).await?;
    accept(&mut client, &session, &plan).await?;
    client.wait(&session, "before").await?;
    if automatic {
        client
            .call(
                owner,
                COMMAND,
                json!({"operation_id":"auto","action":"plan_accept","enabled":true}),
            )
            .await?;
    }
    let path = forge_harness_storage::state::directory(&root.path().join("data"))
        .join("plan-workspaces")
        .join(&session)
        .join("amendments/1")
        .join(&plan.id)
        .join("files/src/change.rs");
    std::fs::write(
        path,
        "/// Apply the requested behavior.\npub fn apply_change();\n",
    )?;
    std::fs::create_dir_all(root.path().join("src"))?;
    std::fs::write(
        root.path().join("src/change.rs"),
        "pub fn apply_change() {}\n",
    )?;
    client.release(&session, "before").await?;
    client.wait(&session, "after").await?;
    let pending = store.load_plan(&plan.id)?.context("missing amendment")?;
    assert_eq!(
        (pending.model_revision, pending.accepted_revision),
        (2, Some(1))
    );
    if failed {
        client.release(&session, "after").await?;
        loop {
            let history = store.list_exchange(&session)?;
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
            .call(
                owner,
                "session.active.goal.clear",
                json!({"operation_id":"clear-failed-amendment"}),
            )
            .await?;
        return host.sessions.shutdown(Duration::from_secs(5)).await;
    }
    let hold = client.hold(&session).await?;
    client.release(&session, "after").await?;
    if !automatic {
        let review = settled(&store, &session, 2).await?.pop().unwrap();
        assert_eq!(review.state(), ExchangeState::Complete);
        if matches!(decision, Decision::Paused) {
            client
                .call(
                    owner,
                    "session.active.goal.pause",
                    json!({"operation_id":"pause"}),
                )
                .await?;
        }
        if matches!(decision, Decision::Rejected) {
            client
                .call(
                    owner,
                    "session.active.plan.cancel",
                    json!({"plan_id":plan.id,"digest":pending.review_digest}),
                )
                .await?;
        } else {
            client.call(owner,COMMAND,json!({"action":"execute","operation_id":"accept-amendment","plan_id":plan.id,"digest":pending.review_digest})).await?;
        }
        client.wait(&session, &hold).await?;
        let history = store.list_exchange(&session)?;
        assert_eq!(history.len(), 3);
        assert_eq!(history[1].id, review.id);
        assert_eq!(history[1].turn.len(), review.turn.len());
    } else {
        client.wait(&session, &hold).await?;
    }
    let expected = if matches!(decision, Decision::Rejected) {
        1
    } else {
        2
    };
    assert_eq!(store.list_plan_execution(&session)?[0].revision, expected);
    client
        .mock(&session, json!({"operation":"cancel","id":hold}))
        .await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn resubmission_refreshes_changed_sources_without_reviving_deleted_proposals() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store, plan) = submit_plan(&root, &mut client).await?;
    let source = root.path().join("existing.rs");
    let config = root.path().join("settings.toml");
    let obsolete = root.path().join("obsolete.rs");
    std::fs::write(&source, "pub fn existing() { configure_color(); }\n")?;
    std::fs::write(&config, "size = 1\n")?;
    std::fs::write(&obsolete, "pub fn obsolete() {}\n")?;
    let capture = |path: &str| json!({"kind":"tool_call","name":"plan_capture_file","arguments":{"path":path}});
    let submit = json!({"kind":"tool_call","name":"plan_submit","arguments":{"plan_id":plan.id}});
    client.script(&session,json!([
        capture("existing.rs"),capture("settings.toml"),capture("obsolete.rs"),{"kind":"barrier","id":"captured"},
        submit,submit
    ]),json!("completed")).await?;
    client.call(Some(&session),COMMAND,json!({"action":"request_changes","operation_id":"revise","plan_id":plan.id,"comment":"Resubmit the draft."})).await?;
    client.wait(&session, "captured").await?;
    let proposals = forge_harness_storage::state::directory(&root.path().join("data"))
        .join("plan-workspaces")
        .join(&session)
        .join(&plan.id)
        .join("files");
    let proposed = "/// Existing callable.\npub fn existing();\n/// Add a callable.\npub fn added();\nAlgorithm\n  return true\n";
    std::fs::write(proposals.join("existing.rs"), proposed)?;
    std::fs::write(&source, "pub fn existing() {}\n")?;
    std::fs::remove_file(proposals.join("settings.toml"))?;
    std::fs::write(&config, "size = 2\n")?;
    std::fs::remove_file(proposals.join("obsolete.rs"))?;
    std::fs::remove_file(obsolete)?;
    client.release(&session, "captured").await?;
    settled(&store, &session, 2).await?;
    let files = PlanFileStore::new(root.path().join("data"), root.path())?;
    let design = files
        .read_submitted_document(&session, &plan.id, 2)?
        .design
        .context("missing declaration design")?;
    assert_eq!(design.proposed_source["existing.rs"], proposed);
    assert!(!proposals.join("settings.toml").exists());
    assert!(!design.proposed_source.contains_key("settings.toml"));
    assert!(!design.baseline.contains_key("obsolete.rs"));
    let text = client.transcript(&session).await?;
    for expected in [
        "Draft not submitted",
        "-size = 1",
        "+size = 2",
        "resubmit it as is",
    ] {
        assert!(text.contains(expected), "missing {expected}: {text}");
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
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
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store, plan) = submit_plan(&root, &mut client).await?;
    use forge_buffer::identity::{DocumentId, ViewId};
    use forge_harness::buffer::session::PresentationRequest;
    let document = DocumentId("comments".into());
    let opened = host
        .document(
            Some(session.clone()),
            PresentationRequest::PlanOpen {
                document: document.clone(),
                view: ViewId("review".into()),
                plan_id: plan.id.clone(),
                digest: plan.review_digest.clone().unwrap(),
                revision: None,
                width: Default::default(),
                expanded_files: Default::default(),
                focused_annotation: None,
                saved_source_digest: None,
            },
            &client.sink,
        )
        .await?;
    host.document(
        Some(session.clone()),
        PresentationRequest::PlanSaveAnnotations {
            document,
            saved_source_digest: opened["saved_source_digest"].as_str().unwrap().into(),
            annotation: serde_json::from_value(json!([{"id":"rename","source":{
                "start_line":1,"end_line":1,"body":"Rename the callable to compute_total"
            }}]))?,
        },
        &client.sink,
    )
    .await?;
    if automatic {
        client
            .call(
                Some(&session),
                COMMAND,
                json!({"operation_id":"auto","action":"plan_accept","enabled":true}),
            )
            .await?;
    }
    let hold = client.hold(&session).await?;
    accept(&mut client, &session, &plan).await?;
    let revision = client.wait(&session, &hold).await?;
    assert!(
        revision["prompt"]
            .as_str()
            .unwrap()
            .contains("compute_total"),
        "{revision}"
    );
    assert!(store.list_plan_execution(&session)?.is_empty());
    assert_eq!(store.load_plan(&plan.id)?.unwrap().accepted_revision, None);
    client
        .mock(&session, json!({"operation":"cancel","id":hold}))
        .await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn undo_preserves_a_review_until_the_plan_start_is_removed() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store, plan) = submit_plan(&root, &mut client).await?;
    client
        .script(
            &session,
            json!([{"kind":"message","content":"response","text":"The callable applies changes."}]),
            json!("completed"),
        )
        .await?;
    client
        .submit(&session, "discuss", "Explain the proposed callable.")
        .await?;
    let history = settled(&store, &session, 2).await?;
    super::super::history::undo(&mut client, &session, &history[1].id, &history[1].id).await?;
    assert_eq!(
        store.load_plan(&plan.id)?.unwrap().state,
        PlanState::AwaitingReview
    );
    assert_eq!(
        client.state(&session).await?["session"]["active_task"]["status"],
        "waiting"
    );
    let hold = client.hold(&session).await?;
    accept(&mut client, &session, &plan).await?;
    client.wait(&session, &hold).await?;
    client.cancel_turn(&session).await?;
    let history = store.list_exchange(&session)?;
    super::super::history::undo(
        &mut client,
        &session,
        &history[0].id,
        &history.last().unwrap().id,
    )
    .await?;
    let state = client.state(&session).await?;
    assert!(
        state["artifact"]
            .as_array()
            .context("missing artifact list")?
            .iter()
            .all(|entry| entry["id"] != plan.id)
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn revision_and_implementation_restart_in_their_original_exchange() -> Result<()> {
    for revision in [true, false] {
        let root = tempfile::tempdir()?;
        let host = service();
        let mut client = Client::new(&host);
        let (session, store, plan) = submit_plan(&root, &mut client).await?;
        let before = client.hold(&session).await?;
        let owner = Some(session.as_str());
        let feedback = "Name the leftover rule in the summary.";
        if revision {
            client.call(owner,COMMAND,json!({"action":"request_changes","operation_id":"revise","plan_id":plan.id,"comment":feedback})).await?;
        } else {
            accept(&mut client, &session, &plan).await?;
        }
        client.wait(&session, &before).await?;
        let original = store.list_exchange(&session)?.pop().unwrap();
        let after = client.hold(&session).await?;
        if revision {
            client
                .call(
                    owner,
                    COMMAND,
                    json!({"operation_id":"compact","action":"compact"}),
                )
                .await?;
        } else {
            client
                .call(owner, "session.active.configure", json!({"effort":"high"}))
                .await?;
        }
        let resumed = client.wait(&session, &after).await?;
        client.cancel_turn(&session).await?;
        let current = store.list_exchange(&session)?.pop().unwrap();
        assert_eq!(current.id, original.id);
        assert_eq!(current.turn.len(), 2);
        if revision {
            assert!(
                resumed["prompt"].as_str().unwrap().contains(feedback),
                "{resumed}"
            );
        } else {
            assert_eq!(client.state(&session).await?["session"]["effort"], "high");
        }
        host.sessions.shutdown(Duration::from_secs(5)).await?;
    }
    Ok(())
}

#[tokio::test]
async fn undoing_a_check_selection_does_not_revise_the_accepted_contract() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    let config = json!({"checks":[{"name":"build","command":{"type":"build","run":{
        "select":[{"type":"all","argv":["must-not-run"]}]
    }}}]});
    std::fs::write(
        root.path().join(".forge.json"),
        serde_json::to_vec(&config)?,
    )?;
    client
        .call(
            Some(&session),
            COMMAND,
            json!({"operation_id":"plan","action":"plan","text":"Add an isolated callable"}),
        )
        .await?;
    settled(&store, &session, 1).await?;
    let mut plan = store.list_plan(&session)?.pop().context("plan missing")?;
    for invocations in [
        json!([{"check":"build","operation":"run","select":{"type":"all"}}]),
        json!([]),
    ] {
        client.call(Some(&session),"session.active.plan.check.update",json!({
            "plan_id":plan.id,"digest":plan.review_digest,"expected_version":plan.document_version,
            "invocations":invocations
        })).await?;
        plan = store.load_plan(&plan.id)?.context("review disappeared")?;
    }
    let hold = client.hold(&session).await?;
    accept(&mut client, &session, &plan).await?;
    client.wait(&session, &hold).await?;
    assert_eq!(
        store.load_plan(&plan.id)?.unwrap().accepted_revision,
        Some(1)
    );
    client
        .mock(&session, json!({"operation":"cancel","id":hold}))
        .await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
}
