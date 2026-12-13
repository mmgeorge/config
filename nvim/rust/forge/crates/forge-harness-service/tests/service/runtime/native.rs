//! Capture the request at the adapter boundary while the real owner holds the turn.
use super::super::{Client, descriptor, initialize, service, settled};
use anyhow::{Context, Result};
use forge_provider_api::{
    PromptRequest, TestMessageContent,
    permissions::{PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget},
    turn::{TurnCompletionReason, TurnOutcome},
};
use forge_test::provider::{
    EventFixtureProvider, activity, address, call_tool, message, native_result,
};
use serde_json::json;
use std::time::Duration;
use tokio::sync::{mpsc, oneshot};

type Turn = (
    PromptRequest,
    forge_provider_api::AdapterActivityWriter,
    oneshot::Sender<()>,
);

pub(super) fn capture(providers: &crate::MockProvider) -> Result<mpsc::UnboundedReceiver<Turn>> {
    let (started, turns) = mpsc::unbounded_channel();
    let native = EventFixtureProvider::new(
        descriptor(),
        move |request, sink, start, mut cancelled| {
            let started = started.clone();
            async move {
                start.observed(1).await?;
                if !request.tools.is_empty() {
                    let (release, wait) = oneshot::channel();
                    let _ = started.send((request.clone(), sink.clone(), release));
                    tokio::select! {
                        _ = wait => {}
                        _ = cancelled.wait_for(|flag| *flag) => return Ok(native_result(&request, TurnOutcome::Interrupted)),
                    }
                }
                for event in message(
                    &address(&request.scope),
                    format!("reply-{}", request.scope.exchange_id),
                    Some(TestMessageContent::Response),
                    "Inspection completed",
                ) {
                    sink.send_wait(activity(event)?).await?;
                }
                Ok(native_result(
                    &request,
                    TurnOutcome::Completed {
                        stop_reason: TurnCompletionReason::Normal,
                    },
                ))
            }
        },
    );
    providers.session(crate::with_models(native)?);
    Ok(turns)
}

/// Antigravity can compact silently, so standing instructions must accompany every prompt.
#[tokio::test]
async fn antigravity_receives_standing_context_on_each_prompt() -> Result<()> {
    let providers = crate::MockProvider::default();
    let root = tempfile::tempdir()?;
    let mut options = initialize(&root)?;
    options.provider.kind = forge_provider_api::ProviderId::new("antigravity")?;
    let descriptor = forge_test::provider::catalog().descriptor(&options.provider.kind)?;
    let (sent, mut received) = mpsc::unbounded_channel();
    let native = EventFixtureProvider::new(descriptor, move |request, _, start, _| {
        let sent = sent.clone();
        async move {
            start.observed(1).await?;
            if !request.tools.is_empty() {
                let _ = sent.send((
                    request.context.permissions.is_some(),
                    request.context.task.is_some(),
                ));
            }
            Ok(native_result(
                &request,
                TurnOutcome::Completed {
                    stop_reason: TurnCompletionReason::Normal,
                },
            ))
        }
    });
    providers.session(crate::with_models(native)?);
    let host = crate::service_with(&providers);
    let mut client = Client::new(&host);
    let (session, store) = client.open_with(options).await?;
    for (index, text) in ["Review changes", "Check the next file"]
        .into_iter()
        .enumerate()
    {
        client
            .submit(&session, &format!("prompt-{index}"), text)
            .await?;
        settled(&store, &session, index + 1).await?;
        assert_eq!(received.try_recv()?, (true, true));
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// A cursor fixes both the filter and the set of retained records across a log rotation.
#[tokio::test]
async fn session_log_pages_matching_records_from_the_original_snapshot() -> Result<()> {
    let providers = crate::MockProvider::default();
    use std::io::Write;
    let mut turns = capture(&providers)?;
    let mut test = forge_test::Test::new().provider(providers).await?;
    test.client
        .submit(&test.session, "inspect", "Read the diagnostic log")
        .await?;
    let (turn, _, release) = turns.recv().await.context("inspection never started")?;
    drop(turns);
    let trace = forge_harness::trace::open(&test.state.path().join("data"))?;
    trace.flush()?;
    let log = std::path::PathBuf::from(trace.session_status(&test.session).path);
    std::fs::create_dir_all(log.parent().context("missing trace directory")?)?;
    let record = |at, event: &str| {
        json!({
            "timestamp_ms":at, "session_id":test.session, "event":event,
            "payload":{"exchange_id":turn.scope.exchange_id, "text":"private body"}
        })
    };
    let from = test
        .store
        .list_exchange(&test.session)?
        .remove(0)
        .created_at_ms;
    let to = from + 1;
    let old = record(from, "fixture.started");
    let newest = record(to, "fixture.stopped");
    std::fs::write(log.with_extension("jsonl.1"), format!("{old}\n"))?;
    let mut current = std::fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(&log)?;
    writeln!(
        current,
        "{newest}\n{}",
        record(to, "fixture.stopped.detail")
    )?;
    let mut args = json!({
        "exchange_id":turn.scope.exchange_id, "from_ms":from, "to_ms":to,
        "events":["fixture.started", "fixture.stopped"], "limit":1
    });
    let first = call_tool(&turn, "harness_session_log", args.clone()).await?;
    assert_eq!(first["items"][0]["timestamp_ms"], to, "{first}");
    assert_eq!(first["items"][0]["event"], "fixture.stopped");
    args["cursor"] = first["next_cursor"].clone();
    let mut changed = args.clone();
    changed["to_ms"] = json!(from);
    for invalid in [
        changed,
        json!({"from_ms":5,"to_ms":2}),
        json!({"events":[" "]}),
        json!({"exchange_id":"missing"}),
    ] {
        if let Ok(result) = call_tool(&turn, "harness_session_log", invalid).await {
            assert!(result.get("items").is_none(), "{result}");
        }
    }
    writeln!(current, "{newest}")?;
    let next = call_tool(&turn, "harness_session_log", args).await?;
    assert_eq!(next["items"][0]["timestamp_ms"], from, "{next}");
    assert!(next.get("next_cursor").is_none());
    let _ = release.send(());
    drop(turn);
    settled(&test.store, &test.session, 1).await?;
    test.shutdown().await
}

/// Warming a spare must not send the evidence. The result is usable while native close is held.
#[tokio::test]
async fn isolated_generation_submits_only_on_demand_and_returns_before_collection() -> Result<()> {
    let providers = crate::MockProvider::default();
    use forge_harness::{
        generation::{CancellationToken, TextGenerationConfig},
        provider::TextGeneration,
    };
    use std::sync::Arc;
    use tokio::sync::Notify;

    let root = tempfile::tempdir()?;
    let host = crate::service_with(&providers);
    let (opened, mut opens) = mpsc::unbounded_channel();
    let (submitted, mut prompts) = mpsc::unbounded_channel();
    let (closed, mut closes) = mpsc::unbounded_channel();
    let release = Arc::new(Notify::new());
    let held = release.clone();
    let native = EventFixtureProvider::new(descriptor(), move |request, sink, start, _| {
        let submitted = submitted.clone();
        async move {
            start.observed(1).await?;
            let _ = submitted.send((
                request.configuration.model.clone(),
                request.tools.is_empty(),
                request.tool_endpoint.is_none(),
            ));
            for event in message(
                &address(&request.scope),
                "reason",
                Some(TestMessageContent::Reasoning(
                    forge_provider_api::ReasoningKind::Summary,
                )),
                "Thinking about the change",
            )
            .into_iter()
            .chain(message(
                &address(&request.scope),
                "draft",
                Some(TestMessageContent::Response),
                "```text\nfix: retain edits\n```",
            )) {
                sink.send_wait(activity(event)?).await?;
            }
            Ok(native_result(
                &request,
                TurnOutcome::Completed {
                    stop_reason: TurnCompletionReason::Normal,
                },
            ))
        }
    });
    native.with_session_open(move |_| {
        let _ = opened.send(());
        async { Ok(()) }
    });
    native.with_session_close(move |binding| {
        let held = held.clone();
        let closed = closed.clone();
        async move {
            let _ = closed.send(binding);
            held.notified().await;
            Ok(())
        }
    });
    providers.generation(crate::with_models(native)?);
    let config: TextGenerationConfig = serde_json::from_value(json!({
        "data_root":root.path().join("data"),"provider":{"kind":"mock","command":[]},
        "model":"fixture-model","reasoning_effort":"low"
    }))?;
    let workspace = root.path().to_string_lossy();
    let purpose = TextGeneration::CommitMessage;
    host.sessions
        .prepare_generation(&config, &workspace, purpose, None)
        .await;
    opens.recv().await.context("generation did not prepare")?;
    assert!(prompts.try_recv().is_err());
    let text = host
        .sessions
        .generate_text(
            config,
            &workspace,
            purpose,
            "Staged diff",
            CancellationToken::new(),
            None,
        )
        .await?;
    assert_eq!(text, "fix: retain edits");
    let (model, empty_tools, no_endpoint) =
        prompts.recv().await.context("generation did not submit")?;
    assert_eq!(model.model.as_deref(), Some("fixture-model"));
    assert!(
        matches!(model.reasoning, forge_provider_api::generation::ReasoningSelection::Level(ref level) if level == "low")
    );
    assert!(empty_tools && no_endpoint);
    let first = closes
        .recv()
        .await
        .context("missing temporary session close")?;
    release.notify_one();
    opens.recv().await.context("missing spare conversation")?;
    let (shutdown, spare) = tokio::join!(host.sessions.shutdown(Duration::from_secs(5)), async {
        let spare = closes.recv().await.context("spare session not collected")?;
        release.notify_one();
        Ok::<_, anyhow::Error>(spare)
    });
    shutdown?;
    assert_ne!(first, spare?);
    assert!(prompts.try_recv().is_err());
    assert!(closes.try_recv().is_err());
    Ok(())
}

#[tokio::test]
async fn isolated_generation_rejects_missing_models_and_cancels_in_flight() -> Result<()> {
    let providers = crate::MockProvider::default();
    use forge_harness::{
        generation::{CancellationToken, TextGenerationConfig},
        provider::TextGeneration,
    };
    let root = tempfile::tempdir()?;
    let host = crate::service_with(&providers);
    let (submitted, mut prompts) = mpsc::unbounded_channel();
    let native =
        EventFixtureProvider::new(descriptor(), move |request, _, start, mut cancelled| {
            let submitted = submitted.clone();
            async move {
                start.observed(1).await?;
                let _ = submitted.send(());
                cancelled
                    .wait_for(|flag| *flag)
                    .await
                    .expect("native cancellation handle");
                Ok(native_result(&request, TurnOutcome::Interrupted))
            }
        });
    providers.generation(crate::with_models(native)?);
    let workspace = root.path().to_string_lossy();
    let config: TextGenerationConfig = serde_json::from_value(json!({
        "data_root":root.path().join("data"),"provider":{"kind":"mock","command":[]},
        "model":"fixture-model"
    }))?;
    let mut missing = config.clone();
    missing.model = "absent".into();
    let mut unsupported = config.clone();
    unsupported.service_tier = forge_provider_api::ServiceTier::Ultrafast;
    let purpose = TextGeneration::CommitMessage;
    for invalid in [missing, unsupported] {
        let rejected = host
            .sessions
            .generate_text(
                invalid,
                &workspace,
                purpose,
                "diff",
                CancellationToken::new(),
                None,
            )
            .await
            .expect_err("generation accepted unavailable settings");
        assert!(
            format!("{rejected:#}").contains("generation failed"),
            "{rejected:#}"
        );
        assert!(prompts.try_recv().is_err());
    }
    let cancel = CancellationToken::new();
    let task =
        host.sessions
            .generate_text(config, &workspace, purpose, "diff", cancel.clone(), None);
    let (outcome, ()) = tokio::join!(task, async {
        prompts.recv().await.expect("generation submitted");
        cancel.cancel();
    });
    let error = outcome.expect_err("cancelled generation returned text");
    assert!(format!("{error:#}").contains("Cancelled"), "{error:#}");
    host.sessions.shutdown(Duration::from_secs(5)).await
}

async fn authorize(turn: &PromptRequest, target: PermissionTarget) -> PermissionResponse {
    turn.permissions
        .authorize(
            &turn.scope,
            PermissionRequest {
                id: "policy".into(),
                provider: forge_test::provider::catalog().nonselectable_id().unwrap(),
                subject: PermissionSubject::Unattached,
                reason: None,
                target_list: vec![target],
            },
        )
        .await
}

/// Plan capture honors source policy and never overwrites an edited proposal.
#[tokio::test]
async fn plan_capture_authorizes_the_source_and_keeps_the_edited_proposal() -> Result<()> {
    let providers = crate::MockProvider::default();
    let root = tempfile::tempdir()?;
    let mut turns = capture(&providers)?;
    let host = crate::service_with(&providers);
    let mut client = Client::new(&host);
    let mut options = initialize(&root)?;
    let policy = root.path().join("permissions.json");
    std::fs::write(
        &policy,
        r#"{"permission":{"read":{"*":"allow","private.rs":"deny"},"edit":{"*":"allow"}}}"#,
    )?;
    options.permission_file = Some(policy.display().to_string());
    std::fs::write(root.path().join(".forge.json"), r#"{"checks":[]}"#)?;
    for file in ["private.rs", "source.rs"] {
        std::fs::write(root.path().join(file), "pub fn existing() {}\n")?;
    }
    let (session, store) = client.open_with(options).await?;
    client
        .call(
            Some(&session),
            "session.active.command.apply",
            json!({
                "operation_id":"plan","action":"plan","text":"Revise the public function"
            }),
        )
        .await?;
    let (turn, _, release) = turns.recv().await.context("planning never started")?;
    drop(turns);
    let plan = store.list_plan(&session)?.pop().context("no plan")?;
    let files = forge_harness_storage::state::directory(&root.path().join("data"))
        .join("plan-workspaces")
        .join(&session)
        .join(plan.id)
        .join("files");
    for invalid in [
        json!({"path":"private.rs"}),
        json!({"path":"source.rs","destination":"elsewhere.rs"}),
    ] {
        let _ = call_tool(&turn, "plan_capture_file", invalid).await;
        for file in ["private.rs", "source.rs", "elsewhere.rs"] {
            assert!(!files.join(file).exists(), "unauthorized capture of {file}");
        }
    }
    let proposal = files.join("source.rs");
    let capture = || call_tool(&turn, "plan_capture_file", json!({"path":"source.rs"}));
    let output = capture().await?;
    assert!(
        std::fs::read_to_string(&proposal)
            .with_context(|| output.to_string())?
            .contains("pub fn existing();")
    );
    std::fs::write(&proposal, "pub fn edited();\n")?;
    capture().await?;
    assert_eq!(std::fs::read_to_string(&proposal)?, "pub fn edited();\n");
    client
        .call(Some(&session), "session.active.turn.cancel", json!({}))
        .await?;
    let _ = release.send(());
    drop(turn);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// Saved rules and the current write scope apply to actual provider callbacks.
#[tokio::test]
async fn native_permissions_enforce_write_scope_and_distinguish_host_tools() -> Result<()> {
    let providers = crate::MockProvider::default();
    let root = tempfile::tempdir()?;
    let mut turns = capture(&providers)?;
    let host = crate::service_with(&providers);
    let mut client = Client::new(&host);
    let mut options = initialize(&root)?;
    let policy = root.path().join("permissions.json");
    std::fs::write(
        &policy,
        r#"{"permission":{"bash":{"gh *":"deny"},"edit":{"*":"allow"},"tool":{"harness_config":"deny"}}}"#,
    )?;
    options.permission_file = Some(policy.display().to_string());
    let opened = host.open_session(1, options).await?;
    let snapshot = opened.result().context("could not open session")?;
    let session = snapshot["session"]["id"]
        .as_str()
        .context("missing session")?;
    host.sessions
        .start_provider_session(session, &client.sink)
        .await?;
    let mut access = snapshot["session"]["access"].clone();
    access["write_access"] = json!("off");
    client
        .call(
            Some(session),
            "session.active.configure",
            json!({"access":access}),
        )
        .await?;
    client
        .call(
            Some(session),
            "session.active.command.apply",
            json!({
                "action":"permission","change":{"kind":"set_approval","mode":"deny"}
            }),
        )
        .await?;
    client
        .submit(session, "policy", "Review the workspace")
        .await?;
    let (turn, _, release) = turns.recv().await.context("turn never started")?;
    drop(turns);
    for target in [
        PermissionTarget::Write {
            path: "notes.txt".into(),
        },
        PermissionTarget::UnknownFile {
            operation: forge_provider_api::access::DirectoryOperation::Write,
        },
        PermissionTarget::HostTool {
            name: "harness_config".into(),
        },
        PermissionTarget::HostTool {
            name: "not_a_host_tool".into(),
        },
        PermissionTarget::Tool {
            target: "repository_status".into(),
        },
    ] {
        let decision = authorize(&turn, target.clone()).await;
        assert!(
            matches!(decision, PermissionResponse::Deny { .. }),
            "{target:?}: {decision:?}"
        );
    }
    let allowed = authorize(
        &turn,
        PermissionTarget::HostTool {
            name: "repository_status".into(),
        },
    )
    .await;
    assert!(matches!(allowed, PermissionResponse::Allow), "{allowed:?}");
    for (command, expected) in [
        ("gh pr view", "native tool"),
        ("Set-Content notes.txt hello", "/write"),
        (
            "[System.IO.File]::WriteAllText('notes.txt', 'wave')",
            "method invocation",
        ),
    ] {
        let response = authorize(
            &turn,
            PermissionTarget::Command {
                command: command.into(),
                shell: Some(forge_shell::shell::CommandShell::PowerShell),
            },
        )
        .await;
        let PermissionResponse::Deny {
            reason: Some(reason),
        } = response
        else {
            anyhow::bail!("expected a command refusal for {command}, got {response:?}");
        };
        assert!(reason.contains(expected), "{command}: {reason}");
    }
    let _ = release.send(());
    drop(turn);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// Search, list and direct lookup must describe the same completed exchange.
#[tokio::test]
async fn session_inspection_finds_the_same_exchange_by_search_list_and_id() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut original = forge_test::Test::new().await?;
    original
        .client
        .submit(&original.session, "start", "Recover deletion labels")
        .await?;
    let completed = settled(&original.store, &original.session, 1).await?;
    let root = original.state.clone();
    let session = original.session.clone();
    original.shutdown().await?;
    let other_service = service();
    let mut other_client = Client::new(&other_service);
    let elsewhere = tempfile::tempdir()?;
    let mut outside = initialize(&root)?;
    outside.workspace = elsewhere.path().display().to_string();
    let (other, outside_history) = other_client.open_with(outside).await?;
    other_client
        .submit(&other, "private", "Recover deletion from private work")
        .await?;
    settled(&outside_history, &other, 1).await?;
    drop(outside_history);
    other_service
        .sessions
        .shutdown(Duration::from_secs(5))
        .await?;
    let mut turns = capture(&providers)?;
    let mut test = forge_test::Test::new()
        .state(root)
        .resume(session)
        .provider(providers)
        .await?;
    let state = test.client.state(&test.session).await?;
    let mut access = state["session"]["access"].clone();
    access["read_access"] = json!("workspace");
    test.client
        .call(
            Some(&test.session),
            "session.active.configure",
            json!({"access":access}),
        )
        .await?;
    test.client
        .submit(&test.session, "inspect", "Inspect previous work")
        .await?;
    let (next, sink, release) = turns.recv().await.context("inspection never started")?;
    drop(turns);
    assert!(next.context.permissions.is_some());
    let search = call_tool(
        &next,
        "harness_session_search",
        json!({"query":"Recover deletion"}),
    )
    .await?;
    assert!(
        search["items"]
            .as_array()
            .context("missing search results")?
            .iter()
            .any(|item| item["exchange_id"] == completed[0].id),
        "{search}"
    );
    assert!(!search.to_string().contains("private work"), "{search}");
    if let Ok(status) =
        call_tool(&next, "harness_session_status", json!({"session_id":other})).await
    {
        assert!(status.get("items").is_none(), "{status}");
    }
    let selected = json!({"exchange_id":completed[0].id});
    let detail = call_tool(&next, "harness_session_exchange", selected).await?;
    let list = call_tool(&next, "harness_session_exchange_list", json!({})).await?;
    assert_eq!(list["items"][0], detail["items"][0]);
    assert!(
        list["items"][0]["messages"]
            .to_string()
            .contains("Recover deletion labels"),
        "{list}"
    );
    let mut commentary = message(
        &address(&next.scope),
        "progress",
        Some(TestMessageContent::Commentary),
        "Reading the build log",
    );
    let completion = commentary.pop().context("missing commentary completion")?;
    for event in commentary {
        sink.send_wait(activity(event)?).await?;
    }
    let live = || {
        call_tool(
            &next,
            "harness_session_exchange",
            json!({"exchange_id":next.scope.exchange_id}),
        )
    };
    assert!(!live().await?.to_string().contains("Reading the build log"));
    sink.send_wait(activity(completion)?).await?;
    loop {
        let current = live().await?;
        let items = current["items"]
            .as_array()
            .context("missing exchange detail")?;
        if items
            .iter()
            .any(|item| item["kind"] == "commentary" && item["text"] == "Reading the build log")
        {
            break;
        }
        tokio::task::yield_now().await;
    }
    drop(sink);
    let _ = release.send(());
    drop(next);
    settled(&test.store, &test.session, 2)
        .await
        .context("inspection turn did not settle")?;
    test.shutdown().await
}
