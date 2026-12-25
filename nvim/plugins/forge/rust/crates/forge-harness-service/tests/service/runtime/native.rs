//! Capture the request at the adapter boundary while the real owner holds the turn.
use super::super::{Client, descriptor, initialize, service, settled};
use forge_harness::error::{Context, Result};
use forge_harness::protocol::SessionCommand;
use forge_harness::protocol::configuration::{
    ConfigureSession, PermissionChange, PermissionCommand,
};
use forge_harness::protocol::input::SessionStatus;
use forge_harness::{
    session::approvals::document::{
        PermissionDecision, PermissionDocument, serialize_permission_document, set_permission_rule,
    },
    settings::TextGenerationConfig,
};
use forge_provider_api::{
    PromptRequest, TestMessageContent,
    permissions::{PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget},
    turn::{TurnEndReason, TurnOutcome},
};
use forge_test::provider::{
    EventFixtureProvider, activity, address, call_tool, message, native_result,
};
use serde::{Deserialize, Serialize};
use std::time::Duration;
use tokio::sync::{mpsc, oneshot};

type Turn = (
    PromptRequest,
    forge_provider_api::AdapterActivityWriter,
    oneshot::Sender<()>,
);

pub(super) fn capture(providers: &crate::MockProvider) -> Result<mpsc::UnboundedReceiver<Turn>> {
    let (native, turns) = capturing_provider();
    providers.session(crate::with_models(native));
    Ok(turns)
}

fn capturing_provider() -> (
    std::sync::Arc<EventFixtureProvider>,
    mpsc::UnboundedReceiver<Turn>,
) {
    let (started, turns) = mpsc::unbounded_channel();
    let native = EventFixtureProvider::new(
        descriptor(),
        move |request, sink, start, mut cancelled| {
            let started = started.clone();
            async move {
                start.publish_started(1).await?;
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
                        stop_reason: TurnEndReason::Normal,
                    },
                ))
            }
        },
    );
    (native, turns)
}

/// A fresh binding needs every section even when the previous attempt was rejected.
#[tokio::test]
async fn accepted_turns_include_each_context_section_once_per_change() -> Result<()> {
    use forge_provider_api::{
        FailureDisposition, ProviderError, ProviderOperationError, ProviderErrorKind, ProviderOperation,
        ProviderPhase, SessionHistory,
    };
    use std::sync::atomic::{AtomicBool, Ordering};

    let providers = crate::MockProvider::default();
    let (native, mut turns) = capturing_provider();
    let (opened, mut instructions) = mpsc::unbounded_channel();
    native.with_session_open(move |request| {
        if matches!(request.history, SessionHistory::Durable { .. }) {
            let _ = opened.send(request.system_instructions);
        }
        async { Ok(()) }
    });
    let reject = std::sync::Arc::new(AtomicBool::new(false));
    let (rejected, mut attempts) = mpsc::unbounded_channel();
    native.with_pre_dispatch({
        let reject = reject.clone();
        move |request| {
            let refused = !request.tools.is_empty() && reject.swap(false, Ordering::AcqRel);
            if refused {
                let _ = rejected.send(request.context);
            }
            async move {
                if refused {
                    let error = ProviderError::from(
                        ProviderOperationError::new(
                            ProviderOperation::TurnStart,
                            ProviderErrorKind::BindingInvalidated,
                        )
                        .at_phase(
                            ProviderPhase::TransportSetup,
                            FailureDisposition::Invalidated,
                        ),
                    );
                    request.receipt.record_rejected(error.clone()).await?;
                    return Err(error);
                }
                Ok(())
            }
        }
    });
    providers.session(crate::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let sections = |context: &forge_provider_api::forge::PromptSections| {
        (context.permissions.is_some(), context.task.is_some())
    };
    for (prompt, expected) in [("First", (true, true)), ("Unchanged", (false, false))] {
        let submission = test.submit(prompt).await?;
        let (turn, _, release) = turns.recv().await.context("missing turn")?;
        assert_eq!(sections(&turn.context), expected);
        drop(release);
        test.settled(&submission).await?;
    }
    let open = instructions.try_recv()?;
    assert!(open.contains("## Forge context") && !open.contains("Tool approval:"));
    for obsolete in [
        "### Delegation",
        "### Agent tools",
        "agent_*",
        "agent_spawn",
        "<agent",
        "multi-agent",
    ] {
        assert!(
            !open.contains(obsolete),
            "unexpected agent guidance: {obsolete}"
        );
    }
    assert!(open.contains("diff:typescript") && open.contains("diff src/file.ts@branch..master"));
    let owner = Some(test.session.as_str());
    test.client
        .rpc(
            owner,
            PermissionCommand::new(PermissionChange::SetApproval {
                mode: forge_harness::session::ApprovalMode::Deny,
            }),
        )
        .await?;
    reject.store(true, Ordering::Release);
    test.client
        .submit(&test.session, "changed", "Changed permissions")
        .await?;
    let failed = loop {
        let state = test.client.state(&test.session).await?;
        if state.status == SessionStatus::Idle
            && let Some(failed) = state.input.messages.into_iter().next()
            && failed.id.as_str() == "changed"
            && failed.status() == forge_harness::protocol::input::InputStatus::Failed
        {
            break failed;
        }
        tokio::task::yield_now().await;
    };
    let changed = attempts.try_recv()?;
    assert_eq!(sections(&changed), (true, false));
    use forge_harness::protocol::input::{ApplyInput, InputAction};
    let request = ApplyInput::new(
        "retry",
        InputAction::Retry {
            id: failed.id,
            revision: failed.revision,
        },
    );
    test.client.rpc(owner, request).await?;
    let (turn, _, release) = turns.recv().await.context("missing retry")?;
    // Replacing the invalidated binding starts a new record of the context sent to the provider.
    assert_ne!(turn.context.record, changed.record);
    assert_eq!(turn.context.permissions, changed.permissions);
    assert_eq!(sections(&turn.context), (true, true));
    drop(release);
    test.wait_idle().await?;
    test.shutdown().await
}

#[tokio::test]
async fn compaction_restores_standing_context_on_the_next_turn() -> Result<()> {
    use forge_provider_api::{AdapterActivity, Compaction, CompactionState, ThreadEvent};
    let providers = crate::MockProvider::default();
    let mut turns = capture(&providers)?;
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let submission = test.submit("First").await?;
    let (turn, sink, release) = turns.recv().await.context("missing first turn")?;
    sink.send_wait(AdapterActivity::Thread {
        thread_id: turn.thread_id.clone(),
        event: ThreadEvent::CompactionUpdated {
            turn_id: Some(turn.turn_id.clone()),
            compaction: Box::new(Compaction {
                id: "automatic".into(),
                thread_id: turn.thread_id.to_string(),
                state: CompactionState::Completed,
                manual: false,
                started_at_ms: None,
                completed_at_ms: Some(1),
                result: Default::default(),
            }),
        },
    })
    .await?;
    drop(release);
    test.settled(&submission).await?;
    let submission = test.submit("After compaction").await?;
    let (turn, _, release) = turns.recv().await.context("missing post-compaction turn")?;
    assert!(turn.context.permissions.is_some() && turn.context.task.is_some());
    drop(release);
    test.settled(&submission).await?;
    test.shutdown().await
}

/// Antigravity can compact silently, so standing instructions must accompany every prompt.
#[tokio::test]
async fn antigravity_receives_standing_context_on_each_prompt() -> Result<()> {
    let providers = crate::MockProvider::default();
    let root = tempfile::tempdir()?;
    let mut options = initialize(&root)?;
    options.provider.kind = forge_provider_api::ProviderId::new("antigravity")?;
    let mut received = providers.record_turns("antigravity", "fixture-model")?;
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
        let context = received.try_recv()?.context;
        assert!(context.permissions.is_some() && context.task.is_some());
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[derive(Clone, Default, Serialize)]
struct LogFilter {
    #[serde(skip_serializing_if = "Option::is_none")]
    exchange_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    from_ms: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    to_ms: Option<i64>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    events: Vec<&'static str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    limit: Option<usize>,
    #[serde(skip_serializing_if = "Option::is_none")]
    cursor: Option<String>,
}

#[derive(Deserialize)]
struct Page<T> {
    items: Vec<T>,
    next_cursor: Option<String>,
}

#[derive(Deserialize)]
struct LogEntry {
    timestamp_ms: i64,
    event: String,
    payload: LogDiagnostic,
}

#[derive(Deserialize)]
struct LogDiagnostic {
    error: String,
    text: Option<String>,
}

async fn inspect<T: serde::de::DeserializeOwned>(
    turn: &PromptRequest,
    tool: &str,
    request: impl Serialize,
) -> Result<Page<T>> {
    forge_test::provider::query_tool(turn, tool, request).await
}

#[tokio::test]
async fn session_status_reports_the_task_at_the_authenticated_turn_start() -> Result<()> {
    #[derive(Deserialize)]
    struct Status {
        observation: String,
        task: Option<TaskSummary>,
    }
    #[derive(Deserialize)]
    struct TaskSummary {
        title: String,
    }

    let providers = crate::MockProvider::default();
    let mut turns = capture(&providers)?;
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let objective = "Calibrate the greenhouse sensors";
    test.client
        .rpc(Some(&test.session), SessionCommand::goal("calibrate", objective))
        .await?;
    let (turn, _, release) = turns.recv().await.context("goal turn never started")?;
    let page = inspect::<Status>(
        &turn,
        "harness_session_status",
        forge_test::provider::empty_arguments(),
    )
    .await?;
    assert_eq!(page.items[0].observation, "authenticated_turn_start");
    let task = page.items[0]
        .task
        .as_ref()
        .context("turn snapshot omitted the task")?;
    assert_eq!(task.title, objective);
    drop(release);
    test.shutdown().await
}

/// A cursor fixes both the filter and the set of retained records across a log rotation.
#[tokio::test]
async fn session_log_pages_matching_records_from_the_original_snapshot() -> Result<()> {
    let providers = crate::MockProvider::default();
    use std::io::Write;
    let mut turns = capture(&providers)?;
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    test.client
        .submit(&test.session, "inspect", "Read the diagnostic log")
        .await?;
    let (turn, _, release) = turns.recv().await.context("inspection never started")?;
    drop(turns);
    let trace = forge_harness::trace::open(&test.state.path().join("data"))?;
    trace.flush()?;
    let log = std::path::PathBuf::from(trace.session_status(&test.session).path);
    std::fs::create_dir_all(log.parent().context("missing trace directory")?)?;
    #[derive(Serialize)]
    struct TraceRecord<'a> {
        timestamp_ms: i64,
        session_id: &'a str,
        event: &'a str,
        payload: TraceData<'a>,
    }
    #[derive(Serialize)]
    struct TraceData<'a> {
        exchange_id: &'a str,
        text: &'a str,
        error: &'a str,
    }
    let record = |timestamp_ms, event: &str| {
        serde_json::to_string(&TraceRecord {
            timestamp_ms,
            session_id: &test.session,
            event,
            payload: TraceData {
                exchange_id: turn.scope.exchange_id.as_str(),
                text: "private body",
                error: "station offline",
            },
        })
    };
    let from = test
        .store
        .list_exchange(&test.session)?
        .remove(0)
        .created_at_ms;
    let to = from + 1;
    let old = record(from, "fixture.started")?;
    let newest = record(to, "fixture.stopped")?;
    std::fs::write(log.with_extension("jsonl.1"), format!("{old}\n"))?;
    let mut current = std::fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(&log)?;
    writeln!(
        current,
        "{newest}\n{}",
        record(to, "fixture.stopped.detail")?
    )?;
    let mut filter = LogFilter {
        exchange_id: Some(turn.scope.exchange_id.as_str().to_owned()),
        from_ms: Some(from),
        to_ms: Some(to),
        events: vec!["fixture.started", "fixture.stopped"],
        limit: Some(1),
        cursor: None,
    };
    let first = inspect::<LogEntry>(&turn, "harness_session_log", &filter).await?;
    assert_eq!(first.items[0].timestamp_ms, to);
    assert_eq!(first.items[0].event, "fixture.stopped");
    assert_eq!(first.items[0].payload.error, "station offline");
    assert!(first.items[0].payload.text.is_none());
    filter.cursor = Some(first.next_cursor.context("missing continuation")?);
    for invalid in [
        LogFilter {
            to_ms: Some(from),
            ..filter.clone()
        },
        LogFilter {
            from_ms: Some(5),
            to_ms: Some(2),
            ..Default::default()
        },
        LogFilter {
            events: vec![" "],
            ..Default::default()
        },
        LogFilter {
            exchange_id: Some("missing".into()),
            ..Default::default()
        },
    ] {
        if let Ok(result) = call_tool(&turn, "harness_session_log", invalid).await {
            assert!(result.is_failure(), "{}", result.text);
        }
    }
    writeln!(current, "{newest}")?;
    let next = inspect::<LogEntry>(&turn, "harness_session_log", filter).await?;
    assert_eq!(next.items[0].timestamp_ms, from);
    assert_eq!(next.items[0].payload.error, "station offline");
    assert!(next.next_cursor.is_none());
    let _ = release.send(());
    drop(turn);
    settled(&test.store, &test.session, 1).await?;
    test.shutdown().await
}

fn generation_config(root: &tempfile::TempDir, effort: Option<&str>) -> TextGenerationConfig {
    TextGenerationConfig {
        data_root: root.path().join("data"),
        provider: forge_provider_api::ProviderLaunch {
            kind: descriptor().kind,
            command: Vec::new(),
        },
        model: "fixture-model".into(),
        reasoning_effort: effort.map(str::to_owned),
        service_tier: Default::default(),
    }
}

/// Observe naming separately from the interactive session, including its selected effort.
fn naming_provider(
    providers: &crate::MockProvider,
) -> Result<mpsc::UnboundedReceiver<PromptRequest>> {
    let (submitted, prompts) = mpsc::unbounded_channel();
    let native = EventFixtureProvider::new(descriptor(), move |request, sink, start, _| {
        let submitted = submitted.clone();
        async move {
            start.publish_started(1).await?;
            let _ = submitted.send(request.clone());
            for event in message(
                &address(&request.scope),
                "title",
                Some(TestMessageContent::Response),
                "TabLabels",
            ) {
                sink.send_wait(activity(event)?).await?;
            }
            Ok(native_result(
                &request,
                TurnOutcome::Completed {
                    stop_reason: TurnEndReason::Normal,
                },
            ))
        }
    });
    providers.generation(crate::with_models(native));
    Ok(prompts)
}

#[tokio::test]
async fn session_name_uses_utility_and_limits_automatic_naming_to_the_opening() -> Result<()> {
    use forge_harness::{
        harness::sessions::SessionViewReply, session::timeline::ViewRequest,
    };
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let mut prompts = naming_provider(&test.providers)?;
    test.provider().respond("Earlier response").await?;
    let first = test.chat("Review the parser").await?;
    let question = format!("Fix tab labels {}", "界".repeat(1009));
    let answer = format!("Latest response {}", "界".repeat(1008));
    test.provider()
        .respond(format!("{answer}reply tail"))
        .await?;
    test.chat(&format!("{question}prompt tail")).await?;
    for opening_exchange_id in [Some(first.id), None] {
        let rename = opening_exchange_id.is_none();
        let request = ViewRequest::SessionName {
            generation: Box::new(generation_config(&test.state, Some("low"))),
            opening_exchange_id,
        };
        let reply = test
            .client
            .service
            .document(Some(test.session.clone()), request)
            .await?;
        assert!(matches!(reply, SessionViewReply::Generated { text } if text == "TabLabels"));
        let prompt = prompts.try_recv().context("missing Utility request")?;
        assert!(
            matches!(prompt.configuration.model.reasoning, forge_provider_api::ReasoningSelection::Level(level) if level == "low")
        );
        assert!(prompt.tools.is_empty() && prompt.tool_endpoint.is_none());
        assert!(prompt.attachments.is_empty());
        let mut expected = String::from("Conversation:\nUser: Review the parser");
        if rename {
            expected.push_str("\n\nAssistant: Earlier response");
            expected.push_str(&format!("\n\nUser: {question}\n\nAssistant: {answer}"));
        }
        assert_eq!(prompt.input.label(), expected);
    }
    test.shutdown().await
}

struct GenerationProbe {
    opens: mpsc::UnboundedReceiver<()>,
    prompts: mpsc::UnboundedReceiver<(forge_provider_api::session::ModelSelection, bool, bool)>,
    closes: mpsc::UnboundedReceiver<forge_provider_api::session::BindingId>,
    release: std::sync::Arc<tokio::sync::Notify>,
}

fn generation_probe(providers: &crate::MockProvider) -> Result<GenerationProbe> {
    use std::sync::Arc;
    use tokio::sync::Notify;
    let (opened, opens) = mpsc::unbounded_channel();
    let (submitted, prompts) = mpsc::unbounded_channel();
    let (closed, closes) = mpsc::unbounded_channel();
    let release = Arc::new(Notify::new());
    let held = release.clone();
    let native = EventFixtureProvider::new(descriptor(), move |request, sink, start, _| {
        let submitted = submitted.clone();
        async move {
            start.publish_started(1).await?;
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
                    stop_reason: TurnEndReason::Normal,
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
    providers.generation(crate::with_models(native));
    Ok(GenerationProbe {
        opens,
        prompts,
        closes,
        release,
    })
}

/// Open only on input demand. The result is usable while native close is held.
#[tokio::test]
async fn isolated_generation_submits_only_on_demand_and_returns_before_collection() -> Result<()> {
    let providers = crate::MockProvider::default();
    use forge_harness::{background::CancellationToken, session::provider::TextGeneration};

    let root = tempfile::tempdir()?;
    let host = crate::service_with(&providers);
    let GenerationProbe {
        mut opens,
        mut prompts,
        mut closes,
        release,
    } = generation_probe(&providers)?;
    let config = generation_config(&root, Some("low"));
    let workspace = root.path().to_string_lossy();
    let purpose = TextGeneration::CommitMessage;
    assert!(opens.try_recv().is_err());
    assert!(prompts.try_recv().is_err());
    let text = host
        .sessions
        .generate_text(
            config,
            &workspace,
            purpose,
            "Staged diff",
            CancellationToken::new(),
        )
        .await?;
    assert_eq!(text, "fix: retain edits");
    opens.recv().await.context("generation did not open")?;
    let (model, empty_tools, no_endpoint) =
        prompts.recv().await.context("generation did not submit")?;
    assert_eq!(model.model.as_deref(), Some("fixture-model"));
    assert!(
        matches!(model.reasoning, forge_provider_api::ReasoningSelection::Level(ref level) if level == "low")
    );
    assert!(empty_tools && no_endpoint);
    closes
        .recv()
        .await
        .context("missing temporary session close")?;
    release.notify_one();
    host.sessions.shutdown(Duration::from_secs(5)).await?;
    assert!(
        opens.try_recv().is_err(),
        "opened an unrequested utility conversation"
    );
    assert!(prompts.try_recv().is_err());
    assert!(closes.try_recv().is_err());
    Ok(())
}

#[tokio::test]
async fn isolated_generation_rejects_missing_models_and_cancels_in_flight() -> Result<()> {
    let providers = crate::MockProvider::default();
    use forge_harness::{background::CancellationToken, session::provider::TextGeneration};
    let root = tempfile::tempdir()?;
    let host = crate::service_with(&providers);
    let (submitted, mut prompts) = mpsc::unbounded_channel();
    let native =
        EventFixtureProvider::new(descriptor(), move |request, _, start, mut cancelled| {
            let submitted = submitted.clone();
            async move {
                start.publish_started(1).await?;
                let _ = submitted.send(());
                cancelled
                    .wait_for(|flag| *flag)
                    .await
                    .expect("native cancellation handle");
                Ok(native_result(&request, TurnOutcome::Interrupted))
            }
        });
    providers.generation(crate::with_models(native));
    let workspace = root.path().to_string_lossy();
    let config = generation_config(&root, None);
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
    let task = host
        .sessions
        .generate_text(config, &workspace, purpose, "diff", cancel.clone());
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
    let policy = root.path().join("permissions.toml");
    use PermissionDecision::{Allow, Deny};
    write_policy(
        &policy,
        &[
            ("read", "*", Allow),
            ("read", "private.rs", Deny),
            ("edit", "*", Allow),
        ],
    )?;
    options.permission_file = Some(policy.display().to_string());
    forge_test::checks::empty_config(&root)?;
    for file in ["private.rs", "source.rs"] {
        std::fs::write(root.path().join(file), "pub fn existing() {}\n")?;
    }
    let (session, store) = client.open_with(options).await?;
    client
        .rpc(
            Some(&session),
            SessionCommand::plan("plan", "Revise the public function"),
        )
        .await?;
    let (turn, _, release) = turns.recv().await.context("planning never started")?;
    drop(turns);
    let plan = store.list_plan(&session)?.pop().context("no plan")?;
    let files = forge_history::state::directory(&root.path().join("data"))
        .join("plan-workspaces")
        .join(&session)
        .join(plan.id)
        .join("files");
    #[derive(Serialize)]
    struct CaptureFile {
        path: &'static str,
        #[serde(skip_serializing_if = "Option::is_none")]
        destination: Option<&'static str>,
    }
    let capture = |path, destination| {
        let request = CaptureFile { path, destination };
        call_tool(&turn, "plan_capture_file", request)
    };
    for invalid in [
        capture("private.rs", None),
        capture("source.rs", Some("elsewhere.rs")),
    ] {
        let _ = invalid.await;
        for file in ["private.rs", "source.rs", "elsewhere.rs"] {
            assert!(!files.join(file).exists(), "unauthorized capture of {file}");
        }
    }
    let proposal = files.join("source.rs");
    let capture = || capture("source.rs", None);
    let output = capture().await?;
    assert!(
        std::fs::read_to_string(&proposal)
            .with_context(|| output.text)?
            .contains("pub fn existing();")
    );
    std::fs::write(&proposal, "pub fn edited();\n")?;
    capture().await?;
    assert_eq!(std::fs::read_to_string(&proposal)?, "pub fn edited();\n");
    client.cancel_turn(&session).await?;
    let _ = release.send(());
    drop(turn);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// Review reports with writes off and keep workspace writes disabled after approval.
#[tokio::test]
async fn report_create_waits_for_exact_review_and_preserves_existing_reports() -> Result<()> {
    use forge_harness::protocol::approval::{ApprovalAnswer, PermissionApprovalRequest, Resolve};

    #[derive(Deserialize)]
    struct Review {
        kind: String,
        data: PermissionApprovalRequest,
    }
    #[derive(Serialize)]
    struct Draft<'text> {
        kind: &'text str,
        name: &'text str,
        content: &'text str,
    }

    let providers = crate::MockProvider::default();
    let root = tempfile::tempdir()?;
    let config = tempfile::tempdir()?;
    let mut turns = capture(&providers)?;
    let host = crate::service_with(&providers);
    let mut client = Client::new(&host);
    let mut options = initialize(&root)?;
    options.config_dir = Some(config.path().display().to_string());
    let (session, store) = client.open_with(options).await?;
    let mut access = store
        .load_session(&session)?
        .context("missing session")?
        .access;
    access.write_access = forge_provider_api::access::WriteScope::Off;
    client
        .rpc(Some(&session), ConfigureSession::default().access(access))
        .await?;
    client
        .rpc(
            Some(&session),
            PermissionCommand::new(PermissionChange::SetApproval {
                mode: forge_provider_api::approval::ApprovalMode::Allow,
            }),
        )
        .await?;
    client
        .submit(&session, "file-report", "File a report")
        .await?;
    let (turn, _, release) = turns.recv().await.context("no report turn")?;
    for (kind, initial_choice) in [("bug", "cancel"), ("feat", "deny_once")] {
        let destination = config.path().join("reports").join(kind).join("example.md");
        for (content, choice) in [
            ("# Draft\n", initial_choice),
            ("# Reviewed\n", "allow_once"),
        ] {
            let call = call_tool(
                &turn,
                "report_create",
                Draft {
                    kind,
                    name: "example.md",
                    content,
                },
            );
            tokio::pin!(call);
            let request = {
                let review = client
                    .wait_for_event::<Review>(|_, update| update.kind == "approval_requested");
                tokio::pin!(review);
                tokio::select! {
                    request = &mut review => request?.data,
                    early = &mut call => forge_harness::bail!("report call completed before review: {early:?}"),
                }
            };
            assert!(!destination.exists());
            assert_eq!(request.targets[0].detail, content);
            client
                .rpc(
                    Some(&session),
                    Resolve {
                        approval_id: request.request_id.into(),
                        answer_list: vec![ApprovalAnswer {
                            item_id: request.targets[0].target_id.as_str().into(),
                            choice_id: choice.into(),
                        }],
                    },
                )
                .await?;
            let reply = call.await?;
            assert!(!reply.is_failure(), "{}", reply.text);
            if choice == "allow_once" {
                assert_eq!(std::fs::read_to_string(&destination)?, content);
            } else {
                assert!(!destination.exists());
            }
        }
        let duplicate = call_tool(
            &turn,
            "report_create",
            Draft {
                kind,
                name: "example.md",
                content: "# Replacement\n",
            },
        )
        .await?;
        assert!(duplicate.is_failure());
        assert_eq!(std::fs::read_to_string(destination)?, "# Reviewed\n");
    }
    let decision = authorize(
        &turn,
        PermissionTarget::Write {
            path: "notes.txt".into(),
        },
    )
    .await;
    assert!(
        matches!(decision, PermissionResponse::Deny { .. }),
        "{decision:?}"
    );
    drop(release);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// Saved rules and the current write scope apply to actual provider callbacks.
#[tokio::test]
async fn native_permissions_enforce_write_scope_and_distinguish_host_tools() -> Result<()> {
    let root = tempfile::tempdir()?;
    let (client, (turn, _, release)) = restricted_turn(&root).await?;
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
    drop(release);
    client
        .service
        .sessions
        .shutdown(Duration::from_secs(5))
        .await
}

#[tokio::test]
async fn restricted_commands_report_the_policy_that_denied_them() -> Result<()> {
    let root = tempfile::tempdir()?;
    let (client, (turn, _, release)) = restricted_turn(&root).await?;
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
            forge_harness::bail!("expected a command refusal for {command}, got {response:?}");
        };
        assert!(reason.contains(expected), "{command}: {reason}");
    }
    drop(release);
    client
        .service
        .sessions
        .shutdown(Duration::from_secs(5))
        .await
}

fn write_policy(path: &std::path::Path, rules: &[(&str, &str, PermissionDecision)]) -> Result<()> {
    let mut policy = PermissionDocument {
        schema: None,
        permission: Default::default(),
    };
    for &(category, pattern, decision) in rules {
        set_permission_rule(&mut policy, category, pattern, decision)?;
    }
    std::fs::write(path, serialize_permission_document(&policy)?)?;
    Ok(())
}

async fn restricted_turn(root: &tempfile::TempDir) -> Result<(Client, Turn)> {
    let providers = crate::MockProvider::default();
    let mut turns = capture(&providers)?;
    let host = crate::service_with(&providers);
    let mut client = Client::new(&host);
    let mut options = initialize(root)?;
    let policy = root.path().join("permissions.toml");
    use PermissionDecision::{Allow, Deny};
    write_policy(
        &policy,
        &[
            ("bash", "gh *", Deny),
            ("edit", "*", Allow),
            ("tool", "harness_config", Deny),
        ],
    )?;
    options.permission_file = Some(policy.display().to_string());
    let (session, store) = client.open_with(options).await?;
    let session = session.as_str();
    let mut access = store
        .load_session(session)?
        .context("missing session")?
        .access;
    access.write_access = forge_provider_api::access::WriteScope::Off;
    client
        .rpc(Some(session), ConfigureSession::default().access(access))
        .await?;
    client
        .rpc(
            Some(session),
            PermissionCommand::new(PermissionChange::SetApproval {
                mode: forge_harness::session::ApprovalMode::Deny,
            }),
        )
        .await?;
    client
        .submit(session, "policy", "Review the workspace")
        .await?;
    let turn = turns.recv().await.context("turn never started")?;
    Ok((client, turn))
}

/// Search, list and direct lookup must describe the same completed exchange.
#[tokio::test]
async fn session_inspection_finds_the_same_exchange_by_search_list_and_id() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut original = forge_test::SessionFixture::builder().open().await?;
    let completed = original.chat("Recover deletion labels").await?;
    let root = original.state.clone();
    let session = original.session.clone();
    original.shutdown().await?;
    let other = private_session(&root).await?;
    let mut turns = capture(&providers)?;
    let mut test = forge_test::SessionFixture::builder()
        .state(root)
        .resume(session)
        .provider(providers)
        .open()
        .await?;
    let mut access = test
        .store
        .load_session(&test.session)?
        .context("missing session")?
        .access;
    access.read_access = forge_provider_api::access::DirectoryScope::Workspace;
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().access(access),
        )
        .await?;
    let submission = test.submit("Inspect previous work").await?;
    let (next, _, release) = turns.recv().await.context("inspection never started")?;
    #[derive(Serialize)]
    struct Search<'a> {
        query: &'a str,
    }
    #[derive(Deserialize)]
    struct Hit {
        exchange_id: Option<String>,
        excerpt: String,
    }
    let search = inspect::<Hit>(
        &next,
        "harness_session_search",
        Search {
            query: "Recover deletion",
        },
    )
    .await?;
    assert!(
        search
            .items
            .iter()
            .any(|item| item.exchange_id.as_ref() == Some(&completed.id))
    );
    assert!(
        search
            .items
            .iter()
            .all(|item| !item.excerpt.contains("private work"))
    );
    #[derive(Serialize)]
    struct SessionTarget {
        session_id: String,
    }
    let target = SessionTarget { session_id: other };
    if let Ok(status) = call_tool(&next, "harness_session_status", target).await {
        assert!(status.is_failure(), "{}", status.text);
    }

    let detail = inspect::<ExchangeItem>(
        &next,
        "harness_session_exchange",
        ExchangeTarget {
            exchange_id: &completed.id,
        },
    )
    .await?;
    let list = inspect::<ExchangeItem>(
        &next,
        "harness_session_exchange_list",
        forge_test::provider::empty_arguments(),
    )
    .await?;
    assert_eq!(list.items[0], detail.items[0]);
    assert_eq!(list.items[0].exchange_id.as_ref(), Some(&completed.id));
    assert!(
        list.items[0]
            .messages
            .iter()
            .any(|message| message.text.contains("Recover deletion labels"))
    );
    drop(release);
    test.settled(&submission).await?;
    test.shutdown().await
}

#[derive(Serialize)]
struct ExchangeTarget<'a> {
    exchange_id: &'a str,
}

#[derive(Debug, Deserialize, PartialEq)]
struct ExchangeItem {
    exchange_id: Option<String>,
    #[serde(default)]
    messages: Vec<ExchangeMessage>,
    kind: Option<String>,
    text: Option<String>,
}

#[derive(Debug, Deserialize, PartialEq)]
struct ExchangeMessage {
    text: String,
}

async fn private_session(root: &tempfile::TempDir) -> Result<String> {
    let other_service = service();
    let mut other_client = Client::new(&other_service);
    let elsewhere = tempfile::tempdir()?;
    let mut outside = initialize(root)?;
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
    Ok(other)
}

#[tokio::test]
async fn live_inspection_exposes_only_finished_commentary() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut turns = capture(&providers)?;
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let submission = test.submit("Inspect this exchange").await?;
    let (next, sink, release) = turns.recv().await.context("inspection never started")?;
    let mut commentary = message(
        &address(&next.scope),
        "progress",
        Some(TestMessageContent::Commentary),
        "Reading the build log",
    );
    let finished_commentary = commentary.pop().context("missing final commentary event")?;
    for event in commentary {
        sink.send_wait(activity(event)?).await?;
    }
    let live = || {
        inspect::<ExchangeItem>(
            &next,
            "harness_session_exchange",
            ExchangeTarget {
                exchange_id: next.scope.exchange_id.as_str(),
            },
        )
    };
    let has_commentary = |page: &Page<ExchangeItem>| {
        page.items.iter().any(|item| {
            item.kind.as_deref() == Some("commentary")
                && item.text.as_deref() == Some("Reading the build log")
        })
    };
    assert!(!has_commentary(&live().await?));
    sink.send_wait(activity(finished_commentary)?).await?;
    while !has_commentary(&live().await?) {
        tokio::task::yield_now().await;
    }
    drop(sink);
    drop(release);
    test.settled(&submission).await?;
    test.shutdown().await
}
