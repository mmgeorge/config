use super::{
    Client, Context, Duration, EventFixtureProvider, Result, descriptor, install, json, service,
    settled,
};
use forge_harness::exchange::ExchangeState;
use forge_provider_api::permissions::{
    PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
};
use forge_provider_fixtures::{call_tool, native_result, wait_gate};

#[tokio::test]
async fn permission_refresh_updates_writes_without_disabling_unrelated_control_tools() -> Result<()>
{
    let root = tempfile::tempdir()?;
    std::fs::write(root.path().join(".forge.json"), r#"{"checks":[]}"#)?;
    let mut initialization = super::super::initialize(&root)?;
    let path = root.path().join("policy.json");
    initialization.permission_file = Some(path.display().to_string());
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let gate = std::sync::Arc::new(tokio::sync::Semaphore::new(0));
    let release = gate.clone();
    let native =
        EventFixtureProvider::new(descriptor(), move |request, _sink, start, _cancelled| {
            let started = started.clone();
            let gate = gate.clone();
            async move {
                start.observed(1).await?;
                let _ = started.send(request.clone());
                wait_gate(&gate).await?;
                Ok(native_result(
                    &request,
                    forge_provider_api::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                ))
            }
        });

    let _registration = install(&root, native)?;
    let service = service();
    let mut client = Client::new(&service);
    let opened = service.open_session(1, initialization).await?;
    let session = opened.result().context("opening failed")?["session"]["id"]
        .as_str()
        .context("missing session")?;
    service
        .sessions
        .start_provider_session(session, &client.sink)
        .await?;
    std::fs::write(
        &path,
        r#"{"permission":{"edit":{".":"allow","blocked.md":"deny"}}}"#,
    )?;

    client.submit(session, "write", "Write the file").await?;
    let request = tokio::time::timeout(Duration::from_secs(2), starts.recv())
        .await
        .context("the admitted prompt never reached the provider")?
        .context("provider request sender closed")?;
    let authorize = |id: &str, file: &str| {
        request.permissions.authorize(
            &request.scope,
            PermissionRequest {
                id: id.to_owned(),
                provider: forge_provider_api::ProviderId::new("mock").unwrap(),
                subject: PermissionSubject::Unattached,
                reason: None,
                target_list: vec![PermissionTarget::Write {
                    path: file.to_owned(),
                }],
            },
        )
    };
    let allowed = authorize("before-allow", "allowed.md").await;
    let blocked = authorize("before-deny", "blocked.md").await;

    call_tool(&request, "check_definition_list", json!({})).await?;
    std::fs::write(
        &path,
        r#"{"permission":{"bash":{"git checkout":"deny"},"edit":{".":"allow","blocked.md":"deny"}}}"#,
    )?;
    let read = request
        .permissions
        .authorize(
            &request.scope,
            PermissionRequest {
                id: "notes".into(),
                provider: forge_provider_api::ProviderId::new("mock").unwrap(),
                subject: PermissionSubject::Unattached,
                reason: None,
                target_list: vec![PermissionTarget::Read {
                    path: "notes.md".into(),
                }],
            },
        )
        .await;

    call_tool(&request, "check_definition_list", json!({})).await?;
    // A subsequent edit reverses the decisions for the very same paths on this turn.
    std::fs::write(
        &path,
        r#"{"permission":{"edit":{".":"allow","allowed.md":"deny"}}}"#,
    )?;
    let now_allowed = authorize("after-allow", "blocked.md").await;
    let now_blocked = authorize("after-deny", "allowed.md").await;
    release.add_permits(1);
    service.sessions.shutdown(Duration::from_secs(5)).await?;
    assert!(matches!(allowed, PermissionResponse::Allow), "{allowed:?}");
    assert!(
        matches!(blocked, PermissionResponse::Deny { .. }),
        "{blocked:?}"
    );
    assert!(matches!(read, PermissionResponse::Allow), "{read:?}");
    assert!(
        matches!(now_allowed, PermissionResponse::Allow),
        "{now_allowed:?}"
    );
    assert!(
        matches!(now_blocked, PermissionResponse::Deny { .. }),
        "{now_blocked:?}"
    );
    Ok(())
}

#[tokio::test]
async fn rejected_replay_reports_failure_but_commits_the_new_write_scope() -> Result<()> {
    let root = tempfile::tempdir()?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    client.hold_turn(&session).await?;
    client
        .mock(
            &session,
            json!({"operation":"script","script":{
                "steps":[], "terminal":{"rejected_before_dispatch":"rejected"}
            }}),
        )
        .await?;
    let result = client
        .call(
            Some(&session),
            "session.active.permission.set",
            json!({
                "operation_id":"reject-replay","change":{"kind":"toggle_write_enabled"}
            }),
        )
        .await?;
    assert_eq!(result["state"], "failed", "{result}");
    assert!(result["error_code"].is_string(), "{result}");
    let exchanges = settled(&store, &session, 1).await?;
    assert_eq!(exchanges[0].turn.len(), 1);
    client
        .submit(&session, "next", "Continue read-only")
        .await?;
    let exchanges = settled(&store, &session, 2).await?;
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    assert_eq!(exchanges[1].turn[0].access_label(), Some("rx"));
    service.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn changing_model_during_native_compaction_hides_its_unconfirmed_row() -> Result<()> {
    let root = tempfile::tempdir()?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    client
        .mock(
            &session,
            json!({"operation":"script","script":{"steps":[
        {"kind":"compaction_started","id":"native-compaction"},
        {"kind":"barrier","id":"compacting"}
    ],"terminal":"completed"}}),
        )
        .await?;
    client
        .submit(&session, "prompt", "Keep working after changing models")
        .await?;
    client
        .mock(&session, json!({"operation":"wait","id":"compacting"}))
        .await?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    client
        .call(
            Some(&session),
            "session.active.configure",
            json!({"model":"mock-alternate"}),
        )
        .await?;
    let exchanges = settled(&store, &session, 1).await?;
    assert_eq!(exchanges[0].turn.len(), 2);
    let compaction = exchanges[0]
        .compactions()
        .next()
        .context("missing interrupted compaction")?;
    assert_eq!(compaction.id, "native-compaction");
    assert_eq!(
        compaction.state,
        forge_provider_api::CompactionState::Unconfirmed
    );
    assert_eq!(
        compaction
            .result
            .error
            .map(forge_provider_api::ProviderFailure::kind),
        Some(forge_provider_api::ProviderFailureKind::Cancelled)
    );
    let text = client.transcript(&session).await?;
    assert!(!text.contains("Context compaction"), "{text}");
    service.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn stop_supersedes_a_write_scope_change_before_the_replacement_turn() -> Result<()> {
    use forge_harness::session::{SessionStore, WriteScope};
    let root = tempfile::tempdir()?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    client.hold_turn(&session).await?;
    client
        .mock(&session, json!({"operation":"hold_interrupt"}))
        .await?;
    let mut editor = Client::new(&service);
    let change = client.request(
        Some(&session),
        "session.active.permission.set",
        json!({
            "operation_id":"write-scope", "change":{"kind":"toggle_write_enabled"}
        }),
    );
    let stop = async {
        tokio::time::sleep(Duration::from_secs(1)).await;
        editor.stop(&session, "stop-settings").await
    };
    let (change, _) = tokio::try_join!(change, stop)?;
    assert_ne!(change["result"]["state"], "completed", "{change}");
    let exchanges = settled(&store, &session, 1).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    assert_eq!(exchanges[0].turn.len(), 1);
    assert_eq!(
        store
            .load_session(&session)?
            .context("missing session")?
            .access
            .write_access,
        WriteScope::Workspace
    );
    tokio::time::sleep(Duration::from_secs(30)).await;
    service.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn write_scope_replay_waits_for_admitted_tools_and_preserves_input() -> Result<()> {
    use forge_harness::session::SessionStore;
    use forge_provider_api::testing::{
        TestHoldId, TestMessageContent, TestPromptScript, TestPromptStep, TestPromptTerminal,
        TestToolEvent,
    };

    let root = tempfile::tempdir()?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    let written = root.path().join("written.txt");
    let path = written.to_string_lossy().into_owned();
    let tool = forge_provider_api::ItemId::new("in-flight")?;
    let script = TestPromptScript {
        acceptance: Default::default(),
        steps: vec![
            TestPromptStep::FileWrite {
                path: path.clone(),
                text: "first".into(),
            },
            TestPromptStep::ToolEvent {
                id: tool.clone(),
                event: TestToolEvent::Announced {
                    descriptor: forge_provider_api::ToolDescriptor {
                        name: "fixture_tool".into(),
                        title: "Approved operation".into(),
                        semantics: Default::default(),
                        arguments: forge_provider_api::InspectableArguments::new(json!({})),
                    },
                },
            },
            TestPromptStep::ToolEvent {
                id: tool.clone(),
                event: TestToolEvent::ExecutionStarted,
            },
            TestPromptStep::Message {
                content: TestMessageContent::Response,
                text: "Reply from the replaced turn".into(),
            },
            TestPromptStep::Barrier {
                id: TestHoldId::new("while-tool-runs")?,
            },
            TestPromptStep::ToolEvent {
                id: tool.clone(),
                event: TestToolEvent::Completed {
                    outcome: forge_provider_api::ToolOutcome::Succeeded,
                },
            },
            TestPromptStep::Barrier {
                id: TestHoldId::new("after-tool")?,
            },
        ],
        terminal: TestPromptTerminal::Completed,
    };
    client
        .mock(&session, json!({"operation":"script","script":script}))
        .await?;
    let attachment = root.path().join("input.txt");
    std::fs::write(&attachment, "attached evidence")?;
    let original = "Keep my original request";
    client
        .call(
            Some(&session),
            "session.active.input.apply",
            json!({
                "id":"original", "action":{"kind":"submit","message":{
                    "id":"original","text":original,"intent":"auto","attachments":[attachment]
                }}
            }),
        )
        .await?;
    client
        .mock(&session, json!({"operation":"wait","id":"while-tool-runs"}))
        .await?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    let before = store
        .load_session(&session)?
        .context("session missing")?
        .provider_session_id;
    assert!(before.is_some());
    client
        .mock(
            &session,
            json!({"operation":"script","script":{
                "steps":[{"kind":"barrier","id":"replacement"}], "terminal":"completed"
            }}),
        )
        .await?;
    let mut editor = Client::new(&service);
    let change = editor.call(
        Some(&session),
        "session.active.permission.set",
        json!({
            "operation_id":"active-write-toggle","change":{"kind":"toggle_write_enabled"}
        }),
    );
    tokio::pin!(change);
    tokio::select! {
        result = &mut change => anyhow::bail!("policy changed before admitted tool settled: {result:?}"),
        _ = tokio::time::sleep(Duration::from_secs(1)) => {}
    }
    client
        .mock(
            &session,
            json!({"operation":"release","id":"while-tool-runs"}),
        )
        .await?;
    let replay = client
        .mock(&session, json!({"operation":"wait","id":"replacement"}))
        .await?;
    let prompt = replay["prompt"]
        .as_str()
        .context("replacement prompt missing")?;
    assert!(
        prompt.contains(original) && prompt.contains("input.txt"),
        "{prompt}"
    );
    assert_eq!(change.await?["state"], "completed");
    client
        .mock(&session, json!({"operation":"release","id":"replacement"}))
        .await?;
    let exchanges = settled(&store, &session, 1).await?;
    let exchange = &exchanges[0];
    assert_eq!(exchange.prompt, original);
    assert!(exchange.response().is_none());
    assert!(
        exchange.turn[0]
            .messages()
            .iter()
            .any(|message| message.text() == "Reply from the replaced turn")
    );
    let scopes: Vec<_> = exchange
        .turn
        .iter()
        .map(|turn| turn.access_label())
        .collect();
    assert_eq!(scopes, [Some("rxw"), Some("rx")]);
    assert_eq!(std::fs::read_to_string(written)?, "first");
    assert_eq!(
        store
            .load_session(&session)?
            .context("session missing")?
            .provider_session_id,
        before
    );
    service.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn failed_reconfiguration_stop_releases_the_parked_exchange() -> Result<()> {
    use forge_provider_api::{
        ProviderError, ProviderFailureKind, ProviderOperation, turn::TurnOutcome,
    };
    let root = tempfile::tempdir()?;
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let native = EventFixtureProvider::new(
        descriptor(),
        move |request, _, start, mut cancelled| {
            let started = started.clone();
            async move {
                start.observed(1).await?;
                let _ = started.send(());
                let interrupted = matches!(request.input.user_input(),Some(forge_provider_api::PromptInput::Text(text)) if text == "Hold this turn");
                let outcome = if interrupted {
                    let _ = cancelled.wait_for(|cancelled| *cancelled).await;
                    TurnOutcome::Interrupted
                } else {
                    TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    }
                };
                Ok(native_result(&request, outcome))
            }
        },
    );
    let failing = std::sync::Mutex::new(None);
    native.with_interrupt_settlement(move |binding| {
        let first = failing
            .lock()
            .unwrap()
            .get_or_insert_with(|| binding.clone())
            == &binding;
        async move {
            if first {
                return Err(ProviderError::failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderFailureKind::Transport,
                ));
            }
            Ok(())
        }
    });
    let _registration = install(&root, native)?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    client
        .submit(&session, "original", "Hold this turn")
        .await?;
    starts.recv().await.context("original never started")?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    let response = client
        .request(
            Some(&session),
            "session.active.configure",
            json!({"effort":"high"}),
        )
        .await?;
    assert!(response["error"].is_object(), "{response}");
    tokio::time::sleep(Duration::from_secs(60)).await;
    let history = store.list_exchange(&session)?;
    assert_eq!(history[0].state(), ExchangeState::Failed);
    assert!(history[0].finalization_error.is_some());
    assert!(history[0].execution_started_at_ms().is_none());
    client
        .submit(&session, "next", "Prompt after restart")
        .await?;
    tokio::time::sleep(Duration::from_secs(30)).await;
    assert_eq!(
        store.list_exchange(&session)?[1].state(),
        ExchangeState::Complete
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}
