use super::{Client, Context, Duration, Result, descriptor, json, normal_completion, settled};
use forge_harness::exchange::ExchangeState;
use forge_provider_api::permissions::{
    PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
};
use forge_provider_api::testing::{TestPromptStep, TestPromptTerminal, TestToolEvent};
use forge_test::provider::{
    call_tool, held_provider,
    step::{barrier, response, write_file},
};

async fn authorize(
    request: &forge_provider_api::PromptRequest,
    id: &str,
    target: PermissionTarget,
) -> PermissionResponse {
    request
        .permissions
        .authorize(
            &request.scope,
            PermissionRequest {
                id: id.to_owned(),
                provider: forge_provider_api::ProviderId::new("mock").unwrap(),
                subject: PermissionSubject::Unattached,
                reason: None,
                target_list: vec![target],
            },
        )
        .await
}

async fn assert_write_policy(
    request: &forge_provider_api::PromptRequest,
    allowed: &str,
    denied: &str,
) {
    let write = |file: &str| PermissionTarget::Write { path: file.into() };
    let allow = authorize(request, &format!("allow-{allowed}"), write(allowed)).await;
    let deny = authorize(request, &format!("deny-{denied}"), write(denied)).await;
    assert!(matches!(allow, PermissionResponse::Allow), "{allow:?}");
    assert!(matches!(deny, PermissionResponse::Deny { .. }), "{deny:?}");
}

#[tokio::test]
async fn permission_refresh_updates_writes_without_disabling_unrelated_control_tools() -> Result<()>
{
    let root = tempfile::tempdir()?;
    std::fs::write(root.path().join(".forge.json"), r#"{"checks":[]}"#)?;
    let mut initialization = super::super::initialize(&root)?;
    let path = root.path().join("policy.json");
    initialization.permission_file = Some(path.display().to_string());
    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(descriptor());
    providers.session(crate::with_models(native)?);
    let service = crate::service_with(&providers);
    let mut client = Client::new(&service);
    let (session, _store) = client.open_with(initialization).await?;

    std::fs::write(
        &path,
        r#"{"permission":{"edit":{".":"allow","blocked.md":"deny"}}}"#,
    )?;
    client.submit(&session, "write", "Write the file").await?;
    let turn = turns.recv().await.context("provider request missing")?;
    let request = &turn.request;
    assert_write_policy(request, "allowed.md", "blocked.md").await;
    call_tool(request, "check_definition_list", json!({})).await?;

    std::fs::write(
        &path,
        r#"{"permission":{"bash":{"git checkout":"deny"},"edit":{".":"allow","blocked.md":"deny"}}}"#,
    )?;
    let read = authorize(
        request,
        "notes",
        PermissionTarget::Read {
            path: "notes.md".into(),
        },
    )
    .await;
    assert!(matches!(read, PermissionResponse::Allow), "{read:?}");
    call_tool(request, "check_definition_list", json!({})).await?;

    std::fs::write(
        &path,
        r#"{"permission":{"edit":{".":"allow","allowed.md":"deny"}}}"#,
    )?;
    assert_write_policy(request, "blocked.md", "allowed.md").await;
    turn.finish(normal_completion())?;
    service.sessions.shutdown(Duration::from_secs(5)).await
}

pub(super) fn toggle_write() -> serde_json::Value {
    json!({"operation_id":"write-scope","change":{"kind":"toggle_write_enabled"}})
}

#[tokio::test]
async fn rejected_replay_reports_failure_but_commits_the_new_write_scope() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let session = &test.session;
    let client = &mut test.client;
    client.hold_turn(session).await?;
    client
        .provider(session)
        .outcome(
            [],
            TestPromptTerminal::RejectedBeforeDispatch(
                forge_provider_api::ProviderFailureKind::Rejected,
            ),
        )
        .await?;
    let result = client
        .call(
            Some(session),
            "session.active.permission.set",
            toggle_write(),
        )
        .await?;
    assert_eq!(result["state"], "failed", "{result}");
    assert!(result["error_code"].is_string(), "{result}");
    let exchanges = settled(&test.store, session, 1).await?;
    assert_eq!(exchanges[0].turn.len(), 1);
    let next = test.chat("Continue read-only").await?;
    assert_eq!(next.state(), ExchangeState::Complete);
    assert_eq!(next.turn[0].access_label(), Some("rx"));
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn changing_model_during_native_compaction_hides_its_unconfirmed_row() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    test.provider()
        .turn([
            TestPromptStep::CompactionStarted {
                id: "native-compaction".into(),
            },
            barrier("compacting"),
        ])
        .await?;
    let prompt = test.submit("Keep working after changing models").await?;
    test.client.wait(&test.session, "compacting").await?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    test.client
        .call(
            Some(&test.session),
            "session.active.configure",
            json!({"model":"mock-alternate"}),
        )
        .await?;
    let exchange = test.settled(&prompt).await?;
    assert_eq!(exchange.turn.len(), 2);
    let compaction = exchange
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
    let text = test.client.transcript(&test.session).await?;
    assert!(!text.contains("Context compaction"), "{text}");
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn stop_supersedes_a_write_scope_change_before_the_replacement_turn() -> Result<()> {
    use forge_harness::session::{SessionStore, WriteScope};
    let mut test = forge_test::Test::new().await?;
    let session = &test.session;
    let client = &mut test.client;
    client.hold_turn(session).await?;
    client.provider(session).hold_interrupt().await?;
    let mut editor = client.observer();
    let change = client.request(
        Some(session),
        "session.active.permission.set",
        toggle_write(),
    );
    let stop = async {
        tokio::time::sleep(Duration::from_secs(1)).await;
        editor.stop(session, "stop-settings").await
    };
    let (change, _) = tokio::try_join!(change, stop)?;
    assert_ne!(change["result"]["state"], "completed", "{change}");
    let exchanges = settled(&test.store, session, 1).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    assert_eq!(exchanges[0].turn.len(), 1);
    assert_eq!(
        test.store
            .load_session(session)?
            .context("missing session")?
            .access
            .write_access,
        WriteScope::Workspace
    );
    tokio::time::sleep(Duration::from_secs(30)).await;
    test.shutdown().await
}

fn running_tool(written: &std::path::Path) -> Result<Vec<TestPromptStep>> {
    let tool = forge_provider_api::ItemId::new("in-flight")?;
    let event = |event| TestPromptStep::ToolEvent {
        id: tool.clone(),
        event,
    };
    let descriptor = forge_provider_api::ToolDescriptor {
        name: "fixture_tool".into(),
        title: "Approved operation".into(),
        semantics: Default::default(),
        arguments: forge_provider_api::InspectableArguments::new(json!({})),
    };
    Ok(vec![
        write_file(written, "first"),
        event(TestToolEvent::Announced { descriptor }),
        event(TestToolEvent::ExecutionStarted),
        barrier("while-tool-runs"),
        event(TestToolEvent::Completed {
            outcome: forge_provider_api::ToolOutcome::Succeeded,
        }),
        barrier("after-tool"),
    ])
}

#[tokio::test(start_paused = true)]
async fn write_scope_replay_waits_for_admitted_tools() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let written = test.state.path().join("written.txt");
    test.provider().turn(running_tool(&written)?).await?;
    let prompt = test.submit("Write before switching to read-only").await?;
    test.client.wait(&test.session, "while-tool-runs").await?;
    let mut editor = test.client.observer();
    let mut change = Box::pin(editor.call(
        Some(&test.session),
        "session.active.permission.set",
        toggle_write(),
    ));
    tokio::select! {
        result = &mut change => anyhow::bail!("policy changed before admitted tool settled: {result:?}"),
        _ = tokio::time::sleep(Duration::from_secs(1)) => {}
    }
    test.client
        .release(&test.session, "while-tool-runs")
        .await?;
    assert_eq!(change.await?["state"], "completed");
    let exchange = test.settled(&prompt).await?;
    let scopes: Vec<_> = exchange
        .turn
        .iter()
        .map(|turn| turn.access_label())
        .collect();
    assert_eq!(scopes, [Some("rxw"), Some("rx")]);
    assert_eq!(std::fs::read_to_string(written)?, "first");
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn write_scope_replay_preserves_the_attachment_and_retires_the_original_reply() -> Result<()>
{
    use forge_harness::session::SessionStore;
    let mut test = forge_test::Test::new().await?;
    let attachment = test.state.path().join("input.txt");
    std::fs::write(&attachment, "attached evidence")?;
    let original = "Keep my original request";
    let reply = "Reply from the replaced turn";
    let client = &mut test.client;
    let session = &test.session;
    client
        .provider(session)
        .turn([response(reply), barrier("original")])
        .await?;
    client
        .call(
            Some(session),
            "session.active.input.apply",
            json!({
                "id":"original", "action":{"kind":"submit","message":{
                    "id":"original","text":original,"intent":"auto","attachments":[attachment]
                }}
            }),
        )
        .await?;
    client.wait(session, "original").await?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    let provider_id = || -> Result<_> {
        test.store
            .load_session(session)?
            .context("session missing")?
            .provider_session_id
            .context("provider missing")
    };
    let before = provider_id()?;
    client
        .provider(session)
        .turn([barrier("replacement")])
        .await?;
    let changed = client
        .call(
            Some(session),
            "session.active.permission.set",
            toggle_write(),
        )
        .await?;
    assert_eq!(changed["state"], "completed");
    let replay = client.wait(session, "replacement").await?;
    let prompt = replay["prompt"]
        .as_str()
        .context("replacement prompt missing")?;
    assert!(
        prompt.contains(original) && prompt.contains("input.txt"),
        "{prompt}"
    );
    client.release(session, "replacement").await?;
    let exchange = settled(&test.store, session, 1).await?.remove(0);
    assert_eq!(exchange.prompt, original);
    assert!(exchange.response().is_none());
    assert!(
        exchange.turn[0]
            .messages()
            .iter()
            .any(|message| message.text() == reply)
    );
    assert_eq!(provider_id()?, before);
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn failed_reconfiguration_stop_releases_the_parked_exchange() -> Result<()> {
    let providers = crate::MockProvider::default();
    use forge_provider_api::{ProviderError, ProviderFailureKind, ProviderOperation};
    let (native, mut turns) = held_provider(descriptor());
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
    providers.session(crate::with_models(native)?);
    let mut test = forge_test::Test::new().provider(providers).await?;
    let session = &test.session;
    let client = &mut test.client;
    client.submit(session, "original", "Hold this turn").await?;
    let _original = turns.recv().await.context("original never started")?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    let response = client
        .request(
            Some(session),
            "session.active.configure",
            json!({"effort":"high"}),
        )
        .await?;
    assert!(response["error"].is_object(), "{response}");
    tokio::time::sleep(Duration::from_secs(60)).await;
    let history = test.store.list_exchange(session)?;
    assert_eq!(history[0].state(), ExchangeState::Failed);
    assert!(history[0].finalization_error.is_some());
    assert!(history[0].execution_started_at_ms().is_none());
    let next = test.submit("Prompt after restart").await?;
    let resumed = turns.recv().await.context("new turn never started")?;
    resumed.finish(normal_completion())?;
    assert_eq!(test.settled(&next).await?.state(), ExchangeState::Complete);
    test.shutdown().await
}
