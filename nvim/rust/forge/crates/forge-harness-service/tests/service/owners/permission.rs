use super::{Client, Context, Duration, Result, descriptor, normal_completion, settled};
use forge_harness::exchange::ExchangeState;
use forge_harness::protocol::configuration::{
    ConfigurationReceipt, ConfigurationState, ConfigureSession, PermissionChange, SetPermission,
};
use forge_harness::session::{ApprovalMode, WriteScope};
use forge_provider_api::permissions::{
    PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
};
use forge_provider_api::testing::{TestPromptStep, TestPromptTerminal, TestToolEvent};
use forge_test::provider::{
    call_tool, held_provider,
    step::{barrier, response, write_file},
};

async fn held_delegation() -> Result<(forge_test::Test, forge_test::provider::ChildPrompt)> {
    let mut test = forge_test::Test::new().await?;
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().subagent_tools(true),
        )
        .await?;
    let mut children = test.providers.hold_children();
    test.provider()
        .turn([
            forge_test::provider::step::tool(
                "agent_spawn",
                forge_harness::agent::SpawnAgentRequest {
                    profile: Some("worker".into()),
                    text: "Inspect the sources".into(),
                    access: None,
                },
            ),
            barrier("delegated"),
        ])
        .await?;
    test.submit("Delegate an inspection").await?;
    test.client.wait(&test.session, "delegated").await?;
    let child = children.recv().await.context("missing child")?;
    Ok((test, child))
}

#[tokio::test(start_paused = true)]
async fn child_wait_releases_write_change_when_child_finishes() -> Result<()> {
    let (mut test, child) = held_delegation().await?;
    let session_id = test.session.clone();
    let session = session_id.as_str();
    let mut editor = test.client.observer();
    let change = editor.rpc(Some(session), toggle_write());
    tokio::pin!(change);
    tokio::select! {
        result = &mut change => forge_harness::bail!("changed during delegation: {result:?}"),
        _ = tokio::time::sleep(Duration::from_secs(1)) => {}
    }
    child.release().await?;
    let receipt = tokio::time::timeout(Duration::from_secs(3), change)
        .await
        .context("child finished but the held root still blocks the write change")??;
    assert_eq!(receipt.state, ConfigurationState::Completed);
    assert_eq!(
        test.client
            .state(session)
            .await?
            .session
            .access
            .write_access,
        forge_harness::session::WriteScope::Off
    );
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn child_wait_admits_followups_before_stop() -> Result<()> {
    let (mut test, _child) = held_delegation().await?;
    let session_id = test.session.clone();
    let session = session_id.as_str();
    let mut editor = test.client.observer();
    let change = editor.rpc_response(Some(session), toggle_write());
    tokio::pin!(change);
    let followup = async {
        tokio::time::sleep(Duration::from_secs(1)).await;
        tokio::time::timeout(
            Duration::from_secs(3),
            test.client.queue(session, "later", "Later"),
        )
        .await
        .context("waiting configuration blocked queue admission")??;
        let stop = test.client.stop(session, "stop-delegation").await?;
        assert!(stop.input.messages.is_empty());
        Ok::<_, forge_harness::HarnessError>(())
    };
    let (response, _) = tokio::try_join!(change, followup)?;
    if let Some(receipt) =
        response.decode_result::<forge_harness::protocol::configuration::ConfigurationReceipt>()?
    {
        assert_ne!(receipt.state, ConfigurationState::Completed);
    }
    test.shutdown().await
}

/// Drive the request until the paused runtime has drained ready work with both turns held.
async fn pending_permission(
    editor: &mut Client,
    session: &str,
    change: SetPermission,
) -> Result<impl Future<Output = Result<ConfigurationReceipt>>> {
    let mut request = Box::pin(editor.rpc(Some(session), change));
    tokio::select! {
        result = &mut request => forge_harness::bail!("permission finished during delegation: {result:?}"),
        () = tokio::time::sleep(Duration::from_secs(1)) => Ok(request),
    }
}

#[tokio::test(start_paused = true)]
async fn child_wait_effort_change_resumes_after_child_completion() -> Result<()> {
    let (mut test, child) = held_delegation().await?;
    let session = &test.session;
    let mut editor = test.client.observer();
    let change = editor.rpc(Some(session), ConfigureSession::default().effort("high")?);
    let release = async {
        tokio::time::sleep(Duration::from_secs(1)).await;
        test.client
            .queue(session, "later", "Follow up after the change")
            .await?;
        child.release().await?;
        Ok::<_, forge_harness::HarnessError>(())
    };
    let (receipt, _) = tokio::time::timeout(Duration::from_secs(4), async {
        tokio::try_join!(change, release)
    })
    .await
    .context("settings blocked the queue or missed child completion")??;
    assert_eq!(receipt.state, ConfigurationState::Completed);
    assert_eq!(test.client.state(session).await?.session.effort, "high");
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn child_wait_still_drains_the_approved_tool_before_replay() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let session = &test.session;
    test.client
        .rpc(
            Some(session),
            ConfigureSession::default().subagent_tools(true),
        )
        .await?;
    let mut children = test.providers.hold_children();
    let mut steps = running_tool(&test.state.path().join("written.txt"))?;
    steps.insert(
        0,
        forge_test::provider::step::tool(
            "agent_spawn",
            forge_harness::agent::SpawnAgentRequest {
                profile: Some("worker".into()),
                text: "Inspect the sources".into(),
                access: None,
            },
        ),
    );
    test.client.provider(session).turn(steps).await?;
    test.client
        .submit(session, "opening", "Keep the tool alive")
        .await?;
    test.client.wait(session, "while-tool-runs").await?;
    let child = children.recv().await.context("missing child")?;
    let mut editor = test.client.observer();
    let mut change = Box::pin(pending_permission(&mut editor, session, toggle_write()).await?);
    child.release().await?;
    tokio::select! {
        result = &mut change => forge_harness::bail!("skipped the tool drain: {result:?}"),
        _ = tokio::time::sleep(Duration::from_secs(1)) => {}
    }
    assert_eq!(
        test.store.list_agent_task(session)?[0].state,
        ExchangeState::Complete
    );
    test.client.release(session, "while-tool-runs").await?;
    let receipt = tokio::time::timeout(Duration::from_secs(3), change)
        .await
        .context("drain did not finish")??;
    assert_eq!(receipt.state, ConfigurationState::Completed);
    test.shutdown().await
}

/// Preserve the later approval decision when both observers receive the deferred toggle.
#[tokio::test(start_paused = true)]
async fn child_wait_yolo_retry_preserves_newer_denial() -> Result<()> {
    let (mut test, child) = held_delegation().await?;
    let session = test.session.as_str();
    let mut editor = test.client.observer();
    let mut reconnect = test.client.observer();
    let yolo = SetPermission::new("yolo", PermissionChange::ToggleYolo);
    let change = pending_permission(&mut editor, session, yolo.clone()).await?;
    let retry = pending_permission(&mut reconnect, session, yolo).await?;
    let deny = SetPermission::new(
        "deny",
        PermissionChange::SetApproval {
            mode: ApprovalMode::Deny,
        },
    );
    let receipt =
        tokio::time::timeout(Duration::from_secs(3), test.client.rpc(Some(session), deny))
            .await
            .context("approval change waited for the child")??;
    assert_eq!(receipt.state, ConfigurationState::Completed);
    let pending = test.client.state(session).await?.session;
    assert_eq!(pending.approval_mode, ApprovalMode::Deny);
    assert_eq!(pending.access.write_access, WriteScope::Workspace);

    child.release().await?;
    let (first, duplicate) = tokio::time::timeout(Duration::from_secs(3), async {
        tokio::try_join!(change, retry)
    })
    .await
    .context("a waiting observer lost the permission result")??;
    assert_eq!(first.state, ConfigurationState::Completed, "{first:?}");
    assert_eq!(
        duplicate.state,
        ConfigurationState::Completed,
        "{duplicate:?}"
    );
    assert!(first.sequence.is_some() && first.revision.is_some());
    assert_eq!(first.sequence, duplicate.sequence);
    assert_eq!(first.revision, duplicate.revision);
    let applied = test.client.state(session).await?.session;
    assert_eq!(applied.access.write_access, WriteScope::Full);
    assert_eq!(applied.approval_mode, ApprovalMode::Deny);
    test.shutdown().await
}

/// Resolve the second toggle against the first one's committed write scope.
#[tokio::test(start_paused = true)]
async fn child_wait_applies_distinct_toggles_in_order() -> Result<()> {
    let (mut test, child) = held_delegation().await?;
    let session = test.session.as_str();
    let mut editor = test.client.observer();
    let mut follower = test.client.observer();
    let yolo = SetPermission::new("yolo", PermissionChange::ToggleYolo);
    let scope = SetPermission::new("scope", PermissionChange::ToggleWriteScope);
    let first = pending_permission(&mut editor, session, yolo).await?;
    let second = pending_permission(&mut follower, session, scope).await?;
    child.release().await?;
    let (first, second) = tokio::time::timeout(Duration::from_secs(3), async {
        tokio::try_join!(first, second)
    })
    .await
    .context("the second toggle blocked the first from resuming")??;
    assert_eq!(first.state, ConfigurationState::Completed, "{first:?}");
    assert_eq!(second.state, ConfigurationState::Completed, "{second:?}");
    let applied = test.client.state(session).await?.session;
    assert_eq!(applied.approval_mode, ApprovalMode::Allow);
    assert_eq!(applied.access.write_access, WriteScope::Workspace);
    test.shutdown().await
}

/// Apply the idle policy after root completion and reserve the next turn for the child report.
#[tokio::test(start_paused = true)]
async fn child_wait_root_finishes_before_the_child() -> Result<()> {
    let (mut test, child) = held_delegation().await?;
    let session = test.session.as_str();
    let mut editor = test.client.observer();
    let change = pending_permission(&mut editor, session, toggle_write()).await?;
    let report = test.client.hold(session).await?;
    test.client.release(session, "delegated").await?;
    let receipt = tokio::time::timeout(Duration::from_secs(3), change)
        .await
        .context("idle root still waited for the child")??;
    assert_eq!(receipt.state, ConfigurationState::Completed, "{receipt:?}");
    let waiting = test.store.list_exchange(session)?;
    assert_eq!(waiting.len(), 1);
    assert!(waiting[0].is_waiting());
    assert_eq!(waiting[0].turn.len(), 1);

    child.release().await?;
    let prompt = test.client.wait(session, &report).await?;
    assert!(prompt.contains("final_answer"), "{prompt}");
    test.client.release(session, &report).await?;
    let exchange = settled(&test.store, session, 1).await?.remove(0);
    assert_eq!(exchange.id, waiting[0].id);
    assert_eq!(exchange.state(), ExchangeState::Complete);
    assert_eq!(exchange.turn.len(), 2);
    assert_eq!(exchange.turn[1].access_label(), Some("rx"));
    test.shutdown().await
}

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
    forge_test::checks::empty_config(&root)?;
    let mut initialization = super::super::initialize(&root)?;
    let path = root.path().join("policy.json");
    initialization.permission_file = Some(path.display().to_string());
    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(descriptor());
    providers.session(crate::with_models(native)?);
    let service = crate::service_with(&providers);
    let mut client = Client::new(&service);
    let (session, _store) = client.open_with(initialization).await?;

    use forge_harness::permissions::document::{
        PermissionDecision::{Allow, Deny},
        PermissionDocument, serialize_permission_document, set_permission_rule,
    };
    let mut policy = PermissionDocument {
        schema: None,
        permission: Default::default(),
    };
    let save = |policy: &PermissionDocument| -> Result<()> {
        std::fs::write(&path, serialize_permission_document(policy)?)?;
        Ok(())
    };
    set_permission_rule(&mut policy, "edit", ".", Allow)?;
    set_permission_rule(&mut policy, "edit", "blocked.md", Deny)?;
    save(&policy)?;
    client.submit(&session, "write", "Write the file").await?;
    let turn = turns.recv().await.context("provider request missing")?;
    let request = &turn.request;
    assert_write_policy(request, "allowed.md", "blocked.md").await;
    call_tool(
        request,
        "check_definition_list",
        forge_test::provider::empty_arguments(),
    )
    .await?;

    set_permission_rule(&mut policy, "bash", "git checkout", Deny)?;
    save(&policy)?;
    let read = authorize(
        request,
        "notes",
        PermissionTarget::Read {
            path: "notes.md".into(),
        },
    )
    .await;
    assert!(matches!(read, PermissionResponse::Allow), "{read:?}");
    call_tool(
        request,
        "check_definition_list",
        forge_test::provider::empty_arguments(),
    )
    .await?;

    policy.permission.clear();
    set_permission_rule(&mut policy, "edit", ".", Allow)?;
    set_permission_rule(&mut policy, "edit", "allowed.md", Deny)?;
    save(&policy)?;
    assert_write_policy(request, "blocked.md", "allowed.md").await;
    turn.finish(normal_completion())?;
    service.sessions.shutdown(Duration::from_secs(5)).await
}

pub(super) fn toggle_write() -> SetPermission {
    SetPermission::new("write-scope", PermissionChange::ToggleWriteEnabled)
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
    let result = client.rpc(Some(session), toggle_write()).await?;
    assert_eq!(result.state, ConfigurationState::Failed, "{result:?}");
    assert!(result.error_code.is_some(), "{result:?}");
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
        .rpc(
            Some(&test.session),
            ConfigureSession::default().model("mock-alternate")?,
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
    let change = client.rpc_response(Some(session), toggle_write());
    let stop = async {
        tokio::time::sleep(Duration::from_secs(1)).await;
        editor.stop(session, "stop-settings").await
    };
    let (change, _) = tokio::try_join!(change, stop)?;
    if let Some(receipt) =
        change.decode_result::<forge_harness::protocol::configuration::ConfigurationReceipt>()?
    {
        assert_ne!(receipt.state, ConfigurationState::Completed, "{change:?}");
    }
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
        arguments: forge_provider_api::InspectableArguments::empty(),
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

/// Stop can pass a write drain while input already admitted by the owner still awaits its queue mutation.
#[tokio::test(start_paused = true)]
async fn stop_during_write_drain_discards_earlier_submit_before_resuming() -> Result<()> {
    use forge_harness::protocol::input::{ApplyInput, GetInput, InputIntent};
    let mut test = forge_test::Test::new().await?;
    let written = test.state.path().join("written.txt");
    test.provider().turn(running_tool(&written)?).await?;
    test.submit("Hold an approved tool").await?;
    let session = &test.session;
    test.client.wait(session, "while-tool-runs").await?;
    let mut editor = test.client.observer();
    let mut sender = test.client.observer();
    let change = editor.rpc_response(Some(session), toggle_write());
    let earlier = async {
        tokio::time::sleep(Duration::from_secs(1)).await;
        sender
            .rpc(
                Some(session),
                ApplyInput::submit("earlier", "Do not run", InputIntent::Auto),
            )
            .await
    };
    let stop = async {
        tokio::time::sleep(Duration::from_secs(2)).await;
        test.client.stop(session, "stop-drain").await
    };
    let (_, receipt, _) = tokio::try_join!(change, earlier, stop)?;
    assert!(receipt.error.is_none(), "{receipt:?}");
    let paused = test.client.rpc(Some(session), GetInput {}).await?;
    let hold = test.client.hold(session).await?;
    test.client
        .submit(session, "new", "Only this request")
        .await?;
    let prompt = test.client.wait(session, &hold).await?;
    assert!(
        prompt.contains("Only this request") && !prompt.contains("Do not run"),
        "{prompt}"
    );
    test.client.release(session, &hold).await?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    let history = test.store.list_exchange(session)?;
    assert_eq!(
        history
            .iter()
            .skip(1)
            .map(|entry| entry.input_message_id.as_deref())
            .collect::<Vec<_>>(),
        [Some("new")],
        "pre-Stop submission ran after resume: {paused:?}"
    );
    assert!(
        !paused
            .messages
            .iter()
            .any(|message| message.id == "earlier")
    );
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn write_scope_replay_waits_for_admitted_tools() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let written = test.state.path().join("written.txt");
    test.provider().turn(running_tool(&written)?).await?;
    let prompt = test.submit("Write before switching to read-only").await?;
    test.client.wait(&test.session, "while-tool-runs").await?;
    let mut editor = test.client.observer();
    let mut change = Box::pin(editor.rpc(Some(&test.session), toggle_write()));
    tokio::select! {
        result = &mut change => forge_harness::bail!("policy changed before admitted tool settled: {result:?}"),
        _ = tokio::time::sleep(Duration::from_secs(1)) => {}
    }
    test.client
        .release(&test.session, "while-tool-runs")
        .await?;
    assert_eq!(change.await?.state, ConfigurationState::Completed);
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
    use forge_harness::{
        attachment::PromptDraft,
        protocol::input::{ApplyInput, InputIntent},
    };
    let draft = PromptDraft {
        text: original.into(),
        attachments: vec![attachment],
    };
    let request = ApplyInput::submit_draft("original", "original", InputIntent::Auto, draft, None);
    client.rpc(Some(session), request).await?;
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
    let changed = client.rpc(Some(session), toggle_write()).await?;
    assert_eq!(changed.state, ConfigurationState::Completed);
    let replay = client.wait(session, "replacement").await?;
    let prompt = replay;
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
        .rpc(Some(session), ConfigureSession::default().effort("high")?)
        .await;
    assert!(response.is_err(), "{response:?}");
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
