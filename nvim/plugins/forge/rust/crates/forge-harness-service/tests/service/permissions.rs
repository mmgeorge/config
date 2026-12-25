use crate::{Client, descriptor, settled};
use crate::fixtures::normal_turn_outcome;
use forge_harness::error::{Context, Result};
use std::time::Duration;
use forge_harness::protocol::configuration::{
    ConfigurationState, ConfigureSession, PermissionChange, SetPermission,
};
use forge_harness::session::ExchangeState;
use forge_provider_api::permissions::{
    PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
};
use forge_provider_api::testing::{TestPromptStep, TestPromptTerminal, TestToolEvent};
use forge_test::{
    SessionFixture,
    provider::{
        HeldTurn, call_tool, held_provider,
        step::{barrier, response, write_file},
    },
};

#[tokio::test]
async fn rejected_tool_requests_keep_their_reasons_in_the_exchange() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(descriptor());
    providers.session(crate::with_models(native));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().approval_mode(forge_harness::session::ApprovalMode::Deny),
        )
        .await?;
    let prompt = test
        .submit("Reject unsupported and disallowed commands")
        .await?;
    let turn = turns.recv().await.context("missing command turn")?;
    let cases = [
        ("[int]1", "shell_command_unsupported"),
        ("probe 'unfinished", "shell_command_parse_error"),
        ("probe", "Denied by approval mode"),
    ];
    for (index, (command, _)) in cases.iter().enumerate() {
        denied_command(&turn, index, command).await?;
    }
    turn.finish(normal_turn_outcome())?;
    let exchange = test.settled(&prompt).await?;
    assert_eq!(exchange.state(), ExchangeState::Complete);
    assert_eq!(exchange.tools().count(), cases.len());
    for ((_, tool), (_, reason)) in exchange.tools().zip(cases) {
        assert_eq!(tool.state(), forge_exchange::turn::ToolState::Denied);
        assert!(
            tool.saved_diagnostic()
                .is_some_and(|text| text.contains(reason)),
            "{tool:?}"
        );
    }
    test.shutdown().await
}

async fn denied_command(turn: &HeldTurn, index: usize, command: &str) -> Result<()> {
    use forge_provider_api::{
        InspectableArguments, FinishedItem, ItemEvent, ItemId, ItemStart, SanitizedMessage,
        ToolSnapshot, ToolDescriptor, ToolOutcome,
    };
    #[derive(serde::Serialize)]
    struct ShellCommand<'a> {
        command: &'a str,
    }
    let id = ItemId::new(format!("command-{index}"))?;
    let descriptor = ToolDescriptor {
        semantics: Default::default(),
        name: "shell".into(),
        title: command.into(),
        arguments: InspectableArguments::capture(ShellCommand { command })?,
    };
    turn.item(
        &id,
        ItemEvent::Started(ItemStart::CommandExecution(descriptor)),
    )
    .await?;
    let permission = PermissionRequest {
        id: format!("permission-{index}"),
        provider: forge_test::provider::catalog().nonselectable_id().unwrap(),
        subject: PermissionSubject::Tool(id.clone()),
        reason: None,
        target_list: vec![PermissionTarget::Command {
            command: command.into(),
            shell: Some(forge_harness::session::approvals::shell::CommandShell::PowerShell),
        }],
    };
    let response = turn
        .request
        .permissions
        .authorize(&turn.request.scope, permission)
        .await;
    let PermissionResponse::Deny {
        reason: Some(reason),
    } = response
    else {
        forge_harness::bail!("expected rejection for {command}: {response:?}");
    };
    let tool_result = ToolSnapshot {
        outcome: ToolOutcome::Denied {
            reason: SanitizedMessage::new(reason)?,
        },
        descriptor: None,
        output: None,
        changes: Default::default(),
    };
    turn.item(
        &id,
        ItemEvent::Completed(FinishedItem::CommandExecution(tool_result)),
    )
    .await?;
    Ok(())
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
async fn permission_refresh_updates_writes_without_disabling_unrelated_host_tools() -> Result<()>
{
    let root = tempfile::tempdir()?;
    forge_test::checks::empty_config(&root)?;
    let mut initialization = crate::initialize(&root)?;
    let path = root.path().join("policy.toml");
    initialization.permission_file = Some(path.display().to_string());
    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(descriptor());
    providers.session(crate::with_models(native));
    let service = crate::service_with(&providers);
    let mut client = Client::new(&service);
    let (session, _store) = client.open_with(initialization).await?;

    use forge_harness::session::approvals::document::{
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
    turn.finish(normal_turn_outcome())?;
    service.sessions.shutdown(Duration::from_secs(5)).await
}

pub(crate) fn toggle_write() -> SetPermission {
    SetPermission::new("write-scope", PermissionChange::ToggleWriteEnabled)
}

#[derive(serde::Serialize)]
struct SetCheckEditing {
    enabled: bool,
}

impl forge_protocol::RpcRequest for SetCheckEditing {
    const METHOD: &'static str = "session.active.check.editing.set";
    type Response = CheckEditing;
}

#[derive(serde::Deserialize)]
struct CheckEditing {
    check_editing: bool,
}

#[tokio::test]
async fn check_editing_refreshes_the_active_turn() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(descriptor());
    providers.session(crate::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    test.submit("Review the orchard schedule").await?;
    let mut turn = turns.recv().await.context("missing first turn")?;
    let tool = "check_definition_edit";
    assert!(!turn.request.tools.iter().any(|item| item.name == tool));
    for enabled in [true, false] {
        let result = test
            .client
            .rpc(Some(&test.session), SetCheckEditing { enabled })
            .await?;
        assert_eq!(result.check_editing, enabled);
        let next = tokio::time::timeout(Duration::from_millis(500), turns.recv())
            .await?
            .context("missing replacement turn")?;
        assert_eq!(
            next.request.scope.exchange_id,
            turn.request.scope.exchange_id
        );
        assert_eq!(
            next.request.tools.iter().any(|item| item.name == tool),
            enabled
        );
        let permissions = next
            .request
            .context
            .permissions
            .as_ref()
            .context("missing permissions")?;
        assert!(
            permissions
                .toolsets
                .iter()
                .any(|set| set.name == tool && set.enabled == enabled)
        );
        turn = next;
    }
    turn.finish(normal_turn_outcome())?;
    test.shutdown().await
}

#[tokio::test]
async fn check_edits_follow_allow_enabled_during_the_turn() -> Result<()> {
    use forge_harness::protocol::configuration::PermissionCommand;
    use forge_harness::session::ApprovalMode;

    #[derive(serde::Deserialize)]
    struct Catalog {
        revision: String,
    }

    #[derive(serde::Serialize)]
    struct Edit {
        expected_revision: String,
        config: Vec<forge_checks::explicit::Definition>,
    }

    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(descriptor());
    providers.session(crate::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    test.client
        .rpc(Some(&test.session), SetCheckEditing { enabled: true })
        .await?;
    test.submit("Configure the garden checks").await?;
    let turn = turns.recv().await.context("missing turn")?;
    let catalog: Catalog = forge_test::provider::query_tool(
        &turn.request,
        "check_definition_list",
        forge_test::provider::empty_arguments(),
    )
    .await?;
    test.client
        .rpc(
            Some(&test.session),
            PermissionCommand::identified(
                "allow",
                PermissionChange::SetApproval {
                    mode: ApprovalMode::Allow,
                },
            ),
        )
        .await?;
    let edit = Edit {
        expected_revision: catalog.revision,
        config: vec![forge_checks::explicit::Definition::build(
            "garden",
            vec!["garden".into()],
        )?],
    };
    let reply = tokio::time::timeout(
        Duration::from_millis(500),
        call_tool(&turn.request, "check_definition_edit", edit),
    )
    .await
    .context("check edit still requested review")??;
    assert!(!reply.is_failure(), "{}", reply.text);
    turn.finish(normal_turn_outcome())?;
    test.shutdown().await
}

#[tokio::test]
async fn rejected_replay_reports_failure_but_commits_the_new_write_scope() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let session = &test.session;
    let client = &mut test.client;
    client.hold_turn(session).await?;
    client
        .provider(session)
        .outcome(
            [],
            TestPromptTerminal::RejectedBeforeDispatch(
                forge_provider_api::ProviderErrorKind::Rejected,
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
    assert_eq!(next.turn[0].access_label(), Some("r"));
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn changing_model_during_native_compaction_hides_its_unconfirmed_row() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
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
            .map(forge_provider_api::ProviderOperationError::kind),
        Some(forge_provider_api::ProviderErrorKind::Cancelled)
    );
    let text = test.client.transcript(&test.session).await?;
    assert!(!text.contains("Context compaction"), "{text}");
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn stop_supersedes_a_write_scope_change_before_the_replacement_turn() -> Result<()> {
    use forge_harness::session::WriteScope;
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let session = &test.session;
    let client = &mut test.client;
    client.hold_turn(session).await?;
    client.provider(session).hold_interrupt().await?;
    let mut editor = Client::new(&client.service);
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
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let written = test.state.path().join("written.txt");
    test.provider().turn(running_tool(&written)?).await?;
    test.submit("Hold an approved tool").await?;
    let session = &test.session;
    test.client.wait(session, "while-tool-runs").await?;
    let mut editor = Client::new(&test.client.service);
    let mut sender = Client::new(&test.client.service);
    let change = editor.rpc_response(Some(session), toggle_write());
    let earlier = async {
        tokio::time::sleep(Duration::from_secs(1)).await;
        sender
            .rpc(
                Some(session),
                ApplyInput::submit("earlier", "Do not run", InputIntent::Auto)?,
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
            .any(|message| message.id.as_str() == "earlier")
    );
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn write_scope_replay_waits_for_admitted_tools() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let written = test.state.path().join("written.txt");
    test.provider().turn(running_tool(&written)?).await?;
    let prompt = test.submit("Write before switching to read-only").await?;
    test.client.wait(&test.session, "while-tool-runs").await?;
    let mut editor = Client::new(&test.client.service);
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
    assert_eq!(scopes, [Some("rw"), Some("r")]);
    assert_eq!(std::fs::read_to_string(written)?, "first");
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn write_scope_replay_preserves_the_attachment_and_retires_the_original_reply() -> Result<()>
{
    let mut test = forge_test::SessionFixture::builder().open().await?;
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
    let request = ApplyInput::submit_draft("original", "original", InputIntent::Auto, draft, None)?;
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
async fn failed_reconfiguration_stop_releases_the_waiting_exchange() -> Result<()> {
    let providers = crate::MockProvider::default();
    use forge_provider_api::{ProviderError, ProviderErrorKind, ProviderOperation};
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
                    ProviderErrorKind::Transport,
                ));
            }
            Ok(())
        }
    });
    providers.session(crate::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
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
    resumed.finish(normal_turn_outcome())?;
    assert_eq!(test.settled(&next).await?.state(), ExchangeState::Complete);
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn stopping_yolo_during_collection_preserves_the_other_session() -> Result<()> {
    use forge_harness::protocol::session::NewSessionRequest;
    use forge_provider_api::{ItemEvent, ItemStart, ToolItemEvent};
    use std::sync::Arc;
    use tokio::sync::Notify;

    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(descriptor());
    let interrupted = Arc::new(Notify::new());
    let release = Arc::new(Notify::new());
    native.with_interrupt_settlement({
        let interrupted = interrupted.clone();
        let release = release.clone();
        move |_| {
            let release = release.clone();
            interrupted.notify_one();
            async move {
                release.notified().await;
                Ok(())
            }
        }
    });
    providers.session(crate::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let client = &mut test.client;
    let first = test.session.as_str();
    let sibling = client
        .rpc(Some(first), NewSessionRequest::default())
        .await?;
    let second = sibling.session.id.as_str();
    let policy = client.state(second).await?.session;
    client.submit(second, "notes", "Review notes").await?;
    let notes = turns.recv().await.context("missing sibling turn")?;
    client.submit(first, "index", "Build the index").await?;
    let original = turns.recv().await.context("missing index turn")?;
    let item = forge_provider_api::ItemId::new("indexer")?;
    let tool = forge_provider_api::ToolDescriptor {
        name: "indexer".into(),
        title: "Index records".into(),
        semantics: Default::default(),
        arguments: forge_provider_api::InspectableArguments::empty(),
    };
    original
        .item(&item, ItemEvent::Started(ItemStart::CommandExecution(tool)))
        .await?;
    original
        .item(
            &item,
            ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            },
        )
        .await?;
    let mut editor = Client::new(&client.service);
    let change = editor.rpc_response(
        Some(first),
        SetPermission::new("index-access", PermissionChange::ToggleYolo),
    );
    let stop = async {
        interrupted.notified().await;
        let receipt = client.stop(first, "cancel-index").await?;
        release.notify_one();
        Ok::<_, forge_harness::error::HarnessError>(receipt)
    };
    let (change, stop) = tokio::try_join!(change, stop)?;
    assert!(stop.cancel_requested);
    if let Some(receipt) =
        change.decode_result::<forge_harness::protocol::configuration::ConfigurationReceipt>()?
    {
        assert_ne!(receipt.state, ConfigurationState::Completed);
    }
    let history = settled(&test.store, first, 1).await?;
    assert_eq!(history[0].state(), ExchangeState::Cancelled);
    assert_eq!(history[0].turn.len(), 1);
    let current = client.state(second).await?.session;
    assert_eq!(current.approval_mode, policy.approval_mode);
    assert_eq!(current.access, policy.access);
    notes.finish(normal_turn_outcome())?;
    assert_eq!(
        settled(&test.store, second, 1).await?[0].state(),
        ExchangeState::Complete
    );
    client.submit(first, "summary", "Summarize records").await?;
    turns
        .recv()
        .await
        .context("missing subsequent turn")?
        .finish(normal_turn_outcome())?;
    let history = settled(&test.store, first, 2).await?;
    assert_eq!(history[1].input_message_id.as_deref(), Some("summary"));
    assert_eq!(history[1].state(), ExchangeState::Complete);
    test.shutdown().await
}

#[tokio::test]
async fn permission_replays_are_idempotent() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let before = test.client.state(&test.session).await?;
    let initial = before.session.access.write_access;
    for (operation, changed) in [("first", true), ("second", false), ("first", false)] {
        test.client
            .rpc(
                Some(&test.session),
                SetPermission::new(operation, PermissionChange::ToggleWriteEnabled),
            )
            .await?;
        let current = test.client.state(&test.session).await?;
        let write = current.session.access.write_access;
        assert_eq!(write != initial, changed, "operation {operation}");
    }
    test.shutdown().await
}
