use super::*;
use crate::session::approvals::document::{
    CATEGORY_BASH, CATEGORY_EDIT, CATEGORY_MCP, CATEGORY_READ, PermissionDecision,
};
use crate::session::provider::events::QueueItem;
use crate::session::provider::test_support::{load_approvals, save_rules};
use crate::session::provider::{HarnessEvent, InvocationScope, ThreadIdentity, TurnAddress};
use forge_provider_api::permissions::{PermissionRequest, PermissionTarget};

fn scope() -> InvocationScope {
    InvocationScope {
        thread_id: forge_provider_api::ThreadId::from(ThreadIdentity::root("approval")),
        exchange_id: "exchange".into(),
        turn_id: forge_provider_api::TurnId::new("invocation").unwrap(),
    }
}

/// Open the workspace to every file operation the saved rules allow.
fn open_policy(workspace: &Path) -> Arc<DirectoryPolicy> {
    Arc::new(DirectoryPolicy {
        amendment: None,
        root_write_scope: None,
        access: Default::default(),
        workspace: workspace.to_owned(),
        session_id: "approval".into(),
        settings_root: None,
    })
}

/// Ask on behalf of a native child turn.
fn child_requester<'sink>(
    address: &TurnAddress,
    event_sink: Option<&'sink HarnessEventSink>,
) -> ApprovalRequester<'sink> {
    ApprovalRequester {
        address: Some(address.clone()),
        source: ApprovalSource::Provider,
        ..ApprovalRequester::managed(event_sink)
    }
}

/// Gate every reported tui-test invocation before saved rules and automatic approval.
#[tokio::test]
async fn tui_test_gate_is_scoped_and_preserves_saved_rules() -> crate::error::Result<()> {
    use crate::history::{HistoryStore, test::session};
    use crate::settings::{PortableSettings, SettingScope, SettingTarget, SettingsStore};
    use forge_shell::shell::CommandShell;

    let root = tempfile::tempdir()?;
    let workspace = dunce::canonicalize(root.path())?;
    let settings_root = workspace.join("settings");
    let original = session("approval", &workspace.to_string_lossy());
    HistoryStore::open(&settings_root)?.save_session(&original)?;
    let approvals = load_approvals(workspace.join("permissions.toml"), &workspace)?;
    save_rules(
        &mut approvals.store().write().unwrap(),
        &[
            (
                CATEGORY_BASH.into(),
                "tui-test state".into(),
                PermissionDecision::Allow,
            ),
            (
                CATEGORY_BASH.into(),
                "tui-test run".into(),
                PermissionDecision::Ask,
            ),
            (
                CATEGORY_BASH.into(),
                "tui-test open".into(),
                PermissionDecision::Deny,
            ),
        ],
    )?;
    let scope = scope();
    let policy = Arc::new(DirectoryPolicy {
        amendment: None,
        root_write_scope: None,
        access: Default::default(),
        workspace: workspace.clone(),
        session_id: "approval".into(),
        settings_root: Some(settings_root.clone()),
    });
    let address = TurnAddress {
        scope,
        thread_id: forge_provider_api::ThreadId::new("native").unwrap(),
        turn_id: forge_provider_api::TurnId::new("turn").unwrap(),
    };
    let mut settings = SettingsStore::open(&settings_root)?;
    let request = |command: &str, mode| {
        approvals.authorize(
            mode,
            PermissionRequest {
                id: String::new(),
                provider: forge_provider_api::ProviderId::new("mock").unwrap(),
                subject: PermissionSubject::Unattached,
                reason: None,
                target_list: vec![PermissionTarget::Command {
                    command: command.into(),
                    shell: Some(CommandShell::PowerShell),
                }],
            },
            policy.clone(),
            child_requester(&address, None),
        )
    };
    for command in [
        "tui-test --session forge-smoke run --cols 140 nvim -i NONE",
        "tui-test state",
        "Write-Output ready; C:/tools/TUI-TEST.exe --session forge-smoke state",
    ] {
        let error = request(command, ApprovalMode::Allow).await.unwrap_err();
        assert!(
            error
                .chain()
                .any(|cause| cause.is::<TuiTestDisabledError>()),
            "{command}: {error:#}"
        );
    }
    settings.patch(
        SettingTarget {
            scope: SettingScope::Session,
            workspace: &workspace.to_string_lossy(),
            session: "approval",
        },
        &PortableSettings {
            tui_test: Some(true),
            ..Default::default()
        },
    )?;
    assert_eq!(
        request(
            "tui-test --session forge-smoke run --cols 140 nvim -i NONE",
            ApprovalMode::Deny
        )
        .await?,
        ApprovalResolution::AllowOnce
    );
    assert_eq!(
        request("tui-test run nu -c 'print example'", ApprovalMode::Deny).await?,
        ApprovalResolution::AllowOnce
    );
    let error = request(r#"& "C:/tools/tui-test.exe" state"#, ApprovalMode::Allow)
        .await
        .unwrap_err();
    assert!(
        error
            .chain()
            .any(|cause| cause.is::<crate::session::approvals::matcher::CommandAnalysisError>()),
        "{error:#}"
    );
    assert_eq!(
        request("tui-test state; Write-Output ready", ApprovalMode::Deny).await?,
        ApprovalResolution::DenyMode
    );
    assert_eq!(
        request("tui-test open", ApprovalMode::Allow).await?,
        ApprovalResolution::DenyPolicy
    );
    Ok(())
}

fn normalized_permission(id: &str, target_list: Vec<PermissionTarget>) -> PermissionRequest {
    PermissionRequest {
        id: id.into(),
        provider: forge_provider_api::ProviderId::new("mock").unwrap(),
        subject: forge_provider_api::permissions::PermissionSubject::Unattached,
        reason: None,
        target_list,
    }
}

fn approval(event: QueueItem) -> PermissionApprovalRequest {
    let QueueItem::Event(HarnessEvent::Host {
        event:
            HostEvent::PermissionApproval {
                event: PermissionApprovalEvent::Requested(request),
                ..
            },
        ..
    }) = event
    else {
        panic!("expected requested approval");
    };
    request
}

fn directory_request(
    workspace: &Path,
) -> Result<(crate::session::provider::ProviderRequest, TurnAddress)> {
    let request = crate::session::provider::ProviderRequest {
        send_tracker: forge_provider_api::submission::SendTracker::default(),
        harness_session_id: "directory-session".into(),
        workspace: workspace.display().to_string(),
        input: crate::session::provider::ProviderInput::from_user_text("Read and write"),
        mode: crate::session::provider::PromptMode::Chat,
        model: "default".into(),
        effort: "default".into(),
        context_window: None,
        service_tier: crate::session::provider::ServiceTier::Standard,
        access: crate::session::AccessPolicy {
            sandbox: false,
            read_access: crate::session::DirectoryScope::Workspace,
            ..Default::default()
        },
        approval_mode: ApprovalMode::Ask,
        provider_session_id: None,
        submission: None,
        pending_inputs: Default::default(),
        pending_message_ids: Default::default(),
        check_shell: Default::default(),
    };
    let address = TurnAddress {
        scope: InvocationScope {
            thread_id: forge_provider_api::ThreadId::from(request.thread()?),
            ..scope()
        },
        thread_id: forge_provider_api::ThreadId::new("native").unwrap(),
        turn_id: forge_provider_api::TurnId::new("turn").unwrap(),
    };
    Ok((request, address))
}

/// Each live invocation keeps the write access it was admitted with.
#[tokio::test]
async fn simultaneous_invocations_keep_distinct_directory_write_policies() -> Result<()> {
    let root = tempfile::tempdir()?;
    let (request, address) = directory_request(root.path())?;
    let approvals = load_approvals(root.path().join("permissions.toml"), root.path())?;
    let writable = approvals.directory_policy(None, &request, None);
    let mut later = request.clone();
    later.access.write_access = WriteScope::Off;
    let read_only = approvals.directory_policy(None, &later, None);
    let write = |policy: &Arc<DirectoryPolicy>| {
        let path = root.path().join("notes.md").display().to_string();
        approvals.authorize(
            ApprovalMode::Allow,
            normalized_permission("write", vec![PermissionTarget::Write { path }]),
            policy.clone(),
            child_requester(&address, None),
        )
    };
    assert_eq!(write(&writable).await?, ApprovalResolution::AllowOnce);
    assert_eq!(write(&read_only).await?, ApprovalResolution::DenyPolicy);
    assert_eq!(write(&writable).await?, ApprovalResolution::AllowOnce);

    approvals.apply_write_scope(&request.harness_session_id, WriteScope::Off);
    assert_eq!(write(&writable).await?, ApprovalResolution::DenyPolicy);
    Ok(())
}

fn directory_grants(
    approval: &PermissionApprovalRequest,
    workspace_path: &str,
    external_path: &str,
) -> Vec<ApprovalAnswer> {
    approval
        .targets
        .iter()
        .map(|item| {
            let choices = item
                .choices
                .iter()
                .map(serde_json::to_value)
                .collect::<serde_json::Result<Vec<_>>>()
                .unwrap();
            let choice = |id: &str| choices.iter().find(|choice| choice["choice_id"] == id);
            let workspace_write = choice("allow_workspace_write");
            let selected = if item.detail.starts_with(workspace_path) {
                let grant = workspace_write.unwrap();
                assert_eq!(
                    grant["rules"],
                    serde_json::json!([{ "category": "Write", "pattern": workspace_path }])
                );
                assert_eq!(grant["directory_grants"], serde_json::json!([]));
                grant
            } else {
                assert!(workspace_write.is_none());
                let grant = choice("allow_global_directory").unwrap();
                assert_eq!(grant["directory_grants"][0]["path"], external_path);
                if matches!(&item.target, PermissionTarget::Write { .. }) {
                    assert_eq!(
                        choice("allow_broad").unwrap()["rules"],
                        serde_json::json!([{ "category": "Write", "pattern": external_path }])
                    );
                }
                grant
            };
            ApprovalAnswer {
                item_id: item.target_id.as_str().to_owned(),
                choice_id: selected["choice_id"].as_str().unwrap().to_owned(),
            }
        })
        .collect()
}

#[tokio::test]
async fn directory_approval_persists_global_grants_before_releasing_requests() -> Result<()> {
    let root = tempfile::tempdir()?;
    let workspace = root.path().join("workspace");
    let external = root.path().join("external");
    std::fs::create_dir(&workspace)?;
    std::fs::create_dir_all(external.join("nested"))?;
    forge_git::test_support::init_repository(&external);
    let settings_root = root.path().join("settings");
    let approvals = load_approvals(root.path().join("permissions.toml"), &workspace)?;
    save_rules(
        &mut approvals.store().write().unwrap(),
        &[(CATEGORY_EDIT.into(), ".".into(), PermissionDecision::Ask)],
    )?;
    let (request, turn) = directory_request(&workspace)?;
    let policy = approvals.directory_policy(Some(&settings_root), &request, None);
    let (sink, mut stream) = crate::session::provider::events::channel(turn.scope.clone());
    let permission = normalized_permission(
        "directory",
        vec![
            PermissionTarget::Read {
                path: external.join("read.txt").display().to_string(),
            },
            PermissionTarget::Write {
                path: external
                    .join("nested/new/deep/write.txt")
                    .display()
                    .to_string(),
            },
            PermissionTarget::Write {
                path: workspace.join("new/deep/write.txt").display().to_string(),
            },
        ],
    );
    let original = permission.clone();
    let pending_approvals = approvals.clone();
    let (waiting_policy, waiting_turn) = (policy.clone(), turn.clone());
    let waiter = tokio::spawn(async move {
        pending_approvals
            .authorize(
                ApprovalMode::Ask,
                permission,
                waiting_policy,
                child_requester(&waiting_turn, Some(&sink)),
            )
            .await
    });
    let event = stream.recv().await.unwrap().unwrap();
    let approval = approval(event);
    assert_eq!(approval.targets.len(), 3);
    let workspace_path = dunce::canonicalize(&workspace)?.display().to_string();
    let external_path = dunce::canonicalize(&external)?.display().to_string();
    let answers = directory_grants(&approval, &workspace_path, &external_path);
    approvals.resolve_for_session("directory-session", approval.request_id.as_str(), &answers)?;
    let global = crate::settings::SettingsStore::open(&settings_root)?
        .layer_settings(crate::settings::SettingScope::Global, "", "")?
        .access
        .unwrap();
    assert_eq!(global.readable_directory.len(), 1);
    assert_eq!(global.writable_directory.len(), 1);
    assert_eq!(waiter.await??, ApprovalResolution::AllowOnce);
    for _ in 0..2 {
        assert!(matches!(
            stream.recv().await.unwrap().unwrap(),
            QueueItem::Event(HarnessEvent::Host {
                event: HostEvent::DirectoryAccessGranted(_),
                ..
            })
        ));
    }
    assert!(matches!(
        stream.recv().await.unwrap().unwrap(),
        QueueItem::Event(HarnessEvent::Host {
            event: HostEvent::PermissionApproval {
                approval_source: _,
                event: PermissionApprovalEvent::Resolved(_)
            },
            ..
        })
    ));
    let ask = |permission| {
        approvals.authorize(
            ApprovalMode::Ask,
            permission,
            policy.clone(),
            child_requester(&turn, None),
        )
    };
    assert_eq!(ask(original.clone()).await?, ApprovalResolution::AllowOnce);

    let settings = approvals.store();
    assert_eq!(
        settings.read().unwrap().compiled().document.permission[CATEGORY_EDIT][&workspace_path],
        PermissionDecision::Allow
    );
    let write = |id, path: &Path| {
        normalized_permission(
            id,
            vec![PermissionTarget::Write {
                path: path.display().to_string(),
            }],
        )
    };
    let saved = write("saved-write", &workspace.join("another/file.txt"));
    assert_eq!(ask(saved).await?, ApprovalResolution::AllowOnce);

    let protected = workspace.join("protected.txt");
    save_rules(
        &mut approvals.store().write().unwrap(),
        &[(
            CATEGORY_EDIT.into(),
            protected.display().to_string(),
            PermissionDecision::Deny,
        )],
    )?;
    assert_eq!(
        ask(write("protected", &protected)).await?,
        ApprovalResolution::DenyPolicy
    );
    let reopened = approvals.directory_policy(Some(&settings_root), &request, None);
    assert_eq!(
        approvals
            .authorize(
                ApprovalMode::Ask,
                original,
                reopened,
                child_requester(&turn, None),
            )
            .await?,
        ApprovalResolution::AllowOnce
    );

    let missing = normalized_permission(
        "missing",
        vec![PermissionTarget::UnknownFile {
            operation: forge_provider_api::access::DirectoryOperation::Read,
        }],
    );
    assert_eq!(
        approvals
            .store()
            .read()
            .unwrap()
            .compiled()
            .evaluate(&missing)?
            .decision,
        PermissionDecision::Ask
    );
    let path = external.join("read.txt");
    save_rules(
        &mut approvals.store().write().unwrap(),
        &[(
            CATEGORY_READ.into(),
            dunce::canonicalize(&external)?
                .join("read.txt")
                .display()
                .to_string(),
            PermissionDecision::Deny,
        )],
    )?;
    let denied = normalized_permission(
        "denied",
        vec![PermissionTarget::Read {
            path: path.to_string_lossy().into_owned(),
        }],
    );
    assert_eq!(
        approvals
            .authorize(
                ApprovalMode::Allow,
                denied,
                policy.clone(),
                child_requester(&turn, None),
            )
            .await?,
        ApprovalResolution::DenyPolicy
    );

    Ok(())
}

#[tokio::test(start_paused = true)]
async fn approval_mode_cannot_allow_an_expired_request() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let approvals = load_approvals(directory.path().join("permissions.toml"), directory.path())?;
    let (sink, mut stream) = crate::session::provider::events::channel(scope());
    let waiting = approvals.authorize(
        ApprovalMode::Ask,
        mcp_approval_request(),
        open_policy(directory.path()),
        ApprovalRequester {
            cancellation: Some(Arc::new(ApprovalCancellation::default())),
            ..ApprovalRequester::managed(Some(&sink))
        },
    );
    tokio::pin!(waiting);
    assert!(futures_util::poll!(&mut waiting).is_pending());
    approval(stream.recv().await?.context("approval stream closed")?);
    tokio::time::advance(InputTimeout::default().duration()).await;

    approvals.apply_approval_mode(&scope().thread(), ApprovalMode::Allow)?;

    assert_eq!(waiting.await?, ApprovalResolution::TimedOut);
    assert!(approvals.pending_presentations()?.is_empty());
    Ok(())
}

/// Create a permission request for a harmless external tool with no saved rule.
fn mcp_approval_request() -> PermissionRequest {
    PermissionRequest {
        id: "mcp-approval".into(),
        provider: forge_provider_api::ProviderId::new("mock").unwrap(),
        subject: PermissionSubject::Unattached,
        reason: None,
        target_list: vec![PermissionTarget::Mcp {
            target: "fixture/ping".into(),
        }],
    }
}

/// Honor another host's grant without prompting again or retiring this turn.
#[tokio::test]
async fn shared_grant_is_visible_before_requesting_approval() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let path = directory.path().join("permissions.toml");
    let approvals = load_approvals(&path, directory.path())?;
    let mut other = PermissionStore::load(&path, directory.path())?;
    save_rules(
        &mut other,
        &[(
            CATEGORY_BASH.into(),
            "probe".into(),
            PermissionDecision::Allow,
        )],
    )?;
    let request = PermissionRequest {
        id: "shared-grant".into(),
        provider: forge_provider_api::ProviderId::new("mock").unwrap(),
        subject: PermissionSubject::Unattached,
        reason: None,
        target_list: vec![PermissionTarget::Command {
            command: "probe".into(),
            shell: None,
        }],
    };
    assert_eq!(
        approvals
            .authorize(
                ApprovalMode::Deny,
                request,
                open_policy(directory.path()),
                ApprovalRequester::managed(None),
            )
            .await?,
        ApprovalResolution::AllowOnce
    );
    Ok(())
}

/// Recheck the current on-disk policy before publishing a pending approval.
#[tokio::test]
async fn approval_respects_concurrent_denials_and_merges_unrelated_rules() -> Result<()> {
    for deny_request in [true, false] {
        let directory = tempfile::tempdir()?;
        let path = directory.path().join("permissions.toml");
        let approvals = load_approvals(&path, directory.path())?;
        let mut other = PermissionStore::load(&path, directory.path())?;
        let thread = ThreadIdentity::root("approval");
        let scope = InvocationScope::new(thread.clone(), "exchange");
        let (sink, _stream) = crate::session::provider::events::channel(scope.clone());
        let item = forge_provider_api::ItemId::new("host-command").unwrap();
        let subject = if deny_request {
            PermissionSubject::Tool(item.clone())
        } else {
            PermissionSubject::Unattached
        };
        let request = PermissionRequest {
            id: "mcp-approval".into(),
            provider: forge_provider_api::ProviderId::new("mock").unwrap(),
            subject,
            reason: None,
            target_list: vec![PermissionTarget::Mcp {
                target: "fixture/ping".into(),
            }],
        };
        let pending = approvals.authorize(
            ApprovalMode::Ask,
            request,
            open_policy(directory.path()),
            ApprovalRequester::managed(Some(&sink)),
        );
        tokio::pin!(pending);
        assert!(futures_util::poll!(&mut pending).is_pending());
        let presentation = approvals.pending_presentations()?.remove(0);
        assert_eq!(presentation.exchange_id.as_deref(), Some("exchange"));
        assert_eq!(presentation.thread, thread);
        if deny_request {
            assert!(matches!(&presentation.request.scope,
                ApprovalScope::Item { thread_id, turn_id, item_id }
                    if thread_id == &scope.thread_id && turn_id == &scope.turn_id && item_id == &item
            ));
        } else {
            assert!(matches!(&presentation.request.scope,
                ApprovalScope::Thread { thread_id } if thread_id == &scope.thread_id
            ));
        }

        let target = if deny_request {
            "fixture/ping"
        } else {
            "fixture/other"
        };
        save_rules(
            &mut other,
            &[(CATEGORY_MCP.into(), target.into(), PermissionDecision::Deny)],
        )?;
        let answer = approvals.resolve_for_session(
            "approval",
            presentation.request.request_id.as_str(),
            &[ApprovalAnswer {
                item_id: presentation.request.targets[0]
                    .target_id
                    .as_str()
                    .to_owned(),
                choice_id: "allow_exact".into(),
            }],
        );
        if deny_request {
            assert!(answer.unwrap_err().to_string().contains("now denies"));
            assert_eq!(pending.await?, ApprovalResolution::DenyPolicy);
        } else {
            answer?;
            assert_eq!(pending.await?, ApprovalResolution::AllowOnce);
        }
        assert!(approvals.pending_presentations()?.is_empty());
        let saved = PermissionStore::load(&path, directory.path())?.compiled();
        let rules = &saved.document.permission[CATEGORY_MCP];
        assert_eq!(rules[target], PermissionDecision::Deny);
        if !deny_request {
            assert_eq!(rules["fixture/ping"], PermissionDecision::Allow);
        }
    }
    Ok(())
}

/// Parse commands before applying a wildcard grant or the session's approval mode.
#[tokio::test]
async fn invalid_shell_syntax_cannot_bypass_analysis_or_change_saved_rules() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let path = directory.path().join("permissions.toml");
    let policy = r#"permission.bash = { "*" = "allow" }"#;
    std::fs::write(&path, policy)?;
    let approvals = load_approvals(&path, directory.path())?;
    let command = |text: &str| PermissionRequest {
        id: "parse-error".into(),
        provider: forge_provider_api::ProviderId::new("mock").unwrap(),
        subject: PermissionSubject::Unattached,
        reason: None,
        target_list: vec![PermissionTarget::Command {
            command: text.into(),
            shell: Some(forge_shell::shell::CommandShell::PowerShell),
        }],
    };
    for mode in [ApprovalMode::Ask, ApprovalMode::Deny, ApprovalMode::Allow] {
        let error = approvals
            .authorize(
                mode,
                command("probe 'unfinished"),
                open_policy(directory.path()),
                ApprovalRequester::managed(None),
            )
            .await
            .unwrap_err();
        assert!(matches!(
            error.kind(),
            crate::HarnessError::CommandAnalysisError(_)
        ));
        assert!(error.to_string().contains("shell_command_parse_error"));
        assert!(approvals.pending_presentations()?.is_empty());
        assert_eq!(
            approvals
                .authorize(
                    mode,
                    command("probe corrected"),
                    open_policy(directory.path()),
                    ApprovalRequester::managed(None),
                )
                .await?,
            ApprovalResolution::AllowOnce
        );
    }
    assert_eq!(std::fs::read_to_string(path)?, policy);
    Ok(())
}

/// Let the user judge a command whose name nothing on this machine provides.
#[tokio::test]
async fn unknown_powershell_command_reaches_the_approval_prompt() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let approvals = load_approvals(&directory.path().join("permissions.toml"), directory.path())?;
    let scope = InvocationScope::new(ThreadIdentity::root("approval"), "exchange");
    let (sink, _stream) = crate::session::provider::events::channel(scope);
    let target = PermissionTarget::Command {
        command: "Invoke-FixtureTypo -Verbose".into(),
        shell: Some(forge_shell::shell::CommandShell::PowerShell),
    };
    let pending = approvals.authorize(
        ApprovalMode::Ask,
        normalized_permission("unknown-command", vec![target.clone()]),
        open_policy(directory.path()),
        ApprovalRequester::managed(Some(&sink)),
    );
    tokio::pin!(pending);
    assert!(futures_util::poll!(&mut pending).is_pending());
    let presentation = approvals.pending_presentations()?.remove(0);
    assert_eq!(presentation.request.targets[0].target, target);
    Ok(())
}
