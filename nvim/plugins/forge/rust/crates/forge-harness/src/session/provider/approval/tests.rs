use super::*;
use crate::session::approvals::document::{CATEGORY_BASH, CATEGORY_EDIT, CATEGORY_READ};
use crate::session::provider::events::QueueItem;
use crate::session::provider::{HarnessEvent, InvocationScope, ThreadIdentity, TurnAddress};
use forge_provider_api::permissions::{PermissionRequest, PermissionTarget};

fn scope() -> InvocationScope {
    InvocationScope {
        thread_id: forge_provider_api::ThreadId::from(ThreadIdentity::root("approval")),
        exchange_id: "exchange".into(),
        turn_id: forge_provider_api::TurnId::new("invocation").unwrap(),
    }
}

/// Gate every reported tui-test invocation before saved rules and automatic approval.
#[tokio::test]
async fn tui_test_gate_is_scoped_and_preserves_saved_rules() -> crate::error::Result<()> {
    use super::*;
    use crate::history::{HistoryStore, test::session};
    use crate::settings::{PortableSettings, SettingScope, SettingTarget, SettingsStore};
    use forge_shell::shell::CommandShell;

    let root = tempfile::tempdir()?;
    let workspace = dunce::canonicalize(root.path())?;
    let settings_root = workspace.join("settings");
    let original = session("approval", &workspace.to_string_lossy());
    HistoryStore::open(&settings_root)?.save_session(&original)?;
    let approvals =
        Approvals::load(workspace.join("permissions.toml"), &workspace)?;
    approvals.store().write().unwrap().set_rule_list(&[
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
    ])?;
    let scope = scope();
    approvals.directory_by_scope.lock().unwrap().insert(
        scope.clone(),
        Arc::new(DirectoryPolicy {
            amendment: None,
            root_write_scope: None,
            access: Default::default(),
            workspace: workspace.clone(),
            session_id: "approval".into(),
            settings_root: Some(settings_root.clone()),
        }),
    );
    let mut settings = SettingsStore::open(&settings_root)?;
    let request = |command: &str, mode| {
        approvals.authorize_scoped(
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
            Some(TurnAddress {
                scope: scope.clone(),
                thread_id: forge_provider_api::ThreadId::new("native").unwrap(),
                turn_id: forge_provider_api::TurnId::new("turn").unwrap(),
            }),
            None,
            None,
            ApprovalSource::Provider,
        )
    };
    for command in [
        "tui-test --session forge-smoke run --cols 140 nvim -i NONE",
        "tui-test state",
        "Write-Output ready; C:/tools/TUI-TEST.exe --session forge-smoke state",
    ] {
        let error = request(command, ApprovalMode::Allow).await.unwrap_err();
        assert!(
            error.chain().any(|cause| cause.is::<TuiTestDisabledError>()),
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

#[test]
fn simultaneous_invocations_keep_distinct_directory_write_policies() -> Result<()> {
    let root = tempfile::tempdir()?;
    let (request, address) = directory_request(root.path())?;
    let approvals =
        Approvals::load(root.path().join("permissions.toml"), root.path())?;
    let _active = approvals.directories(None, &request, &address.scope, None)?;
    let later_scope = InvocationScope::new(request.thread()?, "later-policy");
    let mut later = request.clone();
    later.access.write_access = crate::session::WriteScope::Off;
    let other = approvals.directories(None, &later, &later_scope, None)?;
    assert!(approvals.writes_disabled(Some(&later_scope))?);
    assert!(!approvals.writes_disabled(Some(&address.scope))?);
    drop(other);
    assert!(
        approvals
            .directories(None, &request, &address.scope, None)
            .is_err(),
        "live ownership was replaced"
    );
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
            let choice = |id: &str| item.choices.iter().find(|choice| choice.choice_id() == id);
            let workspace_write = choice("allow_workspace_write");
            let selected = if item.detail.starts_with(workspace_path) {
                let grant = workspace_write.unwrap();
                let [rule] = grant.rules() else {
                    panic!("expected one workspace rule")
                };
                assert_eq!(rule.category.saved_category(), CATEGORY_EDIT);
                assert_eq!(rule.pattern, workspace_path);
                assert!(grant.directory_grants().is_empty());
                grant
            } else {
                assert!(workspace_write.is_none());
                let grant = choice("allow_global_directory").unwrap();
                assert_eq!(grant.directory_grants()[0].path, external_path);
                if matches!(&item.target, PermissionTarget::Write { .. }) {
                    let [rule] = choice("allow_broad").unwrap().rules() else {
                        panic!("expected one directory rule");
                    };
                    assert_eq!(rule.category.saved_category(), CATEGORY_EDIT);
                    assert_eq!(rule.pattern, external_path);
                }
                grant
            };
            ApprovalAnswer {
                item_id: item.target_id.as_str().to_owned(),
                choice_id: selected.choice_id().to_owned(),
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
    let approvals =
        Approvals::load(root.path().join("permissions.toml"), &workspace)?;
    approvals.store().write().unwrap().set_rule_list(&[(
        CATEGORY_EDIT.into(),
        ".".into(),
        PermissionDecision::Ask,
    )])?;
    let (request, turn) = directory_request(&workspace)?;
    let directories = approvals.directories(Some(&settings_root), &request, &turn.scope, None)?;
    let (sink, mut stream) = crate::session::provider::events::channel(turn.scope.clone());
    let address = Some(turn.clone());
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
    let waiting_address = address.clone();
    let waiter = tokio::spawn(async move {
        pending_approvals
            .authorize(ApprovalMode::Ask, permission, waiting_address, Some(&sink))
            .await
    });
    let event = stream.recv().await.unwrap().unwrap();
    let approval = approval(event);
    assert_eq!(approval.targets.len(), 3);
    let workspace_path = dunce::canonicalize(&workspace)?.display().to_string();
    let external_path = dunce::canonicalize(&external)?.display().to_string();
    let answers = directory_grants(&approval, &workspace_path, &external_path);
    approvals.resolve(approval.request_id.as_str(), &answers, None)?;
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
        approvals.authorize(ApprovalMode::Ask, permission, address.clone(), None)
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
    approvals.store().write().unwrap().set_rule_list(&[(
        CATEGORY_EDIT.into(),
        protected.display().to_string(),
        PermissionDecision::Deny,
    )])?;
    assert_eq!(
        ask(write("protected", &protected)).await?,
        ApprovalResolution::DenyPolicy
    );
    drop(directories);
    let _reopened = approvals.directories(Some(&settings_root), &request, &turn.scope, None)?;
    assert_eq!(ask(original).await?, ApprovalResolution::AllowOnce);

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
    approvals.store().write().unwrap().set_rule_list(&[(
        CATEGORY_READ.into(),
        dunce::canonicalize(&external)?
            .join("read.txt")
            .display()
            .to_string(),
        PermissionDecision::Deny,
    )])?;
    let denied = normalized_permission(
        "denied",
        vec![PermissionTarget::Read {
            path: path.to_string_lossy().into_owned(),
        }],
    );
    assert_eq!(
        approvals
            .authorize(ApprovalMode::Allow, denied, address, None)
            .await?,
        ApprovalResolution::DenyPolicy
    );

    Ok(())
}

#[tokio::test(start_paused = true)]
async fn approval_mode_cannot_allow_an_expired_request() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let approvals = Approvals::load(
        directory.path().join("permissions.toml"),
        directory.path(),
    )?;
    let (sink, mut stream) = crate::session::provider::events::channel(scope());
    let waiting = approvals.authorize_scoped(
        ApprovalMode::Ask,
        mcp_approval_request(),
        None,
        Some(&sink),
        Some(Arc::new(ApprovalCancellation::default())),
        ApprovalSource::Managed,
    );
    tokio::pin!(waiting);
    assert!(futures_util::poll!(&mut waiting).is_pending());
    approval(stream.recv().await?.context("approval stream closed")?);
    tokio::time::advance(InputTimeout::default().duration()).await;

    approvals.apply_approval_mode(&scope().thread(), ApprovalMode::Allow)?;

    assert_eq!(waiting.await?, ApprovalResolution::TimedOut);
    assert!(approvals.pending_list()?.is_empty());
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
