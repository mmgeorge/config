use forge_harness::error::Result;
use forge_harness::session::ApprovalMode;
use forge_harness::session::approvals::{
    document::{CATEGORY_BASH, CATEGORY_MCP, PermissionDecision},
    store::PermissionStore,
};
use forge_harness::session::provider::{
    ApprovalScope, InvocationScope, ThreadOwner,
    approval::{ApprovalAnswer, ApprovalResolution, PermissionCoordinator},
    events,
};
use forge_provider_api::permissions::{PermissionRequest, PermissionSubject, PermissionTarget};

/// Honor another host's grant without prompting again or retiring this turn.
#[tokio::test]
async fn shared_grant_is_visible_before_requesting_approval() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let path = directory.path().join("permissions.toml");
    let coordinator = PermissionCoordinator::load(&path, directory.path())?;
    let mut other = PermissionStore::load(&path, directory.path())?;
    other.set_rule_list(&[(
        CATEGORY_BASH.into(),
        "probe".into(),
        PermissionDecision::Allow,
    )])?;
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
        coordinator
            .authorize(ApprovalMode::Deny, request, None, None)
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
        let coordinator = PermissionCoordinator::load(&path, directory.path())?;
        let mut other = PermissionStore::load(&path, directory.path())?;
        let owner = ThreadOwner::root("approval");
        let scope = InvocationScope::new(owner.clone(), "exchange");
        let (sink, _stream) = events::channel(scope.clone());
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
        let pending = coordinator.authorize(ApprovalMode::Ask, request, None, Some(&sink));
        tokio::pin!(pending);
        assert!(futures_util::poll!(&mut pending).is_pending());
        let view = coordinator.pending_list()?.remove(0);
        let presentation = coordinator.pending_presentations()?.remove(0);
        assert_eq!(view.exchange_id.as_deref(), Some("exchange"));
        assert!(view.turn_id.is_none());
        assert_eq!(presentation.execution_owner, owner);
        assert_eq!(presentation.request.request_id.as_str(), view.id);
        if deny_request {
            assert!(matches!(presentation.request.scope,
                ApprovalScope::Item { thread_id, turn_id, item_id }
                    if thread_id == scope.thread_id && turn_id == scope.turn_id && item_id == item
            ));
        } else {
            assert!(matches!(presentation.request.scope,
                ApprovalScope::Thread { thread_id } if thread_id == scope.thread_id
            ));
        }

        let target = if deny_request {
            "fixture/ping"
        } else {
            "fixture/other"
        };
        other.set_rule_list(&[(CATEGORY_MCP.into(), target.into(), PermissionDecision::Deny)])?;
        let answer = coordinator
            .resolve(
                &view.id,
                &[ApprovalAnswer {
                    item_id: view.item_list[0].id.clone(),
                    choice_id: "allow_exact".into(),
                }],
                None,
            )
            .await;
        if deny_request {
            assert!(answer.unwrap_err().to_string().contains("now denies"));
            assert_eq!(pending.await?, ApprovalResolution::DenyPolicy);
        } else {
            answer?;
            assert_eq!(pending.await?, ApprovalResolution::AllowOnce);
        }
        assert!(coordinator.pending_list()?.is_empty());
        let saved = PermissionStore::load(&path, directory.path())?.compiled();
        let rules = &saved.document.permission[CATEGORY_MCP];
        assert_eq!(rules[target], PermissionDecision::Deny);
        if !deny_request {
            assert_eq!(rules["fixture/ping"], PermissionDecision::Allow);
        }
    }
    Ok(())
}

/// Reject malformed manual edits without replacing the original document.
#[test]
fn malformed_permissions_block_a_rule_merge() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let path = directory.path().join("permissions.toml");
    let mut store = PermissionStore::load(&path, directory.path())?;
    std::fs::write(&path, "[permission")?;
    let error = store
        .set_rule_list(&[(
            CATEGORY_MCP.into(),
            "fixture/ping".into(),
            PermissionDecision::Allow,
        )])
        .unwrap_err();
    assert!(
        forge_harness::history::distinct_cause_message(&error)
            .contains("validate permission document")
    );
    assert_eq!(std::fs::read_to_string(path)?, "[permission");
    Ok(())
}

/// Parse commands before applying a wildcard grant or the session's approval mode.
#[tokio::test]
async fn invalid_shell_syntax_cannot_bypass_analysis_or_change_saved_rules() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let path = directory.path().join("permissions.toml");
    let policy = r#"permission.bash = { "*" = "allow" }"#;
    std::fs::write(&path, policy)?;
    let coordinator = PermissionCoordinator::load(&path, directory.path())?;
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
        let error = coordinator
            .authorize(mode, command("probe 'unfinished"), None, None)
            .await
            .unwrap_err();
        assert!(matches!(
            error.kind(),
            forge_harness::HarnessError::CommandAnalysisError(_)
        ));
        assert!(error.to_string().contains("shell_command_parse_error"));
        assert!(coordinator.pending_list()?.is_empty());
        assert_eq!(
            coordinator
                .authorize(mode, command("probe corrected"), None, None)
                .await?,
            ApprovalResolution::AllowOnce
        );
    }
    assert_eq!(std::fs::read_to_string(path)?, policy);
    Ok(())
}
