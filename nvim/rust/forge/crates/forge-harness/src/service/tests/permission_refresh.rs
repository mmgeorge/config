use super::bootstrap::{initialize, service};
use super::owner_transition::submit_input;
use crate::provider::test_support::{EventFixtureProvider, host_fixture_provider, native_result};
use anyhow::{Context, Result};
use forge_provider_api::permissions::{
    PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
};
use std::time::Duration;

/// Only a native request exposes the live authorizer and the control context it must preserve.
#[tokio::test]
async fn permission_refresh_updates_writes_without_disabling_unrelated_control_tools() -> Result<()>
{
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let mut initialization = initialize(&root, "mock");
    let path = root.path().join("policy.json");
    initialization.permission_file = Some(path.display().to_string());
    let service = service();
    service.open_session(1, initialization).await?;
    let registry = service.registry().await?;
    let session = registry.initial_session_id();
    let controller = registry.resolve(session).await?;
    let permissions = controller.broker.lock().await.permission_coordinator();
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let gate = std::sync::Arc::new(tokio::sync::Semaphore::new(0));
    let release = gate.clone();
    let native = EventFixtureProvider::new(
        forge_provider_fixtures::catalog()
            .descriptor(
                &forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .unwrap(),
            )
            .unwrap(),
        move |request, _sink, start, _cancelled| {
            let started = started.clone();
            let gate = gate.clone();
            async move {
                start.observed(1).await?;
                let _ = started.send(request.clone());
                crate::provider::test_support::wait_gate(&gate).await?;
                Ok(native_result(
                    &request,
                    forge_provider_api::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                ))
            }
        },
    );
    let provider = host_fixture_provider(
        &controller.data_root,
        permissions,
        controller.trace.clone(),
        native,
    );
    *controller.provider.write().unwrap() = provider.clone();
    controller
        .broker
        .lock()
        .await
        .set_provider_for_test(provider);
    let (sink, output) = forge_protocol::outbound::channel();
    let reader = super::bootstrap::drain_output(output);
    controller.attach_input(&sink).await?;
    std::fs::write(
        &path,
        r#"{"permission":{"edit":{".":"allow","blocked.md":"deny"}}}"#,
    )?;
    submit_input(
        &service,
        &controller,
        session,
        2,
        "write",
        "Write the file",
        &sink,
    )
    .await?;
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

    // Capture the broker's tool context the way a turn does, before the other writer's edit.
    let context = controller
        .broker
        .lock()
        .await
        .provider_request(
            crate::provider::ProviderInput::from_user_text(""),
            crate::provider::PromptMode::Chat,
        )?
        .control_context
        .context("the broker built no control context")?;
    let executor = crate::tools::ControlToolExecutor::new(context);
    let list_checks = || crate::tools::ControlToolInvocation {
        item_id: None,
        call_id: None,
        task_permit: None,
        name: "check_definition_list".into(),
        arguments: serde_json::json!({}).into(),
    };
    let before = executor.execute(list_checks()).await;
    assert!(before.is_ok(), "{:#}", before.err().unwrap());

    let mut other_writer = crate::permissions::store::PermissionStore::load(&path, root.path())?;
    other_writer.set_rule_list(&[(
        crate::permissions::document::CATEGORY_BASH.into(),
        "git checkout".into(),
        crate::permissions::document::PermissionDecision::Deny,
    )])?;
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
    let after = executor.execute(list_checks()).await;

    // A subsequent edit reverses the decisions for the very same paths on this turn.
    std::fs::write(
        &path,
        r#"{"permission":{"edit":{".":"allow","allowed.md":"deny"}}}"#,
    )?;
    let now_allowed = authorize("after-allow", "blocked.md").await;
    let now_blocked = authorize("after-deny", "allowed.md").await;
    release.add_permits(1);
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    assert!(matches!(allowed, PermissionResponse::Allow), "{allowed:?}");
    assert!(
        matches!(blocked, PermissionResponse::Deny { .. }),
        "{blocked:?}"
    );
    assert!(matches!(read, PermissionResponse::Allow), "{read:?}");
    assert!(after.is_ok(), "{:#}", after.err().unwrap());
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
