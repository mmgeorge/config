use super::bootstrap::{initialize, service};
use super::owner_transition::submit_input;
use crate::provider::test_support::{EventFixtureProvider, host_fixture_provider, native_result};
use anyhow::{Context, Result};
use forge_provider_api::permissions::{
    PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
};
use std::time::Duration;

#[tokio::test]
async fn permission_edit_before_turn_allows_first_write() -> Result<()> {
    write_after_edit(false).await
}

#[tokio::test]
async fn permission_edit_during_turn_allows_next_write() -> Result<()> {
    write_after_edit(true).await
}

async fn write_after_edit(during_turn: bool) -> Result<()> {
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
    let store = permissions.store();
    let initial_epoch = store.read().unwrap().revocation_epoch();
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let gate = std::sync::Arc::new(tokio::sync::Semaphore::new(0));
    let release = gate.clone();
    let native = EventFixtureProvider::new(
        forge_providers::registry::descriptor(
            &forge_providers::registry::nonselectable_id().unwrap(),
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
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    let edit = || {
        std::fs::write(
            &path,
            r#"{"permission":{"edit":{".":"allow","blocked.md":"deny"}}}"#,
        )
    };
    if !during_turn {
        edit()?;
    }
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
    if during_turn {
        edit()?;
    } else {
        assert_ne!(store.read().unwrap().revocation_epoch(), initial_epoch);
    }
    let authorize = |file: &str| {
        request.permissions.authorize(
            &request.scope,
            PermissionRequest {
                id: file.to_owned(),
                provider: forge_provider_api::ProviderId::new("mock").unwrap(),
                subject: PermissionSubject::Unattached,
                reason: None,
                target_list: vec![PermissionTarget::Write {
                    path: file.to_owned(),
                }],
            },
        )
    };
    let allowed = authorize("allowed.md").await;
    let blocked = authorize("blocked.md").await;
    release.add_permits(1);
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    assert!(matches!(allowed, PermissionResponse::Allow), "{allowed:?}");
    assert!(
        matches!(blocked, PermissionResponse::Deny { .. }),
        "{blocked:?}"
    );
    Ok(())
}
