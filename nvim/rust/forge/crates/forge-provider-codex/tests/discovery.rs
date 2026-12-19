//! Exercise launch failures through the registered adapter.
#![cfg(unix)]

use forge_provider_api::{
    OperationCancellation, OperationContext, OperationId, ProviderError, ProviderLaunch,
    catalog::{QueryContext, WorkspaceContext},
    error::RuntimeLaunchFailure,
};
use forge_provider_codex::REGISTRATION;
use std::os::unix::fs::PermissionsExt;

/// Preserve a denied executable launch through catalog discovery without calling it missing.
#[tokio::test]
async fn catalog_launch_permission_denied_retains_cause() {
    let directory = tempfile::tempdir().unwrap();
    let program = directory.path().join("not-executable");
    std::fs::write(&program, "not an executable").unwrap();
    std::fs::set_permissions(&program, std::fs::Permissions::from_mode(0o600)).unwrap();
    let launch = ProviderLaunch {
        kind: REGISTRATION.identity(),
        command: vec![program.to_str().unwrap().into()],
    };
    let provider = (REGISTRATION.create)(
        launch,
        directory.path().join("runtime"),
        forge_provider_api::registration::ProviderAllocation::Dedicated,
    )
    .unwrap()
    .adapter;
    let query = QueryContext::Workspace(WorkspaceContext {
        workspace: directory.path().to_str().unwrap().into(),
    });
    let error = provider
        .model_list(context("models"), query)
        .await
        .unwrap_err();
    assert!(
        error
            .attached_sources()
            .iter()
            .any(|cause| cause.is::<std::io::Error>())
    );
    assert!(matches!(
        error.outcome(),
        ProviderError::RuntimeLaunch {
            runtime,
            failure: RuntimeLaunchFailure::PermissionDenied,
            ..
        } if runtime == &program
    ));
    let message = error.to_string();
    assert!(message.contains("permission denied"), "{message}");
    assert!(!message.contains("executable not found"), "{message}");
    provider.shutdown(context("shutdown")).await.unwrap();
}

/// Give each provider operation an independent cancellation channel.
fn context(id: &str) -> OperationContext {
    let (_, cancellation) = OperationCancellation::channel();
    OperationContext::unbounded(OperationId::new(id).unwrap(), cancellation)
}
