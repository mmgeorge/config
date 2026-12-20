//! Exercise command resolution through workspace model discovery.

use forge_provider_antigravity::REGISTRATION;
use forge_provider_api::{
    OperationCancellation, OperationContext, OperationId, ProviderLaunch,
    catalog::{QueryContext, WorkspaceContext},
};

/// Distinguish stale overrides from standalone servers that require a configuration change.
#[tokio::test]
async fn discovery_explains_unusable_command_overrides() {
    let directory = tempfile::tempdir().unwrap();
    for (program, reason) in [
        ("agy.exe", "Antigravity command override is unavailable"),
        ("agy_acp_server.exe", "standalone ACP server is retired"),
    ] {
        let launch = ProviderLaunch {
            kind: REGISTRATION.identity(),
            command: vec![directory.path().join(program).to_str().unwrap().into()],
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
            error.message().is_some_and(|text| text.contains(reason)),
            "{error:?}"
        );
        provider.shutdown(context("shutdown")).await.unwrap();
    }
}

/// Give each provider operation an independent cancellation channel.
fn context(id: &str) -> OperationContext {
    let (_, cancellation) = OperationCancellation::channel();
    OperationContext::unbounded(OperationId::new(id).unwrap(), cancellation)
}
