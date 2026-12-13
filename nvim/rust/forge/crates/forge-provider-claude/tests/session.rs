//! Check session admission through the registered Claude adapter.

use forge_provider_api::{
    OperationCancellation, OperationContext, OperationId, ProviderError, ProviderLaunch,
    ProviderTrace, ProviderTraceRecord, SessionConfiguration, SessionHistory, SessionMode,
    SessionRequest,
    access::AccessPolicy,
    approval::ApprovalMode,
    capability::{ProviderFeature, UnsupportedCapability},
    testing::root_thread,
};
use forge_provider_claude::REGISTRATION;
use std::sync::Arc;

struct IgnoreTrace;

impl ProviderTrace for IgnoreTrace {
    fn record(&self, _: ProviderTraceRecord) {}
}

/// Report unsupported sandbox authority before attempting to launch a missing CLI.
#[tokio::test]
async fn unsupported_options_reject_before_launch() {
    let directory = tempfile::tempdir().unwrap();
    let launch = ProviderLaunch {
        kind: REGISTRATION.identity(),
        command: vec![
            directory
                .path()
                .join("missing-claude")
                .to_str()
                .unwrap()
                .into(),
        ],
    };
    let provider = (REGISTRATION.create)(launch, directory.path().join("runtime"), false)
        .unwrap()
        .adapter;
    let mut request = SessionRequest {
        thread_id: root_thread("claude-owner"),
        mode: SessionMode::Interactive,
        workspace: directory.path().to_str().unwrap().into(),
        history: SessionHistory::Durable { resume: None },
        configuration: SessionConfiguration {
            model: Default::default(),
            access: AccessPolicy::default(),
            approval: ApprovalMode::Ask,
            resources: Default::default(),
        },
        resource_lease: None,
        tools: Vec::new(),
        tool_endpoint: None,
        system_instructions: String::new(),
        trace: Arc::new(IgnoreTrace),
    };
    request.configuration.access.sandbox = true;
    assert!(matches!(
        provider.thread_open(context("open"), request).await,
        Err(ProviderError::Unsupported(UnsupportedCapability(
            ProviderFeature::OsSandbox
        )))
    ));
    provider.shutdown(context("shutdown")).await.unwrap();
}

/// Give each provider operation an independent cancellation channel.
fn context(id: &str) -> OperationContext {
    let (_, cancellation) = OperationCancellation::channel();
    OperationContext::unbounded(OperationId::new(id).unwrap(), cancellation)
}
