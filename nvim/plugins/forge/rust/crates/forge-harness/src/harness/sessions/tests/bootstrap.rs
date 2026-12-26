use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_syntax::syntax::SourceAnalysis;
use std::sync::Arc;

use super::super::{
    HarnessHost, InitializationMode, InitializeRequest, Initialized, SessionHandle,
};
use crate::error::Result;
use crate::protocol::input::ApplyInput;
use forge_protocol::{
    message::{Request, Response},
    outbound::MessageSender,
};

/// Drive sessions directly without an editor connection.
pub(crate) struct SessionFixture(HarnessHost);

impl std::ops::Deref for SessionFixture {
    type Target = HarnessHost;
    fn deref(&self) -> &HarnessHost {
        &self.0
    }
}

impl SessionFixture {
    pub(crate) fn new(
        providers: forge_provider_api::registry::ProviderSource,
        repository: Arc<RepositoryStore>,
        diff: Arc<DiffEngine>,
        syntax: Arc<SourceAnalysis>,
    ) -> Self {
        Self(HarnessHost::new(providers, repository, diff, syntax))
    }

    pub(crate) async fn open_session(
        &self,
        id: u64,
        initialize: InitializeRequest,
    ) -> Result<Response> {
        let started = self
            .0
            .initialize(initialize, InitializationMode::Session)
            .await?;
        let Initialized::Session(started) = started else {
            unreachable!("session mode opens a session");
        };
        Ok(Response::success(id, started.reply)?)
    }

    pub(crate) async fn document(
        &self,
        session: Option<String>,
        request: crate::session::timeline::ViewRequest,
        _sink: &MessageSender,
    ) -> Result<super::super::SessionViewReply> {
        self.0.view(session, request).await
    }

    pub(crate) async fn handle_request(
        &self,
        session: Option<String>,
        request: Request,
        sink: &MessageSender,
    ) -> Result<()> {
        let method = crate::protocol::RuntimeMethod::decode(&request.method)?;
        Box::pin(self.0.handle_request(session, method, request, sink)).await
    }
}

/// Discard unused frames until the channel closes and report receive errors through the handle.
pub(super) fn drain_output(
    mut output: forge_protocol::outbound::MessageReceiver,
) -> tokio::task::JoinHandle<Result<()>> {
    tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok(())
    })
}

/// Create the isolated service runtime used by session tests.
pub(super) fn service() -> SessionFixture {
    service_with(&Default::default())
}

pub(super) fn service_with(providers: &forge_provider_fixtures::MockProvider) -> SessionFixture {
    let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
        forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
            workers: 1,
            jobs: 1,
        }),
    ));
    let diff = forge_diff::engine::DiffEngine::new(
        std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
        syntax.clone(),
        syntax.pool(),
    );
    SessionFixture::new(
        providers.source(),
        Arc::new(RepositoryStore::default()),
        diff,
        syntax,
    )
}

/// Create mock session settings rooted in the scenario directory.
pub(super) fn initialize(fixture: &tempfile::TempDir, command: &str) -> InitializeRequest {
    let mut request = super::super::mock_session(fixture.path(), "service-test");
    request.provider.command.push(command.into());
    request
}

/// Submit one user input at the queue's current control revision, as the editor does, so input
/// submitted after a control operation such as undo resumes the suspended queue.
pub(super) async fn submit_input(
    service: &SessionFixture,
    handle: &SessionHandle,
    session_id: &str,
    request_id: u64,
    input_id: &str,
    text: &str,
    sink: &forge_protocol::outbound::MessageSender,
) -> Result<()> {
    let pause_revision = handle.services.view.input.snapshot()?.pause_revision;
    service
        .handle_request(
            Some(session_id.to_owned()),
            forge_protocol::RpcRequest::into_request(
                {
                    let mut input = ApplyInput::submit(input_id, text)?;
                    input.operation.pause_revision = pause_revision;
                    input
                },
                request_id,
            )?,
            sink,
        )
        .await
}
