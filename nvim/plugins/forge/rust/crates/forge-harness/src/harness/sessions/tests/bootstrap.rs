use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_syntax::syntax::SourceAnalysis;
use std::sync::Arc;

use super::super::{HarnessHost, InitializationMode, InitializeRequest};
use crate::error::Result;
use forge_protocol::{
    message::{Request, Response},
    outbound::MessageSender,
};

/// Drive real owners directly, without the host router or an editor connection.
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
        self.0
            .initialize_session(initialize, InitializationMode::Session, |result| {
                Ok(Response::success(id, result?)?)
            })
            .await
    }

    pub(crate) async fn document(
        &self,
        session: Option<String>,
        request: crate::session::presentation::session::PresentationRequest,
        _sink: &MessageSender,
    ) -> Result<super::super::DocumentReply> {
        let document = self.0.document(session).await?;
        if let Some(result) = document.update_diff(&request).await? {
            return Ok(super::super::DocumentReply::Diff(result));
        }
        document.render(request).await
    }

    pub(crate) async fn dispatch(
        &self,
        session: Option<String>,
        request: Request,
        sink: &MessageSender,
    ) -> Result<()> {
        let method = crate::protocol::RuntimeMethod::decode(&request.method)?;
        Box::pin(self.0.dispatch(session, method, request, sink)).await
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

/// Create the isolated service runtime used by owner workflows.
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
        1,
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
