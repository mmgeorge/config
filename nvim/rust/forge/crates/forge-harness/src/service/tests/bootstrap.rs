use crate::protocol::settings::{
    FeatureReport, ProviderPreference, SettingsReceipt, SettingsState,
};
use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_syntax::syntax::SourceAnalysis;
use std::sync::Arc;

use super::super::{InitializationMode, InitializeRequest, SessionQuestion, SessionRuntime};
use crate::error::Result;
use forge_protocol::{
    message::{Request, Response},
    outbound::MessageSender,
};

/// Drive real owners directly, without the host router or an editor connection.
pub(crate) struct SessionFixture(SessionRuntime);

impl std::ops::Deref for SessionFixture {
    type Target = SessionRuntime;
    fn deref(&self) -> &SessionRuntime {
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
        Self(SessionRuntime::new(providers, repository, diff, syntax))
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
        request: crate::buffer::session::PresentationRequest,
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
        mut request: Request,
        sink: &MessageSender,
    ) -> Result<()> {
        let question = if request.method == "session.active.question.answer_batch" {
            Some(prepare_batch(&mut request)?)
        } else {
            if let Ok(identity) =
                <super::super::OperationIdentity as serde::Deserialize>::deserialize(
                    &request.params,
                )
                && identity.operation_id.is_none()
                && let Some(command) = identity.command
            {
                super::super::identify_operation(&mut request, &command.id)?;
            }
            if let Some(task) = super::super::task_request(&request)? {
                request = task;
            }
            None
        };
        self.dispatch_question(session, request, sink, question)
            .await
    }

    pub(crate) async fn dispatch_question(
        &self,
        session: Option<String>,
        request: Request,
        sink: &MessageSender,
        question: Option<SessionQuestion>,
    ) -> Result<()> {
        let owner = self.0.prepare_owner(session.as_deref(), &request).await?;
        if request.method == "session.preview" {
            let history = self.0.history(sink).await?;
            let preview = history
                .preview(request.id, request.decode_params()?)
                .await?;
            sink.send_response(preview).await?;
            return Ok(());
        }
        if let Some(reply) =
            Box::pin(
                self.0
                    .dispatch(session, request, sink, owner, question, fixture_report),
            )
            .await?
        {
            reply.publish(sink, |completion| completion.body).await?;
        }
        Ok(())
    }
}

pub(super) fn prepare_batch(request: &mut Request) -> Result<SessionQuestion> {
    SessionQuestion::prepare_batch(request)
}

/// Retain the saved facts inspected by controller tests. Host response shape is tested in the service.
fn fixture_report(id: u64, report: super::super::SharedReport) -> Result<Response> {
    use super::super::SharedReport;
    Ok(match report {
        SharedReport::Sessions(sessions) => Response::success(id, sessions)?,
        SharedReport::Usage(usage) => Response::success(id, usage)?,
        SharedReport::Performance(samples) => Response::success(id, samples)?,
        SharedReport::ProviderPreference(provider) => {
            Response::success(id, ProviderPreference { provider })?
        }
        SharedReport::ProviderFeatures { revision, features } => Response::success(
            id,
            FeatureReport {
                revision,
                provider_features: features,
            },
        )?,
        SharedReport::SavedSettings {
            revision,
            operation,
        } => Response::success(
            id,
            SettingsReceipt {
                id: operation,
                revision: Some(revision),
                state: SettingsState::Saved,
            },
        )?,
    })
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

pub(super) fn service_with(providers: &forge_test::provider::MockProvider) -> SessionFixture {
    let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits { workers: 1, jobs: 1 })));
    let diff = forge_diff::engine::DiffEngine::new(std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())), syntax.clone(), syntax.pool(), 1);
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
