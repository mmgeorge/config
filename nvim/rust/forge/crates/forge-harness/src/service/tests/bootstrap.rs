use forge_diff::cache::CacheLimits;
use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_syntax::syntax::SourceAnalysis;
use serde_json::json;
use std::sync::Arc;

use super::super::{InitializationMode, InitializeRequest, SessionQuestion, SessionRuntime};
use anyhow::Result;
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
        repository: Arc<RepositoryStore>,
        diff: Arc<DiffEngine>,
        syntax: Arc<SourceAnalysis>,
    ) -> Self {
        Self(SessionRuntime::new(
            forge_provider_fixtures::catalog(),
            repository,
            diff,
            syntax,
        ))
    }

    pub(crate) async fn open_session(
        &self,
        id: u64,
        initialize: InitializeRequest,
    ) -> Result<Response> {
        self.initialize_fixture(id, initialize, InitializationMode::Session)
            .await
    }

    pub(crate) async fn initialize_services(
        &self,
        id: u64,
        initialize: InitializeRequest,
    ) -> Result<Response> {
        self.initialize_fixture(id, initialize, InitializationMode::Services)
            .await
    }

    async fn initialize_fixture(
        &self,
        id: u64,
        initialize: InitializeRequest,
        mode: InitializationMode,
    ) -> Result<Response> {
        self.0
            .initialize_session(initialize, mode, |result| {
                Ok(Response::success(id, result?)?)
            })
            .await
    }

    pub(crate) async fn document(
        &self,
        session: Option<String>,
        request: crate::buffer::session::PresentationRequest,
        _sink: &MessageSender,
    ) -> Result<serde_json::Value> {
        let document = self.0.document(session).await?;
        if let Some(result) = document.update_diff(&request).await? {
            return Ok(result);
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
            if request.params.get("operation_id").is_none()
                && let Some(id) = request
                    .params
                    .pointer("/_command/id")
                    .and_then(serde_json::Value::as_str)
            {
                request.params["operation_id"] = json!(id);
            }
            if let Some(mut task) = super::super::task_request(&request)? {
                if let Some(identity) = request.params.get("_command") {
                    task.params["_command"] = identity.clone();
                }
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
            let preview = history.preview(request.id, request.params).await?;
            sink.send_response(Response::success(request.id, preview)?)
                .await?;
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
    let batch = SessionQuestion::batch(std::mem::take(&mut request.params))?;
    request.method = "session.active.question.answer".into();
    request.params = json!({"batch": &batch});
    Ok(batch)
}

/// Retain the saved facts inspected by controller tests. Host response shape is tested in the service.
fn fixture_report(id: u64, report: super::super::SharedReport) -> Result<Response> {
    use super::super::SharedReport;
    Ok(match report {
        SharedReport::Sessions(sessions) => Response::success(id, sessions)?,
        SharedReport::Usage(usage) => Response::success(id, usage)?,
        SharedReport::Performance(samples) => Response::success(id, samples)?,
        SharedReport::ProviderPreference(provider) => {
            Response::success(id, json!({"provider":provider}))?
        }
        SharedReport::ProviderFeatures { revision, features } => Response::success(
            id,
            json!({"revision":revision,"provider_features":features}),
        )?,
        SharedReport::SavedSettings {
            revision,
            operation: Some(operation),
        } => Response::success(
            id,
            json!({"id":operation,"revision":revision,"state":"saved"}),
        )?,
        SharedReport::SavedSettings {
            revision,
            operation: None,
        } => Response::success(id, json!({"revision":revision,"state":"saved"}))?,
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
    let diff = DiffEngine::new(CacheLimits::default(), 1);
    let syntax = SourceAnalysis::new(diff.analysis_pool());
    SessionFixture::new(Arc::new(RepositoryStore::default()), diff, syntax)
}

/// Create mock session settings rooted in the scenario directory.
pub(super) fn initialize(fixture: &tempfile::TempDir, command: &str) -> InitializeRequest {
    serde_json::from_value(json!({
        "workspace":fixture.path(),
        "data_root":fixture.path().join("data"),
        "client_id":"service-test",
        "provider":{"kind":"mock","command":[command]},
    }))
    .unwrap()
}
