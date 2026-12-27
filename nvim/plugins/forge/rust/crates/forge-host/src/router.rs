use {
  crate::error::{Context, Result},
  forge_harness::protocol::RuntimeMethod,
  forge_protocol::{message::Response, outbound::MessageSender},
  serde::{Deserialize, Serialize},
};
pub(crate) mod reply;
mod status_anchor;

use {crate::services::Services, forge_protocol::message::Request};

mod editor;
mod git;
mod github;
mod harness;
mod issues;
mod markdown;
mod review;
mod status;

/// Host service and operation that handle one contract method.
pub(crate) enum RoutedMethod {
  PruneHistory,
  RenderDiagram,
  CancelDiagram,
  CacheUsage,
  Markdown(markdown::Route),
  Git(git::Route),
  Editor(editor::Route),
  Harness(harness::Route),
  Status(status::Route),
  Review(review::Route),
  Github(github::GithubRoute),
  RepositoryGeneration,
  Issue(issues::Route),
  Runtime(RuntimeMethod),
}

fn decode_method(method: &str) -> Result<RoutedMethod> {
  match method {
    "history.prune" => Ok(RoutedMethod::PruneHistory),
    "plan.diagram.render" => Ok(RoutedMethod::RenderDiagram),
    "plan.diagram.cancel" => Ok(RoutedMethod::CancelDiagram),
    "cache.usage" => Ok(RoutedMethod::CacheUsage),
    "markdown.preview" => Ok(RoutedMethod::Markdown(markdown::Route::MarkdownPreview)),
    "markdown.source_style" => Ok(RoutedMethod::Markdown(markdown::Route::MarkdownSourceStyle)),
    "text.initialize" => Ok(RoutedMethod::Editor(editor::Route::TextInitialize)),
    "text.correct" => Ok(RoutedMethod::Editor(editor::Route::TextCorrect)),
    "editor.preferences" => Ok(RoutedMethod::Editor(editor::Route::EditorPreferences)),
    "text.harper.settings" => Ok(RoutedMethod::Editor(editor::Route::HarperSettings)),
    "github.actor.get" => Ok(RoutedMethod::Github(github::GithubRoute::ActorGet)),
    "github.notification.action" => {
      Ok(RoutedMethod::Github(github::GithubRoute::NotificationAction))
    },
    "github.notification.list" => Ok(RoutedMethod::Github(github::GithubRoute::NotificationList)),
    "github.pull_request.creation.context" => {
      Ok(RoutedMethod::Github(github::GithubRoute::PullRequestCreationContext))
    },
    "github.pull_request.creation.prepare" => {
      Ok(RoutedMethod::Github(github::GithubRoute::PullRequestCreationPrepare))
    },
    "github.review.mutate" => Ok(RoutedMethod::Github(github::GithubRoute::ReviewMutate)),
    "github.recovery.inspect" => Ok(RoutedMethod::Github(github::GithubRoute::RecoveryInspect)),
    "github.recovery.resolve" => Ok(RoutedMethod::Github(github::GithubRoute::RecoveryResolve)),
    "github.recovery.acknowledge" => {
      Ok(RoutedMethod::Github(github::GithubRoute::RecoveryAcknowledge))
    },
    "github.recovery.draft.settle" => {
      Ok(RoutedMethod::Github(github::GithubRoute::RecoveryDraftSettle))
    },
    "github.review.draft.get" => Ok(RoutedMethod::Github(github::GithubRoute::ReviewDraftGet)),
    "github.review.draft.save" => Ok(RoutedMethod::Github(github::GithubRoute::ReviewDraftSave)),
    "session.initialize" => Ok(RoutedMethod::Harness(harness::Route::SessionInitialize)),
    "session.active.document" => Ok(RoutedMethod::Harness(harness::Route::SessionDocument)),
    "repository.revision.list" => Ok(RoutedMethod::Git(git::Route::RepositoryRevisionList)),
    "repository.write" => Ok(RoutedMethod::Git(git::Route::RepositoryWrite)),
    "repository.generation" => Ok(RoutedMethod::RepositoryGeneration),
    "utility.settings" => Ok(RoutedMethod::Harness(harness::Route::UtilitySettings)),
    "repository.status.document" => {
      Ok(RoutedMethod::Status(status::Route::RepositoryStatusDocument))
    },
    "repository.status.context" => Ok(RoutedMethod::Status(status::Route::RepositoryStatusContext)),
    "repository.status.navigate" => {
      Ok(RoutedMethod::Status(status::Route::RepositoryStatusNavigate))
    },
    "github.issue.document" => Ok(RoutedMethod::Issue(issues::Route::Document)),
    "repository.source.document" => {
      Ok(RoutedMethod::Editor(editor::Route::RepositorySourceDocument))
    },
    "github.issue.list" => Ok(RoutedMethod::Issue(issues::Route::List)),
    "github.issue.sync" => Ok(RoutedMethod::Issue(issues::Route::Sync)),
    "github.repository.metadata" => {
      Ok(RoutedMethod::Github(github::GithubRoute::RepositoryMetadata))
    },
    "github.review.document.open" => Ok(RoutedMethod::Review(review::Route::Open)),
    "github.review.document.render" => Ok(RoutedMethod::Review(review::Route::Render)),
    "github.review.document.section.get" => Ok(RoutedMethod::Review(review::Route::SectionGet)),
    "github.review.document.load" => Ok(RoutedMethod::Review(review::Route::Load)),
    "github.review.document.header.load" => Ok(RoutedMethod::Review(review::Route::HeaderLoad)),
    "github.review.document.view.set" => Ok(RoutedMethod::Review(review::Route::ViewSet)),
    "github.review.document.input.apply" => Ok(RoutedMethod::Review(review::Route::InputApply)),
    "github.review.document.batch.begin" => Ok(RoutedMethod::Review(review::Route::BatchBegin)),
    "github.review.document.file.viewed.set" => {
      Ok(RoutedMethod::Review(review::Route::FileViewedSet))
    },
    "github.review.document.batch.submit" => Ok(RoutedMethod::Review(review::Route::BatchSubmit)),
    "github.review.document.batch.draft.apply" => {
      Ok(RoutedMethod::Review(review::Route::BatchDraftApply))
    },
    "github.review.document.batch.recover" => Ok(RoutedMethod::Review(review::Route::BatchRecover)),
    "github.review.document.walkthrough.prompt" => {
      Ok(RoutedMethod::Review(review::Route::WalkthroughPrompt))
    },
    "github.review.document.walkthrough.set" => {
      Ok(RoutedMethod::Review(review::Route::WalkthroughSet))
    },
    "github.review.document.walkthrough.reveal" => {
      Ok(RoutedMethod::Review(review::Route::WalkthroughReveal))
    },
    "github.review.document.save" => Ok(RoutedMethod::Review(review::Route::Save)),
    "github.review.document.reconcile" => Ok(RoutedMethod::Review(review::Route::Reconcile)),
    "github.review.document.close" => Ok(RoutedMethod::Review(review::Route::Close)),
    "github.review.document.comment" => Ok(RoutedMethod::Review(review::Route::Comment)),
    "host.initialize" => crate::error::bail!("Forge host is already initialized"),
    method => RuntimeMethod::decode(method)
      .map(RoutedMethod::Runtime)
      .map_err(crate::HostError::from),
  }
}

/// Wire request and its editor-supplied session scope.
#[derive(Deserialize)]
pub(crate) struct IncomingRequest {
  #[serde(default)]
  pub(crate) session_id: Option<String>,
  #[serde(flatten)]
  pub(crate) request: Request,
}

impl IncomingRequest {
  pub(crate) fn validate_context(&self) -> Result<()> {
    forge_protocol::contract::method_policy(&self.request.method)
      .context("unknown Forge method")?
      .validate_session(self.session_id.as_deref())
      .map_err(crate::HostError::Rejected)
  }
}

/// Classified request with any generation work already reserved.
pub(crate) enum Operation {
  Diagram {
    request_id: u64,
    render: crate::plan_flow_image::DiagramRender,
  },
  Generation {
    request_id: u64,
    work: forge_harness::harness::sessions::commit_message::AdmittedGeneration,
  },
  Request(RoutedMethod, IncomingRequest),
}

impl Operation {
  pub(crate) fn ordered_session(&self) -> Option<&str> {
    let Self::Request(RoutedMethod::Runtime(_), envelope) = self
    else {
      return None;
    };
    let policy = forge_protocol::contract::method_policy(&envelope.request.method)?;
    envelope.session_id.as_deref().filter(|_| policy.ordered)
  }
}

/// Validate the request before it enters the session queue.
pub(crate) fn admit(services: &Services, mut request: IncomingRequest) -> Result<Operation> {
  request.validate_context()?;
  let method = decode_method(&request.request.method)?;
  if matches!(method, RoutedMethod::RenderDiagram) {
    return Ok(Operation::Diagram {
      request_id: request.request.id,
      render: services.diagrams.prepare(request.request.take_params()?)?,
    });
  }
  if matches!(method, RoutedMethod::RepositoryGeneration) {
    let request_id = request.request.id;
    let work = services
      .harness
      .admit_generation(request_id, request.request.take_params()?)?;
    return Ok(Operation::Generation { request_id, work });
  }
  Ok(Operation::Request(method, request))
}

/// Dispatch one admitted request to its owning service.
pub(crate) async fn route(
  services: &Services,
  operation: Operation,
  sink: &MessageSender,
  event_sink: &MessageSender,
) -> Result<()> {
  let (method, envelope) = match operation {
    Operation::Request(method, envelope) => (method, envelope),
    Operation::Diagram { request_id, render } => {
      return send_result(sink, request_id, render.render().await?).await;
    },
    Operation::Generation { request_id, work } => {
      let result = services.harness.generate_commit_message(work).await?;
      return send_result(sink, request_id, result).await;
    },
  };
  let request = envelope.request;
  match method {
    RoutedMethod::PruneHistory => {
      request.decode_params::<crate::rpc::PruneHistory>()?;
      let root = services
        .history_data_root
        .as_ref()
        .context("Missing history data root")?
        .clone();
      let stop = services.stop_pruning.clone();
      let report = tokio::task::spawn_blocking(move || {
        forge_harness::history::prune_history_until(&root, &stop)
      })
      .await
      .context("Join history maintenance")??;
      send_result(sink, request.id, report).await?;
    },
    RoutedMethod::RenderDiagram => unreachable!("register diagram before routing"),
    RoutedMethod::CancelDiagram => {
      services.diagrams.cancel(request.decode_params()?)?;
      send_result(sink, request.id, serde_json::json!({})).await?;
    },
    RoutedMethod::CacheUsage => {
      send_result(sink, request.id, crate::services::cache::usage(services).await).await?;
    },
    RoutedMethod::Markdown(route) => {
      markdown::route(
        route,
        &services.syntax,
        &services.previews,
        &services.markdown_math,
        &services.diff,
        request,
        sink,
      )
      .await?;
    },
    RoutedMethod::Editor(route) => {
      editor::route(route, &services.text, &services.sources, request, sink).await?;
    },
    RoutedMethod::Status(route) => {
      status::route(
        route,
        &services.status,
        &services.repositories,
        &services.writer,
        &services.sources,
        event_sink,
        request,
        sink,
      )
      .await?;
    },
    RoutedMethod::Harness(route) => {
      harness::route(
        route,
        &services.harness,
        &services.sources,
        envelope.session_id,
        request,
        sink,
      )
      .await?;
    },
    RoutedMethod::Github(operation) => {
      let result = github::route(
        &services.github,
        &services.github_remote,
        &services.repositories,
        operation,
        request,
      )
      .await?;
      sink.send_response(result).await?;
    },
    RoutedMethod::RepositoryGeneration => unreachable!("admit generation before routing"),
    RoutedMethod::Issue(route) => {
      let result = issues::route(
        &services.issues,
        &services.github,
        &services.github_remote,
        route,
        request,
        sink,
      )
      .await?;
      sink.send_response(result).await?;
    },
    RoutedMethod::Git(route) => {
      git::route(route, &services.repositories, &services.writer, request, sink).await?;
    },
    RoutedMethod::Review(route) => {
      review::route(route, &services.review, &services.github_remote, request, sink).await?;
    },
    RoutedMethod::Runtime(method) => {
      services
        .harness
        .handle_request(envelope.session_id, method, request, sink)
        .await?;
    },
  }
  Ok(())
}

async fn send_result(sink: &MessageSender, request_id: u64, result: impl Serialize) -> Result<()> {
  Ok(
    sink
      .send_response(Response::success(request_id, result)?)
      .await?,
  )
}

#[cfg(test)]
mod tests {
  use super::*;

  #[test]
  fn renamed_methods_preserve_dispatch() {
    for (method, _) in forge_protocol::contract::METHODS {
      if matches!(*method, "host.initialize" | "host.shutdown" | "host.transport.consumed") {
        continue;
      }
      assert!(decode_method(method).is_ok(), "missing route for {method}");
    }
  }
}
