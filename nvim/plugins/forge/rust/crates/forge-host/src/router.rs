use {
  crate::error::{Context, Result},
  forge_harness::protocol::RuntimeMethod,
  forge_protocol::outbound::MessageSender,
};
pub(crate) mod reply;
mod status_anchor;

use crate::{rpc::IncomingRequest, services::Services};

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
  InitializeGit,
  PruneHistory,
  RenderDiagram,
  CancelDiagram,
  CacheUsage,
  Markdown(markdown::Route),
  Git(git::Route),
  Editor(editor::Route),
  Harness(harness::Route),
  SessionInitialize,
  Status(status::Route),
  Review(review::Route),
  Github(github::GithubRoute),
  RepositoryGeneration,
  Issue(issues::Route),
  Runtime(RuntimeMethod),
}

fn decode_method(method: &str) -> Result<RoutedMethod> {
  match method {
    "git.initialize" => Ok(RoutedMethod::InitializeGit),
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
    "session.initialize" => Ok(RoutedMethod::SessionInitialize),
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

/// Classified request with any generation work already reserved.
pub(crate) enum Operation {
  Diagram {
    render: crate::plan_flow_image::DiagramRender,
  },
  Generation {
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
pub(crate) fn prepare(services: &Services, mut request: IncomingRequest) -> Result<Operation> {
  request.validate_context()?;
  let method = decode_method(&request.request.method)?;
  if matches!(method, RoutedMethod::RenderDiagram) {
    return Ok(Operation::Diagram {
      render: services.diagrams.prepare(request.request.take_params()?)?,
    });
  }
  if matches!(method, RoutedMethod::RepositoryGeneration) {
    let request_id = request.request.id;
    let work = services
      .harness
      .admit_generation(request_id, request.request.take_params()?)?;
    return Ok(Operation::Generation { work });
  }
  Ok(Operation::Request(method, request))
}

/// Return the encoded result for the server to send. Session initialization and
/// runtime operations send their own replies while holding session admission.
pub(crate) async fn dispatch(
  services: &Services,
  operation: Operation,
  sink: &MessageSender,
) -> Result<Option<reply::Payload>> {
  let (method, envelope) = match operation {
    Operation::Request(method, envelope) => (method, envelope),
    Operation::Diagram { render } => return reply::encode(render.render().await?).map(Some),
    Operation::Generation { work } => {
      let result = services.harness.generate_commit_message(work).await?;
      return reply::encode(result).map(Some);
    },
  };
  let mut request = envelope.request;
  let payload = match method {
    RoutedMethod::SessionInitialize => {
      services.harness.initialize_session(request.id, request.take_params()?, sink).await?;
      return Ok(None);
    },
    RoutedMethod::Runtime(method) => {
      services.harness.handle_request(envelope.session_id, method, request, sink).await?;
      return Ok(None);
    },
    RoutedMethod::InitializeGit => {
      let params = request.decode_params::<crate::rpc::InitializeGit>()?;
      crate::error::ensure!(params.cache_path.is_absolute(), "Git configuration cache must be an absolute path");
      let cache = services.repositories.configure_location_cache(params.cache_path).await;
      reply::encode(crate::rpc::CacheStatus::from(cache))?
    },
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
      reply::encode(report)?
    },
    RoutedMethod::RenderDiagram => unreachable!("register diagram before routing"),
    RoutedMethod::CancelDiagram => {
      services.diagrams.cancel(request.decode_params()?)?;
      reply::encode(serde_json::json!({}))?
    },
    RoutedMethod::CacheUsage => {
      reply::encode(crate::services::cache::usage(services).await)?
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
      .await?
    },
    RoutedMethod::Editor(route) => {
      editor::route(route, &services.text, &services.sources, request).await?
    },
    RoutedMethod::Status(route) => {
      status::route(
        route,
        &services.status,
        &services.repositories,
        &services.writer,
        &services.sources,
        request,
        sink,
      )
      .await?
    },
    RoutedMethod::Harness(route) => {
      harness::route(
        route,
        &services.harness,
        &services.sources,
        envelope.session_id,
        request,
      )
      .await?
    },
    RoutedMethod::Github(operation) => {
      github::route(
        &services.github,
        &services.github_remote,
        &services.repositories,
        operation,
        request,
      )
      .await?
    },
    RoutedMethod::RepositoryGeneration => unreachable!("admit generation before routing"),
    RoutedMethod::Issue(route) => {
      issues::route(
        &services.issues,
        &services.github,
        &services.github_remote,
        route,
        request,
        sink,
      )
      .await?
    },
    RoutedMethod::Git(route) => {
      git::route(route, &services.repositories, &services.writer, request, sink).await?
    },
    RoutedMethod::Review(route) => {
      review::route(route, &services.review, &services.github_remote, request).await?
    },
  };
  Ok(Some(payload))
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
