use crate::error::{Context, Result};
use forge_harness::protocol::RuntimeMethod;
use forge_protocol::message::Response;
use forge_protocol::outbound::MessageSender;
use serde::{Deserialize, Serialize};
pub(crate) mod reply;
mod status_anchor;

use crate::services::Services;
use forge_protocol::message::Request;

mod editor;
mod git;
mod github;
mod harness;
mod issues;
mod markdown;
mod review;
mod status;
mod walkthrough;

/// Parameters of `github.review.document.batch.draft.apply`.
pub(crate) enum RoutedMethod {
    CacheUsage,
    Markdown(markdown::Route),
    Git(git::Route),
    Editor(editor::Route),
    Harness(harness::Route),
    Status(status::Route),
    Review(review::Route),
    /// Rendered-mode marks for an editable Markdown source.
    Github(github::GithubRoute),
    RepositoryGeneration,
    RepositoryWalkthroughDocument,
    Issue(issues::Route),
    HostShutdown,
    Runtime(RuntimeMethod),
}

fn decode_method(method: &str) -> Result<RoutedMethod> {
    match method {
        "cache.usage" => Ok(RoutedMethod::CacheUsage),
        "markdown.preview" => Ok(RoutedMethod::Markdown(markdown::Route::MarkdownPreview)),
        "markdown.source_style" => Ok(RoutedMethod::Markdown(markdown::Route::MarkdownSourceStyle)),
        "text.initialize" => Ok(RoutedMethod::Editor(editor::Route::TextInitialize)),
        "text.correct" => Ok(RoutedMethod::Editor(editor::Route::TextCorrect)),
        "editor.preferences" => Ok(RoutedMethod::Editor(editor::Route::EditorPreferences)),
        "text.harper.settings" => Ok(RoutedMethod::Editor(editor::Route::HarperSettings)),
        "github.actor.get" => Ok(RoutedMethod::Github(github::GithubRoute::ActorGet)),
        "github.notification.action" => Ok(RoutedMethod::Github(
            github::GithubRoute::NotificationAction,
        )),
        "github.notification.list" => {
            Ok(RoutedMethod::Github(github::GithubRoute::NotificationList))
        }
        "github.review.submission.context" => Ok(RoutedMethod::Github(
            github::GithubRoute::ReviewSubmissionContext,
        )),
        "github.pull_request.creation.context" => Ok(RoutedMethod::Github(
            github::GithubRoute::PullRequestCreationContext,
        )),
        "github.pull_request.creation.prepare" => Ok(RoutedMethod::Github(
            github::GithubRoute::PullRequestCreationPrepare,
        )),
        "github.review.mutate" => Ok(RoutedMethod::Github(github::GithubRoute::ReviewMutate)),
        "github.recovery.inspect" => Ok(RoutedMethod::Github(github::GithubRoute::RecoveryInspect)),
        "github.recovery.resolve" => Ok(RoutedMethod::Github(github::GithubRoute::RecoveryResolve)),
        "github.recovery.acknowledge" => Ok(RoutedMethod::Github(
            github::GithubRoute::RecoveryAcknowledge,
        )),
        "github.recovery.draft.settle" => Ok(RoutedMethod::Github(
            github::GithubRoute::RecoveryDraftSettle,
        )),
        "github.review.draft.get" => Ok(RoutedMethod::Github(github::GithubRoute::ReviewDraftGet)),
        "github.review.draft.save" => {
            Ok(RoutedMethod::Github(github::GithubRoute::ReviewDraftSave))
        }
        "session.initialize" => Ok(RoutedMethod::Harness(harness::Route::SessionInitialize)),
        "session.active.document" => Ok(RoutedMethod::Harness(harness::Route::SessionDocument)),
        "repository.revision.list" => Ok(RoutedMethod::Git(git::Route::RepositoryRevisionList)),
        "repository.write" => Ok(RoutedMethod::Git(git::Route::RepositoryWrite)),
        "repository.generation" => Ok(RoutedMethod::RepositoryGeneration),
        "background.settings" => Ok(RoutedMethod::Harness(harness::Route::BackgroundSettings)),
        "background.session.document" => Ok(RoutedMethod::Harness(
            harness::Route::BackgroundSessionDocument,
        )),
        "repository.status.document" => Ok(RoutedMethod::Status(
            status::Route::RepositoryStatusDocument,
        )),
        "repository.status.context" => {
            Ok(RoutedMethod::Status(status::Route::RepositoryStatusContext))
        }
        "repository.status.navigate" => Ok(RoutedMethod::Status(
            status::Route::RepositoryStatusNavigate,
        )),
        "repository.walkthrough.document" => Ok(RoutedMethod::RepositoryWalkthroughDocument),
        "github.issue.document" => Ok(RoutedMethod::Issue(issues::Route::Document)),
        "repository.source.document" => Ok(RoutedMethod::Editor(
            editor::Route::RepositorySourceDocument,
        )),
        "github.issue.list" => Ok(RoutedMethod::Issue(issues::Route::List)),
        "github.issue.sync" => Ok(RoutedMethod::Issue(issues::Route::Sync)),
        "github.issue.get" => Ok(RoutedMethod::Issue(issues::Route::Get)),
        "github.repository.metadata" => Ok(RoutedMethod::Github(
            github::GithubRoute::RepositoryMetadata,
        )),
        "github.pull_request" => Ok(RoutedMethod::Github(github::GithubRoute::PullRequest)),
        "github.comment" => Ok(RoutedMethod::Github(github::GithubRoute::Comment)),
        "github.review.document.open" => Ok(RoutedMethod::Review(review::Route::Open)),
        "github.review.document.render" => Ok(RoutedMethod::Review(review::Route::Render)),
        "github.review.document.section.get" => Ok(RoutedMethod::Review(review::Route::SectionGet)),
        "github.review.document.load" => Ok(RoutedMethod::Review(review::Route::Load)),
        "github.review.document.header.load" => Ok(RoutedMethod::Review(review::Route::HeaderLoad)),
        "github.review.document.file.get" => Ok(RoutedMethod::Review(review::Route::FileGet)),
        "github.review.document.file.page.get" => {
            Ok(RoutedMethod::Review(review::Route::FilePageGet))
        }
        "github.review.document.thread.get" => Ok(RoutedMethod::Review(review::Route::ThreadGet)),
        "github.review.document.view.set" => Ok(RoutedMethod::Review(review::Route::ViewSet)),
        "github.review.document.input.apply" => Ok(RoutedMethod::Review(review::Route::InputApply)),
        "github.review.document.transition" => Ok(RoutedMethod::Review(review::Route::Transition)),
        "github.review.document.lifecycle.reconcile" => {
            Ok(RoutedMethod::Review(review::Route::LifecycleReconcile))
        }
        "github.review.document.lifecycle.resolve" => {
            Ok(RoutedMethod::Review(review::Route::LifecycleResolve))
        }
        "github.review.document.batch.begin" => Ok(RoutedMethod::Review(review::Route::BatchBegin)),
        "github.review.document.file.viewed.set" => {
            Ok(RoutedMethod::Review(review::Route::FileViewedSet))
        }
        "github.review.document.batch.submit" => {
            Ok(RoutedMethod::Review(review::Route::BatchSubmit))
        }
        "github.review.document.batch.draft.apply" => {
            Ok(RoutedMethod::Review(review::Route::BatchDraftApply))
        }
        "github.review.document.batch.recover" => {
            Ok(RoutedMethod::Review(review::Route::BatchRecover))
        }
        "github.review.document.walkthrough.prompt" => {
            Ok(RoutedMethod::Review(review::Route::WalkthroughPrompt))
        }
        "github.review.document.walkthrough.set" => {
            Ok(RoutedMethod::Review(review::Route::WalkthroughSet))
        }
        "github.review.document.walkthrough.reveal" => {
            Ok(RoutedMethod::Review(review::Route::WalkthroughReveal))
        }
        "github.review.document.save" => Ok(RoutedMethod::Review(review::Route::Save)),
        "github.review.document.reconcile" => Ok(RoutedMethod::Review(review::Route::Reconcile)),
        "github.review.document.close" => Ok(RoutedMethod::Review(review::Route::Close)),
        "github.review.document.comment" => Ok(RoutedMethod::Review(review::Route::Comment)),
        "host.shutdown" => Ok(RoutedMethod::HostShutdown),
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
    Generation {
        request_id: u64,
        work: forge_harness::harness::sessions::commit_message::AdmittedGeneration,
    },
    Request(RoutedMethod, IncomingRequest),
}

impl Operation {
    pub(crate) fn ordered_session(&self) -> Option<&str> {
        let Self::Request(RoutedMethod::Runtime(method), envelope) = self else {
            return None;
        };
        method
            .requires_ordered_admission(&envelope.request.method)
            .then_some(envelope.session_id.as_deref())
            .flatten()
    }
}

impl Services {
    pub(crate) fn admit(&self, mut request: IncomingRequest) -> Result<Operation> {
        request.validate_context()?;
        let method = decode_method(&request.request.method)?;
        if matches!(method, RoutedMethod::RepositoryGeneration) {
            let request_id = request.request.id;
            let work = self
                .harness
                .sessions
                .admit_generation(request_id, request.request.take_params()?)?;
            return Ok(Operation::Generation { request_id, work });
        }
        Ok(Operation::Request(method, request))
    }

    pub(crate) async fn route(
        &self,
        operation: Operation,
        sink: &MessageSender,
        event_sink: &MessageSender,
    ) -> Result<()> {
        let (method, envelope) = match operation {
            Operation::Request(method, envelope) => (method, envelope),
            Operation::Generation { request_id, work } => {
                let result = self.harness.sessions.dispatch_generation(work).await?;
                return send_completed_result(sink, request_id, result).await;
            }
        };
        let request = envelope.request;
        match method {
            RoutedMethod::CacheUsage => {
                send_completed_result(sink, request.id, self.cache_usage().await).await?;
            }
            RoutedMethod::Markdown(route) => {
                markdown::route(
                    route,
                    &self.syntax,
                    &self.previews,
                    &self.markdown_math,
                    &self.diff,
                    request,
                    sink,
                )
                .await?;
            }
            RoutedMethod::Editor(route) => {
                editor::route(route, &self.text, &self.sources, request, sink).await?;
            }
            RoutedMethod::Status(route) => {
                status::route(
                    route,
                    &self.status,
                    &self.repositories,
                    &self.writer,
                    &self.sources,
                    event_sink,
                    request,
                    sink,
                )
                .await?;
            }
            RoutedMethod::Harness(route) => {
                harness::route(
                    route,
                    &self.harness,
                    &self.sources,
                    envelope.session_id,
                    request,
                    sink,
                )
                .await?;
            }
            RoutedMethod::Github(operation) => {
                let result = github::route(
                    &self.github,
                    &self.github_remote,
                    &self.repositories,
                    operation,
                    request,
                )
                .await?;
                sink.send_response(result).await?;
            }
            RoutedMethod::RepositoryGeneration => unreachable!("admit generation before routing"),
            RoutedMethod::Issue(route) => {
                let result = issues::route(
                    &self.issues,
                    &self.github,
                    &self.github_remote,
                    route,
                    request,
                    sink,
                )
                .await?;
                sink.send_response(result).await?;
            }
            RoutedMethod::RepositoryWalkthroughDocument => {
                let result = walkthrough::route(
                    &self.walkthrough,
                    &self.sources,
                    &self.diff,
                    &self.syntax,
                    request,
                )
                .await?;
                sink.send_response(result).await?;
            }
            RoutedMethod::Git(route) => {
                git::route(
                    route,
                    &self.repositories,
                    &self.writer,
                    &self.reservations,
                    request,
                    sink,
                )
                .await?;
            }
            RoutedMethod::Review(route) => {
                review::route(route, &self.review, &self.github_remote, request, sink).await?;
            }
            RoutedMethod::HostShutdown => {
                crate::error::bail!("shutdown must route through the Forge connection host")
            }
            RoutedMethod::Runtime(method) => {
                self.harness
                    .dispatch(envelope.session_id, method, request, sink)
                    .await?;
            }
        }
        Ok(())
    }
}

async fn send_completed_result(
    sink: &MessageSender,
    request_id: u64,
    result: impl Serialize,
) -> Result<()> {
    Ok(sink
        .send_response(Response::success(request_id, result)?)
        .await?)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn renamed_methods_preserve_dispatch() {
        for (method, _) in forge_protocol::contract::METHODS {
            if matches!(*method, "host.initialize" | "host.transport.consumed") {
                continue;
            }
            assert!(decode_method(method).is_ok(), "missing route for {method}");
        }
    }
}
