use std::{path::PathBuf, sync::Arc};

use crate::error::{Context, Result, ensure};
use crate::rpc::{HostInitialize, InitializeSession, RevisionPage, RevisionRequest};
use crate::runtime::repository_write::receipt;
use base64::{Engine, engine::general_purpose::STANDARD};
use forge_buffer::edit::RegionEdit;
use forge_buffer::identity::{DocumentId, RegionId};
use forge_git::{completion::RevisionCandidates, repository::RepositoryState, worktree};
use forge_github::{
    comment::{CommentOperation, CommentTarget},
    issue_store::IssueStore,
    metadata::MetadataRequest,
    pull_request::PullRequestRequest,
    remote::IssueDetailRequest,
    service::IssueOperation,
    sync::{SyncProgress, SyncRequest},
};
use forge_github_review::review::ReviewCommentCommand;
use forge_harness::protocol::RuntimeMethod;
use forge_protocol::contract::{DocumentEventName, RequestEventName, SessionEventName};
use forge_protocol::message::{DocumentEvent, Message, RequestEvent, Response, SessionEvent};
use forge_protocol::outbound::MessageSender;
use serde::{Deserialize, Serialize};
mod reply;
mod status_anchor;

use crate::{host::RoutedRequestEnvelope, runtime::ForgeRuntime};

mod github_routes;
mod issue_routes;
mod walkthrough_routes;

const PAGE_BYTES: usize = 128 * 1024;

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct IssueRequest {
    database: PathBuf,
    repo: String,
    request: IssueOperation,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct IssueSyncRequest {
    database: PathBuf,
    request: SyncRequest,
    #[serde(default)]
    progress: bool,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct IssueDetailParams {
    database: PathBuf,
    request: IssueDetailRequest,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct MetadataParams {
    cache_directory: PathBuf,
    request: MetadataRequest,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct PullRequestParams {
    request: PullRequestRequest,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct CommentParams {
    target: CommentTarget,
    request: CommentOperation,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewOpenParams {
    initial: Option<forge_github_review::service::PullRequestSnapshot>,
    directory: PathBuf,
    target: Option<forge_github::pull_request::PullRequestTarget>,
    repository: Option<forge_github::model::GithubRepositoryId>,
    number: Option<u64>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewDocumentParams {
    document: DocumentId,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewSaveParams {
    document: DocumentId,
    region: Option<RegionId>,
    #[serde(default)]
    capture: Vec<RegionEdit>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewRenderParams {
    document: DocumentId,
    width: forge_buffer::width::WidthProfile,
    #[serde(default)]
    overview: bool,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewSectionParams {
    document: DocumentId,
    directory: PathBuf,
    section: forge_github_review::service::ReviewSectionKind,
    cursor: Option<String>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewLoadParams {
    document: DocumentId,
    directory: PathBuf,
    initial: Option<forge_github_review::service::PullRequestSnapshot>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewFileParams {
    document: DocumentId,
    directory: PathBuf,
    path: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewFilePageParams {
    document: DocumentId,
    path: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewThreadParams {
    document: DocumentId,
    directory: PathBuf,
    thread_node_id: String,
    cursor: Option<String>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewViewParams {
    document: DocumentId,
    view: forge_buffer::identity::ViewId,
    width: forge_buffer::width::WidthProfile,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewInputParams {
    input: forge_buffer::input::DocumentInput,
    directory: PathBuf,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewTransitionParams {
    document: DocumentId,
    desired: forge_github::pull_request::DesiredPullRequestState,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewLifecycleResolveParams {
    document: DocumentId,
    operation_id: String,
    resolution: forge_github::review_mutation::RecoveryResolution,
}

#[derive(Deserialize)]
struct ReviewSetViewedParams {
    document: DocumentId,
    #[serde(flatten)]
    selection: forge_github_review::service::ReviewSelection,
    viewed: bool,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewWalkthroughPromptParams {
    document: DocumentId,
    directory: PathBuf,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewWalkthroughSetParams {
    document: DocumentId,
    directory: PathBuf,
    head: String,
    text: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewWalkthroughRevealParams {
    document: DocumentId,
    directory: PathBuf,
    step: usize,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewBatchSubmitParams {
    document: DocumentId,
    verdict: forge_github_review::review::ReviewVerdict,
    /// Draft revision the editor last observed.
    revision: forge_github_review::review::ReviewDraftRevision,
    /// Latest summary text from the editor, saved or not.
    summary: String,
}

/// Parameters of `github.review.document.batch.draft.apply`.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewDraftApplyParams {
    document: DocumentId,
    /// Draft revision the editor last observed.
    revision: forge_github_review::review::ReviewDraftRevision,
    /// One summary save, comment upsert, or comment deletion.
    draft: forge_github_review::review::ReviewDraftOperation,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewBatchRecoverParams {
    document: DocumentId,
    operation_id: String,
    resolution: forge_github::review_mutation::RecoveryResolution,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct StatusNavigationParams {
    input: forge_git_status::StatusInput,
    forward: bool,
}

#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
enum SessionSourceRequest {
    OpenDiff {
        document: DocumentId,
        input: forge_buffer::input::DocumentInput,
    },
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewCommentParams {
    document: DocumentId,
    command: ReviewCommentCommand,
    #[serde(default)]
    capture: Vec<RegionEdit>,
}

#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
enum StatusRequest {
    RestoreBranchIndex {
        input: forge_git_status::StatusInput,
        selection: Option<forge_git_status::StatusSelection>,
    },
    Review {
        input: forge_git_status::StatusInput,
        selection: Option<forge_git_status::StatusSelection>,
    },
    CaptureDiscussion {
        source: status_anchor::Source,
    },
    MapDiscussion {
        source: status_anchor::Source,
        blob: String,
        ranges: Vec<[u64; 2]>,
    },
    Commit {
        document: DocumentId,
        message: String,
    },
    LineCounts {
        document: DocumentId,
        files: Vec<forge_git_status::protocol::CountTarget>,
    },
    FilterFiles {
        document: DocumentId,
        revision: forge_buffer::identity::DocumentRevision,
        files: Vec<forge_git_status::protocol::CountTarget>,
        filters: forge_diff_view::source_filter::SourceFilters,
    },
    Local {
        document: DocumentId,
        filename: PathBuf,
        #[serde(default)]
        diff_view: forge_diff_view::view::DiffViewOptions,
    },
    Comparison {
        document: DocumentId,
        workspace: PathBuf,
        reference: String,
        worktree: bool,
        path: Option<String>,
        diff_view: Option<forge_diff_view::view::DiffViewOptions>,
    },
    BodySnapshot {
        document: DocumentId,
        file: u64,
        generation: u64,
    },
    Open {
        document: DocumentId,
        workspace: PathBuf,
        #[serde(default)]
        diff_view: forge_diff_view::view::DiffViewOptions,
    },
    Snapshot {
        document: DocumentId,
    },
    Refresh {
        document: DocumentId,
    },
    StashList {
        document: DocumentId,
    },
    StashOpen {
        parent: DocumentId,
        document: DocumentId,
        target: forge_git::stash::StashTarget,
        side: forge_git::stash::StashSide,
        diff_view: forge_diff_view::view::DiffViewOptions,
    },
    StashWrite {
        document: DocumentId,
        action: forge_git_status::stash::StashAction,
    },
    Demand {
        input: forge_git_status::StatusInput,
    },
    DiffView {
        input: forge_git_status::StatusInput,
        #[serde(default)]
        related: Vec<DocumentId>,
    },
    SourceSection {
        input: forge_git_status::StatusInput,
    },
    ExpandGap {
        input: forge_git_status::StatusInput,
        gap: forge_buffer::block::GapExpansion,
    },
    OpenTarget {
        input: forge_git_status::StatusInput,
    },
    RevealLine {
        input: forge_git_status::StatusInput,
        filename: PathBuf,
        line: usize,
    },
    Input {
        input: forge_git_status::StatusInput,
        selection: Option<forge_git_status::StatusSelection>,
        #[serde(default)]
        accepted_via_event: bool,
    },
    CloseView {
        document: DocumentId,
        view: forge_buffer::identity::ViewId,
    },
    Close {
        document: DocumentId,
    },
}

#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
enum SourceRequest {
    BeforeAfter {
        document: DocumentId,
        directory: PathBuf,
        #[serde(default)]
        hide_rename_references: bool,
    },
    Open {
        document: DocumentId,
        workspace: PathBuf,
        revision: String,
        path: String,
    },
    Demand {
        input: forge_buffer::input::DocumentInput,
    },
    Snapshot {
        document: DocumentId,
    },
    CloseView {
        document: DocumentId,
        view: forge_buffer::identity::ViewId,
    },
    Close {
        document: DocumentId,
    },
}

#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
enum StatusContextRequest {
    WorktreeList {
        workspace: PathBuf,
    },
    WorktreeBranches {
        workspace: PathBuf,
    },
    WorktreeCreate(worktree::Create),
    WorktreeRemove(worktree::Remove),
    BranchDelete(worktree::DeleteBranch),
    WorktreeCopy(worktree::CopyPaths),
    WorktreeVerify {
        workspace: PathBuf,
        root: PathBuf,
        source: PathBuf,
        checkout: worktree::Checkout,
    },
    Action {
        input: forge_git_status::StatusInput,
    },
    Issues {
        input: forge_git_status::StatusInput,
        text: String,
    },
    CommitMessage {
        document: DocumentId,
        workspace: PathBuf,
        oid: String,
    },
    AboutMessage {
        document: DocumentId,
        text: String,
    },
}

pub(crate) enum RoutedMethod {
    CacheUsage,
    MarkdownPreview,
    /// Rendered-mode marks for an editable Markdown source.
    MarkdownSourceStyle,
    TextInitialize,
    TextCorrect,
    EditorPreferences,
    HarperSettings,
    Github(github_routes::GithubRoute),
    SessionInitialize,
    SessionDocument,
    RepositoryRevisionList,
    RepositoryWrite,
    RepositoryGeneration,
    BackgroundSettings,
    BackgroundSessionDocument,
    RepositoryStatusDocument,
    RepositoryStatusContext,
    RepositoryStatusNavigate,
    RepositoryWalkthroughDocument,
    RepositorySourceDocument,
    GithubIssueList,
    GithubIssueSync,
    GithubIssueGet,
    GithubRepositoryMetadata,
    GithubPullRequest,
    GithubComment,
    GithubReviewDocumentOpen,
    GithubReviewDocumentRender,
    GithubReviewDocumentSectionGet,
    GithubReviewDocumentLoad,
    GithubReviewDocumentHeaderLoad,
    GithubReviewDocumentFileGet,
    GithubReviewDocumentFilePageGet,
    GithubReviewDocumentThreadGet,
    GithubReviewDocumentViewSet,
    GithubReviewDocumentInputApply,
    GithubReviewDocumentTransition,
    GithubReviewDocumentLifecycleReconcile,
    GithubReviewDocumentLifecycleResolve,
    GithubReviewDocumentBatchBegin,
    GithubReviewDocumentFileViewedSet,
    GithubReviewDocumentBatchSubmit,
    GithubReviewDocumentBatchDraftApply,
    GithubReviewDocumentBatchRecover,
    GithubReviewDocumentWalkthroughPrompt,
    GithubReviewDocumentWalkthroughSet,
    GithubReviewDocumentWalkthroughReveal,
    GithubIssueDocument,
    GithubReviewDocumentSave,
    GithubReviewDocumentReconcile,
    GithubReviewDocumentClose,
    GithubReviewDocumentComment,
    HostShutdown,
    Runtime,
}

fn decode_method(method: &str) -> Result<RoutedMethod> {
    match method {
        "cache.usage" => Ok(RoutedMethod::CacheUsage),
        "markdown.preview" => Ok(RoutedMethod::MarkdownPreview),
        "markdown.source_style" => Ok(RoutedMethod::MarkdownSourceStyle),
        "text.initialize" => Ok(RoutedMethod::TextInitialize),
        "text.correct" => Ok(RoutedMethod::TextCorrect),
        "editor.preferences" => Ok(RoutedMethod::EditorPreferences),
        "text.harper.settings" => Ok(RoutedMethod::HarperSettings),
        "github.actor.get" => Ok(RoutedMethod::Github(github_routes::GithubRoute::ActorGet)),
        "github.notification.action" => Ok(RoutedMethod::Github(
            github_routes::GithubRoute::NotificationAction,
        )),
        "github.notification.list" => Ok(RoutedMethod::Github(
            github_routes::GithubRoute::NotificationList,
        )),
        "github.review.submission.context" => Ok(RoutedMethod::Github(
            github_routes::GithubRoute::ReviewSubmissionContext,
        )),
        "github.pull_request.creation.context" => Ok(RoutedMethod::Github(
            github_routes::GithubRoute::PullRequestCreationContext,
        )),
        "github.pull_request.creation.prepare" => Ok(RoutedMethod::Github(
            github_routes::GithubRoute::PullRequestCreationPrepare,
        )),
        "github.review.mutate" => Ok(RoutedMethod::Github(
            github_routes::GithubRoute::ReviewMutate,
        )),
        "github.recovery.inspect" => Ok(RoutedMethod::Github(
            github_routes::GithubRoute::RecoveryInspect,
        )),
        "github.recovery.resolve" => Ok(RoutedMethod::Github(
            github_routes::GithubRoute::RecoveryResolve,
        )),
        "github.recovery.acknowledge" => Ok(RoutedMethod::Github(
            github_routes::GithubRoute::RecoveryAcknowledge,
        )),
        "github.recovery.draft.settle" => Ok(RoutedMethod::Github(
            github_routes::GithubRoute::RecoveryDraftSettle,
        )),
        "github.review.draft.get" => Ok(RoutedMethod::Github(
            github_routes::GithubRoute::ReviewDraftGet,
        )),
        "github.review.draft.save" => Ok(RoutedMethod::Github(
            github_routes::GithubRoute::ReviewDraftSave,
        )),
        "session.initialize" => Ok(RoutedMethod::SessionInitialize),
        "session.active.document" => Ok(RoutedMethod::SessionDocument),
        "repository.revision.list" => Ok(RoutedMethod::RepositoryRevisionList),
        "repository.write" => Ok(RoutedMethod::RepositoryWrite),
        "repository.generation" => Ok(RoutedMethod::RepositoryGeneration),
        "background.settings" => Ok(RoutedMethod::BackgroundSettings),
        "background.session.document" => Ok(RoutedMethod::BackgroundSessionDocument),
        "repository.status.document" => Ok(RoutedMethod::RepositoryStatusDocument),
        "repository.status.context" => Ok(RoutedMethod::RepositoryStatusContext),
        "repository.status.navigate" => Ok(RoutedMethod::RepositoryStatusNavigate),
        "repository.walkthrough.document" => Ok(RoutedMethod::RepositoryWalkthroughDocument),
        "github.issue.document" => Ok(RoutedMethod::GithubIssueDocument),
        "repository.source.document" => Ok(RoutedMethod::RepositorySourceDocument),
        "github.issue.list" => Ok(RoutedMethod::GithubIssueList),
        "github.issue.sync" => Ok(RoutedMethod::GithubIssueSync),
        "github.issue.get" => Ok(RoutedMethod::GithubIssueGet),
        "github.repository.metadata" => Ok(RoutedMethod::GithubRepositoryMetadata),
        "github.pull_request" => Ok(RoutedMethod::GithubPullRequest),
        "github.comment" => Ok(RoutedMethod::GithubComment),
        "github.review.document.open" => Ok(RoutedMethod::GithubReviewDocumentOpen),
        "github.review.document.render" => Ok(RoutedMethod::GithubReviewDocumentRender),
        "github.review.document.section.get" => Ok(RoutedMethod::GithubReviewDocumentSectionGet),
        "github.review.document.load" => Ok(RoutedMethod::GithubReviewDocumentLoad),
        "github.review.document.header.load" => Ok(RoutedMethod::GithubReviewDocumentHeaderLoad),
        "github.review.document.file.get" => Ok(RoutedMethod::GithubReviewDocumentFileGet),
        "github.review.document.file.page.get" => Ok(RoutedMethod::GithubReviewDocumentFilePageGet),
        "github.review.document.thread.get" => Ok(RoutedMethod::GithubReviewDocumentThreadGet),
        "github.review.document.view.set" => Ok(RoutedMethod::GithubReviewDocumentViewSet),
        "github.review.document.input.apply" => Ok(RoutedMethod::GithubReviewDocumentInputApply),
        "github.review.document.transition" => Ok(RoutedMethod::GithubReviewDocumentTransition),
        "github.review.document.lifecycle.reconcile" => {
            Ok(RoutedMethod::GithubReviewDocumentLifecycleReconcile)
        }
        "github.review.document.lifecycle.resolve" => {
            Ok(RoutedMethod::GithubReviewDocumentLifecycleResolve)
        }
        "github.review.document.batch.begin" => Ok(RoutedMethod::GithubReviewDocumentBatchBegin),
        "github.review.document.file.viewed.set" => {
            Ok(RoutedMethod::GithubReviewDocumentFileViewedSet)
        }
        "github.review.document.batch.submit" => Ok(RoutedMethod::GithubReviewDocumentBatchSubmit),
        "github.review.document.batch.draft.apply" => {
            Ok(RoutedMethod::GithubReviewDocumentBatchDraftApply)
        }
        "github.review.document.batch.recover" => {
            Ok(RoutedMethod::GithubReviewDocumentBatchRecover)
        }
        "github.review.document.walkthrough.prompt" => {
            Ok(RoutedMethod::GithubReviewDocumentWalkthroughPrompt)
        }
        "github.review.document.walkthrough.set" => {
            Ok(RoutedMethod::GithubReviewDocumentWalkthroughSet)
        }
        "github.review.document.walkthrough.reveal" => {
            Ok(RoutedMethod::GithubReviewDocumentWalkthroughReveal)
        }
        "github.review.document.save" => Ok(RoutedMethod::GithubReviewDocumentSave),
        "github.review.document.reconcile" => Ok(RoutedMethod::GithubReviewDocumentReconcile),
        "github.review.document.close" => Ok(RoutedMethod::GithubReviewDocumentClose),
        "github.review.document.comment" => Ok(RoutedMethod::GithubReviewDocumentComment),
        "host.shutdown" => Ok(RoutedMethod::HostShutdown),
        "host.initialize" => crate::error::bail!("Forge host is already initialized"),
        method => RuntimeMethod::decode(method)
            .map(|_| RoutedMethod::Runtime)
            .map_err(crate::HostError::from),
    }
}

enum StatusSubscription {
    Idle {
        delivery_timing: bool,
    },
    Active {
        stop: tokio::sync::oneshot::Sender<()>,
        task: tokio::task::JoinHandle<Result<()>>,
    },
    Closed,
}

/// Routes repository requests without creating a provider or durable Harness session.
pub(crate) struct HostRouter {
    host: Arc<ForgeRuntime>,
    status_events: std::sync::Mutex<StatusSubscription>,
}

impl HostRouter {
    pub(crate) fn new(host: Arc<ForgeRuntime>) -> Self {
        Self {
            host,
            status_events: std::sync::Mutex::new(StatusSubscription::Idle {
                delivery_timing: false,
            }),
        }
    }

    pub(crate) async fn prepare(
        &self,
        envelope: &mut RoutedRequestEnvelope,
    ) -> Result<RoutedMethod> {
        envelope.validate_context()?;
        let mut method = decode_method(&envelope.request.method)?;
        if matches!(method, RoutedMethod::Runtime) {
            envelope.harness_question = self
                .host
                .harness
                .normalize_request(envelope.session_id.as_deref(), &mut envelope.request)
                .await?;
            method = decode_method(&envelope.request.method)?;
        }
        if matches!(method, RoutedMethod::Runtime) {
            envelope.harness_owner = self
                .host
                .harness
                .prepare_owner(envelope.session_id.as_deref(), &envelope.request)
                .await?;
        }
        Ok(method)
    }

    async fn watch_status(
        &self,
        document: &forge_buffer::identity::DocumentId,
        sink: &MessageSender,
    ) -> Result<()> {
        let target = document.clone();
        let delivery = sink.clone();
        self.host
            .status
            .watch_worktree(document, move |failure| {
                let sink = delivery.clone();
                let document = target.0.clone();
                async move {
                    let Ok(event) = DocumentEvent::new(
                        document,
                        DocumentEventName::StatusChanged,
                        reply::Resync {
                            diagnostic: failure.into_iter().collect(),
                        },
                    ) else {
                        return false;
                    };
                    sink.send_wait(Message::DocumentEvent(event)).await.is_ok()
                }
            })
            .await?;
        Ok(())
    }

    pub(crate) async fn route(
        &self,
        envelope: RoutedRequestEnvelope,
        method: RoutedMethod,
        sink: &MessageSender,
    ) -> Result<()> {
        {
            let mut subscription =
                self.status_events
                    .lock()
                    .map_err(|_| crate::HostError::LockPoisoned {
                        owner: "Forge status subscription",
                    })?;
            match &*subscription {
                StatusSubscription::Idle { delivery_timing } => {
                    let updates = self.host.status.subscribe_updates();
                    let (stop, stopped) = tokio::sync::oneshot::channel();
                    let sink = sink.clone();
                    let task = tokio::spawn(forward_status_updates(
                        sink,
                        updates,
                        stopped,
                        *delivery_timing,
                    ));
                    *subscription = StatusSubscription::Active { stop, task };
                }
                StatusSubscription::Active { .. } => {}
                StatusSubscription::Closed => {
                    crate::error::bail!("Forge status subscription is closed")
                }
            }
        }
        let harness_owner = envelope.harness_owner;
        let harness_question = envelope.harness_question;
        let mut request = envelope.request;
        match method {
            RoutedMethod::CacheUsage => {
                send_completed_result(sink, request.id, self.host.cache_usage().await).await?;
            }
            RoutedMethod::MarkdownPreview => {
                use crate::runtime::markdown_preview::{self, Operation};
                match request.take_params()? {
                    Operation::Render(params) => {
                        let result =
                            markdown_preview::render(&self.host, sink, request.id, params).await?;
                        send_completed_result(sink, request.id, result).await?;
                    }
                    Operation::Release(params) => {
                        self.host.previews.release(params);
                        send_completed_result(sink, request.id, ()).await?;
                    }
                }
            }
            RoutedMethod::MarkdownSourceStyle => {
                let params = request.take_params()?;
                let result =
                    crate::runtime::markdown_source_style::style(&self.host, params).await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::TextInitialize => {
                let params: forge_spelling::contract::InitializeRequest = request.take_params()?;
                let result = self.host.text.initialize(params).await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::EditorPreferences => {
                #[derive(serde::Deserialize)]
                struct Request { paths: Vec<std::path::PathBuf> }
                let params: Request = request.take_params()?;
                let result = tokio::task::spawn_blocking(move ||
                    forge_harness::settings::PortableSettings::editor_preferences(params.paths)
                ).await??;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::HarperSettings => {
                let params: forge_harness::harper_settings::Request = request.take_params()?;
                let result = tokio::task::spawn_blocking(move || params.apply()).await??;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::TextCorrect => {
                let params: forge_spelling::contract::CorrectRequest = request.take_params()?;
                let result = self.host.text.correct(params).await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::RepositoryStatusNavigate => {
                let params: StatusNavigationParams = request.take_params()?;
                let result = self
                    .host
                    .status
                    .navigate(params.input, params.forward)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::SessionDocument => {
                #[derive(Deserialize)]
                struct Operation<'a> {
                    operation: &'a str,
                }
                if request
                    .decode_params::<Operation>()
                    .is_ok_and(|value| value.operation == "open_diff")
                {
                    let SessionSourceRequest::OpenDiff { document, input } =
                        request.take_params()?;
                    let text = self
                        .host
                        .harness
                        .saved_diff(envelope.session_id, input)
                        .await?;
                    let result = self
                        .host
                        .sources
                        .open_saved_diff(document, "Saved diff".into(), text)
                        .await?;
                    send_completed_result(sink, request.id, result).await?;
                    return Ok(());
                }
                let params = request.take_params()?;
                let result = self
                    .host
                    .harness
                    .document(envelope.session_id, params, sink)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::RepositoryStatusContext => {
                let params: StatusContextRequest = request.take_params()?;
                let response = match params {
                    StatusContextRequest::WorktreeBranches { workspace } => Response::success(
                        request.id,
                        worktree::branches(&self.host.repositories, workspace).await?,
                    )?,
                    StatusContextRequest::WorktreeList { workspace } => Response::success(
                        request.id,
                        worktree::list(&self.host.repositories, workspace).await?,
                    )?,
                    StatusContextRequest::WorktreeCreate(create) => Response::success(
                        request.id,
                        create
                            .run(&self.host.repositories, &self.host.writes.writer)
                            .await?,
                    )?,
                    StatusContextRequest::BranchDelete(delete) => Response::success(
                        request.id,
                        delete
                            .run(&self.host.repositories, &self.host.writes.writer)
                            .await?,
                    )?,
                    StatusContextRequest::WorktreeRemove(remove) => Response::success(
                        request.id,
                        remove
                            .run(&self.host.repositories, &self.host.writes.writer)
                            .await?,
                    )?,
                    StatusContextRequest::WorktreeCopy(copy) => Response::success(
                        request.id,
                        copy.run(&self.host.repositories, &self.host.writes.writer)
                            .await?,
                    )?,
                    StatusContextRequest::WorktreeVerify {
                        workspace,
                        root,
                        source,
                        checkout,
                    } => Response::success(
                        request.id,
                        worktree::verify(
                            &self.host.repositories,
                            workspace,
                            root,
                            source,
                            checkout,
                        )
                        .await?,
                    )?,
                    StatusContextRequest::Action { input } => Response::success(
                        request.id,
                        self.host.status.context_action(input).await?,
                    )?,
                    StatusContextRequest::Issues { input, text } => {
                        let ticket = self.host.status.context_issues(input, &text).await?;
                        let outcome = ticket.finish().await?;
                        Response::success(request.id, receipt(&outcome))?
                    }
                    StatusContextRequest::CommitMessage {
                        document,
                        workspace,
                        oid,
                    } => {
                        let title = format!("Commit {oid}");
                        let mut text = self
                            .host
                            .status
                            .context_commit_message(workspace, oid)
                            .await?;
                        text.push_str("\n\n");
                        Response::success(
                            request.id,
                            self.host
                                .sources
                                .open_text(document, title, text.into_bytes())?,
                        )?
                    }
                    StatusContextRequest::AboutMessage { document, text } => Response::success(
                        request.id,
                        self.host
                            .sources
                            .open_text(document, "About".into(), text.into_bytes())?,
                    )?,
                };
                sink.send_response(response).await?;
            }
            RoutedMethod::RepositorySourceDocument => {
                let params: SourceRequest = request.take_params()?;
                let response = match params {
                    SourceRequest::BeforeAfter {
                        document,
                        directory,
                        hide_rename_references,
                    } => Response::success(
                        request.id,
                        self.host
                            .sources
                            .open_before_after(document, directory, hide_rename_references)
                            .await?,
                    )?,
                    SourceRequest::Open {
                        document,
                        workspace,
                        revision,
                        path,
                    } => {
                        let path = STANDARD
                            .decode(path)
                            .context("source path is not valid base64")?;
                        Response::success(
                            request.id,
                            self.host
                                .sources
                                .open(document, workspace, revision, path)
                                .await?,
                        )?
                    }
                    SourceRequest::Demand { input } => {
                        Response::success(request.id, self.host.sources.demand(input).await?)?
                    }
                    SourceRequest::Snapshot { document } => Response::success(
                        request.id,
                        self.host.sources.snapshot_state(&document).await?,
                    )?,
                    SourceRequest::CloseView { document, view } => {
                        self.host.sources.close_view(&document, &view).await?;
                        Response::success(request.id, reply::Closed { closed: true })?
                    }
                    SourceRequest::Close { document } => Response::success(
                        request.id,
                        reply::Closed {
                            closed: self.host.sources.close_collected(&document).await,
                        },
                    )?,
                };
                sink.send_response(response).await?;
            }
            RoutedMethod::Github(operation) => {
                let result = github_routes::route(&self.host, operation, request).await?;
                sink.send_response(result).await?;
            }
            RoutedMethod::RepositoryGeneration => {
                let result = self
                    .host
                    .generation
                    .dispatch(
                        envelope
                            .generation
                            .context("missing generation admission")?,
                        &self.host.harness,
                    )
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::BackgroundSessionDocument => {
                let result = self
                    .host
                    .harness
                    .sessions
                    .background
                    .timeline(request.take_params()?)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::BackgroundSettings => {
                let result =
                    crate::runtime::commit_message::settings(request.take_params()?).await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubIssueDocument => {
                let result = issue_routes::route(&self.host, request).await?;
                sink.send_response(result).await?;
            }
            RoutedMethod::RepositoryWalkthroughDocument => {
                let result = walkthrough_routes::route(&self.host, request).await?;
                sink.send_response(result).await?;
            }
            RoutedMethod::RepositoryStatusDocument => {
                let params = request.take_params()?;
                let response = match params {
                    StatusRequest::Commit { document, message } => {
                        let outcome = self.host.status.commit_message(&document, message).await?;
                        let refresh = match self.host.status.refresh(&document).await {
                            Ok(patch) => reply::Refresh::Patch {
                                patch: patch.map(Box::new),
                            },
                            Err(error) => reply::Refresh::Failure {
                                refresh_error: format!("{error:#}"),
                            },
                        };
                        Response::success(
                            request.id,
                            reply::StatusWrite {
                                receipt: receipt(&outcome),
                                refresh: Some(refresh),
                            },
                        )?
                    }
                    StatusRequest::Local {
                        document,
                        filename,
                        diff_view,
                    } => {
                        ensure!(
                            filename.is_absolute(),
                            "local diff requires an absolute file path"
                        );
                        Response::success(
                            request.id,
                            self.host
                                .status
                                .open_local_with_view(document, filename, diff_view)
                                .await?,
                        )?
                    }
                    StatusRequest::Comparison {
                        document,
                        workspace,
                        reference,
                        worktree,
                        path,
                        diff_view,
                    } => {
                        let path = path
                            .map(|path| {
                                forge_git::identity::RepositoryPath::new(
                                    STANDARD.decode(path).map_err(|error| {
                                        forge_git::GitError::external(
                                            "comparison path is not valid base64",
                                            error,
                                        )
                                    })?,
                                )
                            })
                            .transpose()?;
                        let snapshot = self
                            .host
                            .status
                            .open_comparison(
                                document,
                                workspace,
                                forge_git::revision::comparison::ComparisonRequest {
                                    reference,
                                    head: None,
                                    worktree,
                                    path,
                                },
                                diff_view.unwrap_or_default(),
                            )
                            .await?;
                        if worktree {
                            self.watch_status(&snapshot.document, sink).await?;
                        }
                        Response::success(request.id, snapshot)?
                    }
                    StatusRequest::Open {
                        document,
                        workspace,
                        diff_view,
                    } => {
                        let (snapshot, timing) = self
                            .host
                            .status
                            .open_with_view(document, workspace, diff_view)
                            .await?;
                        self.watch_status(&snapshot.document, sink).await?;
                        let serialization_started = std::time::Instant::now();
                        let result = Response::success(request.id, snapshot)?;
                        sink.send_progress(Message::RequestEvent(RequestEvent::new(
                            request.id,
                            RequestEventName::RepositoryStatusDocumentProgress,
                            reply::OpenProgress {
                                phase: "open",
                                native: timing,
                                router_serialization_ms: serialization_started
                                    .elapsed()
                                    .as_millis(),
                            },
                        )?))?;
                        result
                    }
                    StatusRequest::RestoreBranchIndex { input, selection } => Response::success(
                        request.id,
                        self.host
                            .status
                            .restore_branch_index(input, selection)
                            .await?,
                    )?,
                    StatusRequest::Review { input, selection } => Response::success(
                        request.id,
                        self.host.status.review(input, selection).await?,
                    )?,
                    StatusRequest::CaptureDiscussion { source } => {
                        Response::success(request.id, source.capture(&self.host.status).await?)?
                    }
                    StatusRequest::MapDiscussion {
                        source,
                        blob,
                        ranges,
                    } => Response::success(
                        request.id,
                        source.translate(&self.host.status, blob, ranges).await?,
                    )?,
                    StatusRequest::LineCounts { document, files } => Response::success(
                        request.id,
                        self.host.status.line_counts(&document, files).await?,
                    )?,
                    StatusRequest::FilterFiles {
                        document,
                        revision,
                        files,
                        filters,
                    } => Response::success(
                        request.id,
                        self.host
                            .status
                            .filter_files(&document, revision, files, filters)
                            .await?,
                    )?,
                    StatusRequest::Snapshot { document } => {
                        Response::success(request.id, self.host.status.snapshot(&document).await?)?
                    }
                    StatusRequest::Refresh { document } => {
                        Response::success(request.id, self.host.status.refresh(&document).await?)?
                    }
                    StatusRequest::StashList { document } => Response::success(
                        request.id,
                        self.host.status.stash_list(&document).await?,
                    )?,
                    StatusRequest::StashOpen {
                        parent,
                        document,
                        target,
                        side,
                        diff_view,
                    } => Response::success(
                        request.id,
                        self.host
                            .status
                            .stash_open(&parent, document, target, side, diff_view)
                            .await?,
                    )?,
                    StatusRequest::StashWrite { document, action } => Response::success(
                        request.id,
                        self.host.status.stash_write(&document, action).await?,
                    )?,
                    StatusRequest::Demand { input } => {
                        Response::success(request.id, self.host.status.demand(input).await?)?
                    }
                    StatusRequest::DiffView { input, related } => Response::success(
                        request.id,
                        self.host.status.change_diff_views(input, related).await?,
                    )?,
                    StatusRequest::SourceSection { input } => Response::success(
                        request.id,
                        self.host.status.source_section(input).await?,
                    )?,
                    StatusRequest::ExpandGap { input, gap } => Response::success(
                        request.id,
                        self.host.status.expand_gap(input, gap).await?,
                    )?,
                    StatusRequest::OpenTarget { input } => {
                        Response::success(request.id, self.host.status.open_target(input).await?)?
                    }
                    StatusRequest::RevealLine {
                        input,
                        filename,
                        line,
                    } => Response::success(
                        request.id,
                        self.host.status.reveal_line(input, &filename, line).await?,
                    )?,
                    StatusRequest::Input {
                        input,
                        selection,
                        accepted_via_event,
                    } => {
                        let discard = (input.action == "discard")
                            .then(|| (input.document.clone(), input.revision));
                        match self.host.status.act(input, selection).await? {
                            forge_git_status::StatusAction::Accepted(accepted, _) => {
                                let serialization_started = std::time::Instant::now();
                                let accepted = if accepted_via_event
                                    && accepted.update.phase == "accepted"
                                    && !accepted.update.resync
                                {
                                    reply::Acceptance::Published {
                                        operation_id: accepted.operation_id,
                                        accepted_revision: accepted.update.delta.next,
                                        native_us: accepted.update.elapsed_us,
                                    }
                                } else {
                                    reply::Acceptance::Inline(accepted)
                                };
                                Response::success(
                                    request.id,
                                    reply::TimedAcceptance {
                                        accepted,
                                        started: serialization_started,
                                    },
                                )?
                            }
                            forge_git_status::StatusAction::Write(ticket) => {
                                let outcome = ticket.finish().await?;
                                let mut value = reply::StatusWrite {
                                    receipt: receipt(&outcome),
                                    refresh: None,
                                };
                                if let Some((id, base)) = discard {
                                    match self
                                        .host
                                        .status
                                        .discard_settlement(&id, base, &outcome)
                                        .await
                                    {
                                        Ok(Some(delta)) => {
                                            value.refresh = Some(reply::Refresh::Patch {
                                                patch: Some(Box::new(delta)),
                                            })
                                        }
                                        Ok(None) => value.receipt.requires_refresh = true,
                                        Err(error) => {
                                            value.receipt.requires_refresh = true;
                                            value.receipt.settlement_diagnostic = Some(format!(
                                                "Status discard reconciliation failed: {error:#}"
                                            ));
                                        }
                                    }
                                }
                                Response::success(request.id, value)?
                            }
                            forge_git_status::StatusAction::Projection(patch) => Response::success(
                                request.id,
                                reply::Projection {
                                    success: true,
                                    patch,
                                },
                            )?,
                        }
                    }
                    StatusRequest::CloseView { document, view } => Response::success(
                        request.id,
                        self.host.status.close_view(&document, &view).await?,
                    )?,
                    StatusRequest::BodySnapshot {
                        document,
                        file,
                        generation,
                    } => Response::success(
                        request.id,
                        self.host
                            .status
                            .body_snapshot(&document, file, generation)
                            .await?,
                    )?,
                    StatusRequest::Close { document } => Response::success(
                        request.id,
                        reply::Closed {
                            closed: self.host.status.close_collected(&document).await,
                        },
                    )?,
                };
                sink.send_response(response).await?;
            }
            RoutedMethod::RepositoryWrite => {
                let params = request.take_params()?;
                let response = self.host.writes.request(params, request.id, sink).await?;
                sink.send_response(response).await?;
            }
            RoutedMethod::GithubReviewDocumentComment => {
                let params: ReviewCommentParams = request.take_params()?;
                let result = self
                    .host
                    .review
                    .comment(&params.document, params.capture, params.command)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentOpen => {
                let params: ReviewOpenParams = request.take_params()?;
                let remote = std::sync::Arc::clone(&self.host.github_remote);
                let snapshot = match (params.target, params.repository, params.number) {
                    (Some(target), None, None) => {
                        self.host
                            .review
                            .open_pr_in_directory(params.directory, remote, target)
                            .await?
                    }
                    (None, Some(repository), Some(number)) => {
                        if let Some(initial) = params.initial {
                            self.host
                                .review
                                .open_pr_snapshot(
                                    params.directory,
                                    remote,
                                    repository,
                                    number,
                                    initial,
                                )
                                .await?
                        } else {
                            self.host
                                .review
                                .open_repository_pr(params.directory, remote, repository, number)
                                .await?
                        }
                    }
                    _ => crate::error::bail!(
                        "review open requires exactly one captured target or repository and number"
                    ),
                };
                send_completed_result(sink, request.id, snapshot).await?;
            }
            RoutedMethod::GithubReviewDocumentFileGet => {
                let params: ReviewFileParams = request.take_params()?;
                let result = self
                    .host
                    .review
                    .read_file(&params.document, params.directory, params.path)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentFilePageGet => {
                let params: ReviewFilePageParams = request.take_params()?;
                let result = self
                    .host
                    .review
                    .read_file_more(&params.document, params.path)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentThreadGet => {
                let params: ReviewThreadParams = request.take_params()?;
                let remote = std::sync::Arc::clone(&self.host.github_remote);
                let result = self
                    .host
                    .review
                    .read_thread(
                        &params.document,
                        params.directory,
                        remote,
                        params.thread_node_id,
                        params.cursor,
                    )
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentViewSet => {
                let params: ReviewViewParams = request.take_params()?;
                let result = self
                    .host
                    .review
                    .view(&params.document, params.view, params.width)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentInputApply => {
                let params: ReviewInputParams = request.take_params()?;
                let result = self.host.review.act(params.input, params.directory).await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentTransition => {
                let params: ReviewTransitionParams = request.take_params()?;
                let result = self
                    .host
                    .review
                    .transition(&params.document, params.desired)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentLifecycleReconcile => {
                let params: ReviewDocumentParams = request.take_params()?;
                let result = self
                    .host
                    .review
                    .lifecycle_reconcile(&params.document)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentLifecycleResolve => {
                let params: ReviewLifecycleResolveParams = request.take_params()?;
                let result = self
                    .host
                    .review
                    .resolve_lifecycle(&params.document, params.operation_id, params.resolution)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentBatchBegin => {
                let params: ReviewDocumentParams = request.take_params()?;
                let result = self.host.review.begin_batched(&params.document).await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentFileViewedSet => {
                let params: ReviewSetViewedParams = request.take_params()?;
                let result = self
                    .host
                    .review
                    .set_viewed(&params.document, params.selection, params.viewed)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentBatchSubmit => {
                let params: ReviewBatchSubmitParams = request.take_params()?;
                let result = self
                    .host
                    .review
                    .submit_batched(
                        &params.document,
                        params.revision,
                        params.summary,
                        params.verdict,
                    )
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentBatchDraftApply => {
                let params: ReviewDraftApplyParams = request.take_params()?;
                let result = self
                    .host
                    .review
                    .apply_draft(&params.document, params.revision, params.draft)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentBatchRecover => {
                let params: ReviewBatchRecoverParams = request.take_params()?;
                let result = self
                    .host
                    .review
                    .recover_batched_submission(
                        &params.document,
                        params.operation_id,
                        params.resolution,
                    )
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentWalkthroughPrompt => {
                let params: ReviewWalkthroughPromptParams = request.take_params()?;
                let result = self
                    .host
                    .review
                    .walkthrough_prompt(&params.document, params.directory)?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentWalkthroughSet => {
                let params: ReviewWalkthroughSetParams = request.take_params()?;
                let result = self
                    .host
                    .review
                    .walkthrough_set(&params.document, params.directory, params.head, params.text)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentWalkthroughReveal => {
                let params: ReviewWalkthroughRevealParams = request.take_params()?;
                let result = self
                    .host
                    .review
                    .walkthrough_reveal(&params.document, params.directory, params.step)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentHeaderLoad => {
                let params: ReviewLoadParams = request.take_params()?;
                if let Some(initial) = params.initial {
                    self.host.review.retain_pr_snapshot(
                        &params.document,
                        &params.directory,
                        initial,
                    )?;
                }
                let remote = std::sync::Arc::clone(&self.host.github_remote);
                let comparison_changed = self
                    .host
                    .review
                    .header(&params.document, params.directory, remote)
                    .await?;
                let timing = self.host.review.section_timings(&params.document)?;
                send_completed_result(
                    sink,
                    request.id,
                    reply::ReviewHeader {
                        ready: true,
                        comparison_changed,
                        timing,
                    },
                )
                .await?;
            }
            RoutedMethod::GithubReviewDocumentLoad => {
                let params: ReviewLoadParams = request.take_params()?;
                let remote = std::sync::Arc::clone(&self.host.github_remote);
                let diagnostic = self
                    .host
                    .review
                    .load(&params.document, params.directory, remote)
                    .await
                    .into_iter()
                    .map(|error| error.to_string())
                    .collect();
                let timing = self.host.review.section_timings(&params.document)?;
                send_completed_result(sink, request.id, reply::ReviewLoad { diagnostic, timing })
                    .await?;
            }
            RoutedMethod::GithubReviewDocumentSectionGet => {
                let params: ReviewSectionParams = request.take_params()?;
                let remote = std::sync::Arc::clone(&self.host.github_remote);
                let result = self
                    .host
                    .review
                    .read_section(
                        &params.document,
                        params.directory,
                        remote,
                        params.section,
                        params.cursor,
                    )
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentRender => {
                let params: ReviewRenderParams = request.take_params()?;
                if params.overview {
                    self.host.review.show_overview(&params.document).await?;
                }
                let result = self
                    .host
                    .review
                    .materialize(&params.document, params.width)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubReviewDocumentSave => {
                let params: ReviewSaveParams = request.take_params()?;
                send_completed_result(
                    sink,
                    request.id,
                    self.host
                        .review
                        .save_capture(&params.document, params.capture, params.region)
                        .await?,
                )
                .await?;
            }
            RoutedMethod::GithubReviewDocumentReconcile => {
                let params: ReviewDocumentParams = request.take_params()?;
                send_completed_result(
                    sink,
                    request.id,
                    self.host.review.reconcile(&params.document).await?,
                )
                .await?;
            }
            RoutedMethod::GithubReviewDocumentClose => {
                let params: ReviewDocumentParams = request.take_params()?;
                self.host.review.close_document(&params.document)?;
                send_completed_result(sink, request.id, reply::Closed { closed: true }).await?;
            }
            RoutedMethod::GithubRepositoryMetadata => {
                let params: MetadataParams = request.take_params()?;
                let remote = std::sync::Arc::clone(&self.host.github_remote);
                let metadata = self
                    .host
                    .github
                    .metadata(remote, params.cache_directory, params.request)
                    .await?;
                send_completed_result(sink, request.id, metadata).await?;
            }
            RoutedMethod::GithubComment => {
                let params: CommentParams = request.take_params()?;
                let remote = std::sync::Arc::clone(&self.host.github_remote);
                let result = self
                    .host
                    .github
                    .comment(remote, params.target, params.request)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubPullRequest => {
                let params: PullRequestParams = request.take_params()?;
                let remote = std::sync::Arc::clone(&self.host.github_remote);
                let result = self
                    .host
                    .github
                    .pull_request(remote, params.request)
                    .await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubIssueGet => {
                let params: IssueDetailParams = request.take_params()?;
                let store = IssueStore::new(
                    params.database,
                    &params.request.repository.repository_name(),
                    std::time::Duration::from_secs(1),
                )?;
                let remote = std::sync::Arc::clone(&self.host.github_remote);
                let detail = self
                    .host
                    .github
                    .fetch_detail(remote, store, params.request)
                    .await?;
                send_completed_result(sink, request.id, detail).await?;
            }
            RoutedMethod::GithubIssueSync => {
                let params: IssueSyncRequest = request.take_params()?;
                let store = IssueStore::new(
                    params.database,
                    &params.request.repository.repository_name(),
                    std::time::Duration::from_secs(1),
                )?;
                let remote = std::sync::Arc::clone(&self.host.github_remote);
                let (sender, mut progress) = tokio::sync::watch::channel(SyncProgress::default());
                let mut observing = params.progress;
                let sync = self.host.github.sync(
                    remote,
                    store,
                    params.request,
                    observing.then_some(sender),
                );
                tokio::pin!(sync);
                let result = loop {
                    tokio::select! {
                        biased;
                        result = &mut sync => break result?,
                        changed = progress.changed(), if observing => {
                            if changed.is_err() { observing = false; continue; }
                            let update = progress.borrow_and_update().clone();
                            sink.send_progress(Message::RequestEvent(RequestEvent::new(
                                request.id,
                                RequestEventName::GithubIssueSyncProgress,
                                update,
                            )?))?;
                        }
                    }
                };
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::GithubIssueList => {
                let params: IssueRequest = request.take_params()?;
                let store = IssueStore::new(
                    params.database,
                    &params.repo,
                    std::time::Duration::from_secs(1),
                )?;
                let result = self.host.github.execute(store, params.request).await?;
                send_completed_result(sink, request.id, result).await?;
            }
            RoutedMethod::SessionInitialize => {
                ensure!(
                    request.params.is_object(),
                    "session.initialize requires an object"
                );
                let attachment = request
                    .params
                    .as_object_mut()
                    .and_then(|fields| fields.remove("attachment"));
                let use_saved_provider = request
                    .params
                    .as_object_mut()
                    .and_then(|fields| fields.remove("use_saved_provider"))
                    .map(serde_json::from_value::<bool>)
                    .transpose()?
                    .unwrap_or(false);
                let InitializeSession {
                    services_only,
                    mut initialize,
                } = request.take_params()?;
                if use_saved_provider
                    && initialize.session_id.is_none()
                    && let Some(saved) = self
                        .host
                        .harness
                        .sessions
                        .provider_preference(std::path::Path::new(&initialize.data_root), None)?
                    && let Some(launch) = initialize
                        .provider_launch_by_provider
                        .iter()
                        .find(|(id, _)| id.as_str() == saved)
                        .map(|(_, launch)| launch.clone())
                {
                    initialize.provider = launch;
                }
                let response = if services_only {
                    self.host
                        .harness
                        .initialize_services(request.id, initialize)
                        .await?
                } else if attachment.is_some() {
                    self.host
                        .harness
                        .open_interactive_session(request.id, initialize)
                        .await?
                } else {
                    self.host
                        .harness
                        .open_session(request.id, initialize)
                        .await?
                };
                #[derive(Deserialize)]
                struct OpenedSession {
                    session: SessionId,
                }
                #[derive(Deserialize)]
                struct SessionId {
                    id: String,
                }
                let opened_session = if services_only {
                    None
                } else {
                    response
                        .decode_result::<OpenedSession>()?
                        .map(|snapshot| snapshot.session.id)
                };
                if let (Some(id), Some(attachment)) = (&opened_session, attachment.as_ref()) {
                    self.host
                        .harness
                        .sessions
                        .attach_initial(id, response, attachment, sink)
                        .await?;
                    return Ok(());
                }
                sink.send_response(response).await?;
                if let Some(session_id) = opened_session
                    && let Err(error) = self
                        .host
                        .harness
                        .sessions
                        .start_provider_session(&session_id, sink)
                        .await
                {
                    sink.send_event(SessionEvent::new(
                        session_id,
                        SessionEventName::ProviderEvent,
                        reply::ProviderEvent::Error {
                            text: format!(
                                "Provider initialization failed: {}",
                                forge_harness::storage::error_message(&error)
                            ),
                        },
                    )?)
                    .await?;
                }
            }
            RoutedMethod::RepositoryRevisionList => {
                let params: RevisionRequest = request.take_params()?;
                let repository = self
                    .host
                    .repositories
                    .open(params.workspace)
                    .await?
                    .context("revision completion requires a Git repository")?;
                let candidates = if let Some(revision) = params.revision {
                    let candidates = repository
                        .current_revisions()
                        .context("revision candidate snapshot was invalidated")?;
                    ensure!(
                        candidates.revision.0 == revision,
                        "revision candidate snapshot was superseded"
                    );
                    ensure!(
                        params.repository.as_deref()
                            == Some(
                                STANDARD
                                    .encode(
                                        repository
                                            .identity
                                            .git_directory
                                            .as_os_str()
                                            .as_encoded_bytes()
                                    )
                                    .as_str()
                            ),
                        "revision page repository identity changed"
                    );
                    ensure!(
                        params.reference_digest.as_deref()
                            == Some(candidates.reference_digest.to_string().as_str()),
                        "revision page source identity changed"
                    );
                    candidates
                } else {
                    ensure!(
                        params.offset == 0,
                        "initial revision request requires zero offset"
                    );
                    repository
                        .refresh_revisions(&self.host.repositories)
                        .await?
                };
                let page = revision_page(&repository, &candidates, params.offset)?;
                send_completed_result(sink, request.id, page).await?;
            }
            RoutedMethod::HostShutdown => {
                crate::error::bail!("shutdown must route through the Forge connection host")
            }
            RoutedMethod::Runtime => {
                self.host
                    .harness
                    .dispatch_admitted(
                        envelope.session_id,
                        request,
                        sink,
                        harness_owner,
                        harness_question,
                    )
                    .await?;
            }
        }
        Ok(())
    }

    /// Resolve status subscription ownership after request and feature producers quiesce.
    pub(crate) fn finish_status_subscription(
        &self,
    ) -> Result<Option<tokio::task::JoinHandle<Result<()>>>> {
        let mut subscription =
            self.status_events
                .lock()
                .map_err(|_| crate::HostError::LockPoisoned {
                    owner: "Forge status subscription",
                })?;
        match std::mem::replace(&mut *subscription, StatusSubscription::Closed) {
            StatusSubscription::Active { stop, task } => {
                // Preserve task collection when it completed before the stop signal.
                let _ = stop.send(());
                Ok(Some(task))
            }
            StatusSubscription::Idle { .. } | StatusSubscription::Closed => Ok(None),
        }
    }
}

impl HostRouter {
    pub(crate) fn provider_registry(&self) -> Result<serde_json::Value> {
        let providers = self.host.harness.sessions.providers;
        Ok(
            serde_json::json!({"default_provider":providers.default_id(),"providers":providers.descriptors()}),
        )
    }

    /// Validate the handshake and configure host-scoped services before admitting requests.
    pub(crate) fn configure(&self, mut initialize: HostInitialize) -> Result<HostInitialize> {
        ensure!(
            initialize.protocol_version == crate::WIRE_VERSION,
            "Forge wire version mismatch"
        );
        if let Some(path) = &initialize.git_config_cache_path {
            ensure!(
                path.is_absolute(),
                "Git configuration cache must be an absolute path"
            );
        }
        if let Some(directory) = &initialize.recovery_directory {
            ensure!(
                directory.is_absolute(),
                "GitHub recovery directory must be an absolute path"
            );
        }
        if let Some(directory) = &initialize.status_ignored_directory {
            ensure!(
                directory.is_absolute(),
                "Status ignored directory must be an absolute path"
            );
        }
        if let Some(path) = &initialize.status_exit_log {
            ensure!(
                path.is_absolute(),
                "Status exit log must be an absolute path"
            );
        }
        let mut subscription =
            self.status_events
                .lock()
                .map_err(|_| crate::HostError::LockPoisoned {
                    owner: "Forge status subscription",
                })?;
        let StatusSubscription::Idle { delivery_timing } = &mut *subscription else {
            crate::error::bail!("Status subscription already started");
        };
        if let Some(level) = initialize.log_level {
            let _ = self.host.harness.sessions.default_log_level.set(level);
        }
        if let Some(command) = initialize.math_converter.take() {
            self.host.markdown_math.configure(command)?;
        }
        *delivery_timing = initialize.status_delivery_timing;
        Ok(initialize)
    }
}

async fn forward_status_updates(
    sink: MessageSender,
    mut updates: tokio::sync::broadcast::Receiver<Arc<forge_git_status::StatusUpdate>>,
    mut stopped: tokio::sync::oneshot::Receiver<()>,
    delivery_timing: bool,
) -> Result<()> {
    use tokio::sync::broadcast::error::{RecvError, TryRecvError};

    let mut draining = false;
    loop {
        let update = if draining {
            match updates.try_recv() {
                Ok(update) => Ok(update),
                Err(TryRecvError::Closed | TryRecvError::Empty) => break,
                Err(TryRecvError::Lagged(count)) => Err(RecvError::Lagged(count)),
            }
        } else {
            tokio::select! {
                biased;
                result = &mut stopped => {
                    result.context("Forge status subscription stop owner disappeared")?;
                    draining = true;
                    continue;
                }
                update = updates.recv() => update,
            }
        };
        match update {
            Ok(update) => {
                if let Err(error) = send_status_update(&sink, &update, delivery_timing).await {
                    sink.send_wait(Message::DocumentEvent(DocumentEvent::new(
                        update.document.0.clone(),
                        DocumentEventName::StatusResync,
                        reply::Resync {
                            diagnostic: vec![format!(
                                "Status update delivery requires recovery: {error:#}"
                            )],
                        },
                    )?))
                    .await
                    .with_context(|| format!("report status update delivery failure: {error:#}"))?;
                }
            }
            Err(RecvError::Closed) => break,
            Err(RecvError::Lagged(_)) => {
                sink.send_wait(Message::DocumentEvent(DocumentEvent::new(
                    String::new(),
                    DocumentEventName::StatusResync,
                    reply::Resync {
                        diagnostic: Vec::new(),
                    },
                )?))
                .await
                .context("report lagged status subscription")?;
            }
        }
    }
    Ok(())
}

async fn send_status_update(
    sink: &MessageSender,
    update: &forge_git_status::StatusUpdate,
    delivery_timing: bool,
) -> Result<()> {
    use forge_protocol::outbound::InlineDelivery;
    use std::time::Instant;
    let mut framing = (delivery_timing && matches!(update.phase, "accepted" | "settled"))
        .then(forge_protocol::outbound::SendTiming::default);
    let started = Instant::now();
    let subscription_wait_us = started.duration_since(update.published_at).as_micros();
    let message = Message::DocumentEvent(DocumentEvent::new(
        update.document.0.clone(),
        DocumentEventName::StatusUpdate,
        update,
    )?);
    let value_us = started.elapsed().as_micros();
    let mut size_probe_us = 0;
    let mut transfer_wait_us = 0;
    let mut transfer_encode_us = 0;
    let message_bytes = match sink.send_inline(&message, framing.as_mut()).await? {
        InlineDelivery::Sent { bytes } => bytes,
        InlineDelivery::NeedsTransfer { probe_us } => {
            size_probe_us = probe_us;
            let waiting = Instant::now();
            let _permit = sink.begin_transfer().await?;
            transfer_wait_us = waiting.elapsed().as_micros();
            let encoding = Instant::now();
            let transfer = forge_protocol::transfer::JsonTransfer::new(&message)?;
            transfer_encode_us = encoding.elapsed().as_micros();
            let size = transfer.total_bytes();
            let complete = DocumentEvent::new(
                update.document.0.clone(),
                DocumentEventName::DocumentComplete,
                reply::Complete {
                    part_count: transfer.part_count(),
                    total_bytes: size,
                },
            )?;
            for part in transfer {
                sink.send_wait_with_timing(
                    Message::DocumentEvent(DocumentEvent::new(
                        update.document.0.clone(),
                        DocumentEventName::DocumentPart,
                        part,
                    )?),
                    framing.as_mut(),
                )
                .await?;
                tokio::task::yield_now().await;
            }
            sink.send_wait_with_timing(Message::DocumentEvent(complete), framing.as_mut())
                .await?;
            size
        }
    };
    if let Some(framing) = framing {
        sink.send_progress(Message::DocumentEvent(DocumentEvent::new(
            update.document.0.clone(),
            DocumentEventName::StatusDeliveryTiming,
            reply::DeliveryTiming {
                operation_id: update.operation_id,
                phase: update.phase,
                revision: update.delta.next,
                message_bytes,
                file_count: update.delta.file.len(),
                removed_count: update.delta.removed.len(),
                moved_count: update.delta.moved.len(),
                splice_count: update.delta.section_edit.len(),
                subscription_wait_us,
                value_us,
                size_probe_us,
                transfer_wait_us,
                transfer_encode_us,
                framing,
                enqueue_total_us: started.elapsed().as_micros(),
            },
        )?))?;
    }
    Ok(())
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

fn revision_page(
    repository: &RepositoryState,
    candidates: &RevisionCandidates,
    offset: usize,
) -> Result<RevisionPage> {
    ensure!(
        repository.generation() == candidates.generation,
        "revision candidate generation was invalidated"
    );
    ensure!(
        candidates.revision.0 <= 9_007_199_254_740_991,
        "revision candidate sequence exceeds wire range"
    );
    let count = candidates.values.len();
    let total = candidates.values.iter().try_fold(0usize, |total, value| {
        total
            .checked_add(value.len())
            .and_then(|bytes| bytes.checked_add(1))
            .context("revision candidate byte count overflow")
    })?;
    ensure!(
        offset <= total,
        "revision page offset exceeds snapshot size"
    );
    let mut payload = Vec::with_capacity(PAGE_BYTES.min(total - offset));
    let mut position = 0;
    for value in &candidates.values[..count] {
        for fragment in [value.as_slice(), b"\0".as_slice()] {
            let end = position + fragment.len();
            if end > offset && payload.len() < PAGE_BYTES {
                let start = offset.saturating_sub(position);
                let length = (fragment.len() - start).min(PAGE_BYTES - payload.len());
                payload.extend_from_slice(&fragment[start..start + length]);
            }
            position = end;
        }
        if payload.len() == PAGE_BYTES {
            break;
        }
    }
    Ok(RevisionPage {
        revision: candidates.revision.0,
        repository: STANDARD.encode(
            repository
                .identity
                .git_directory
                .as_os_str()
                .as_encoded_bytes(),
        ),
        reference_digest: candidates.reference_digest.to_string(),
        offset,
        next_offset: offset + payload.len(),
        total_bytes: total,
        count,
        data: STANDARD.encode(payload),
    })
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
