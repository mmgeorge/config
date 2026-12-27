use std::future::Future;
use std::pin::Pin;

use serde::{Deserialize, Serialize};

use crate::comment::{CommentState, CommentTarget};
use crate::metadata::RepositoryUsers;
use crate::model::{ClosedIssue, GithubRepositoryId, IssueDetail, IssueRecord, SyncScope};
use crate::pull_request::{PullRequestState, PullRequestTarget};
use crate::review_api::{ReviewPage, ReviewReadRequest};
use crate::review_mutation::{ReviewMutation, ReviewMutationOutcome, ReviewMutationRequest};

mod api;
pub use api::GithubClient;
pub use api::ReviewReceipt;
pub(crate) use api::project_change::{project_change, project_target_number};
pub use api::project_change::ProjectChange;
pub use api::project_change::ProjectChangeResult;
pub use api::project_change::ProjectEditOutcome;
pub use api::projects;
pub(crate) use api::rest_prefix;

/// Repository collections available for GitHub field suggestions.
#[derive(Clone, Copy, Debug, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ChoiceField {
    /// Users GitHub lists as assignable in the repository.
    Assignees,
    /// Repository collaborators and visible teams with repository access.
    Reviewers,
    /// Existing issue and pull request labels.
    Labels,
    /// Open milestones available for assignment.
    Milestone,
    /// Branches in the target repository.
    Base,
}

/// Read-only issue page request. Incremental refresh includes closed issues in either scope.
#[derive(Clone, Debug)]
pub struct IssuePageRequest {
    pub(crate) repository: GithubRepositoryId,
    pub(crate) scope: SyncScope,
    pub incremental: bool,
    pub since: Option<String>,
    pub include_open: bool,
    pub include_closed: bool,
    pub cursor: Option<String>,
    pub closed_cursor: Option<String>,
}

/// One issue detail read with explicit remote identity.
#[derive(Clone, Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct IssueDetailRequest {
    pub repository: GithubRepositoryId,
    pub number: u64,
}

/// GitHub node identities returned together for an issue or pull request conversation.
#[derive(Debug, Serialize)]
pub struct ConversationHead {
    /// Node ID of the issue or pull request.
    pub(crate) parent_node_id: String,
    /// Last visible top-level comment's node ID, or `None` for an empty conversation.
    pub(crate) latest_id: Option<String>,
    /// GitHub creation timestamp of that comment, present whenever `latest_id` is set.
    pub(crate) latest_created_at: Option<String>,
}

/// A decoded page with explicit pagination and rate-budget state.
#[derive(Clone, Debug)]
pub struct IssuePage {
    pub issues: Vec<IssueRecord>,
    pub closed: Vec<ClosedIssue>,
    pub next_closed_cursor: Option<String>,
    pub next_cursor: Option<String>,
    pub total_count: Option<u64>,
    pub rate_remaining: Option<u64>,
}

/// Remote failure category controlling read retry policy.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum RemoteFailureKind {
    Busy,
    RateLimited,
    Unauthorized,
    NotFound,
    InvalidResponse,
    Transport,
}

/// Preserves remote diagnostics without interpreting a failed read as an empty page.
#[derive(Clone, Deserialize, Serialize)]
pub struct RemoteError {
    pub kind: RemoteFailureKind,
    pub message: String,
    /// Retain local validation and transport errors without serializing private details.
    #[serde(skip)]
    pub source: Option<std::sync::Arc<dyn std::error::Error + Send + Sync>>,
}

impl RemoteError {
    fn with_source(mut self, source: impl std::error::Error + Send + Sync + 'static) -> Self {
        self.source = Some(std::sync::Arc::new(source));
        self
    }
}

impl std::fmt::Debug for RemoteError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("RemoteError")
            .field("kind", &self.kind)
            .field("message", &self.message)
            .finish_non_exhaustive()
    }
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub struct RemoteActor {
    pub login: String,
    pub node_id: String,
}

impl std::fmt::Display for RemoteError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "{:?}: {}", self.kind, self.message)
    }
}

impl std::error::Error for RemoteError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        self.source
            .as_deref()
            .map(|error| error as &(dyn std::error::Error + 'static))
    }
}

/// Injectable remote requests. Dropping a returned future cancels its request.
pub trait GithubRemote: Send + Sync {
    /// Read complete header fields, requiring a matching node ID for pull requests.
    fn read_header(
        &self,
        _repository: GithubRepositoryId,
        _number: u64,
        _node_id: Option<String>,
    ) -> Pin<Box<dyn Future<Output = Result<crate::header::HeaderValues, RemoteError>> + Send + '_>>
    {
        Box::pin(async { Err(unsupported("header metadata")) })
    }

    /// Check captured fields before dispatching a separate group of writes.
    fn validate_header(
        &self,
        _repository: GithubRepositoryId,
        _number: u64,
        edit: crate::header::HeaderEdit,
    ) -> Pin<Box<dyn Future<Output = Result<(), RemoteError>> + Send + '_>> {
        Box::pin(async move {
            edit.validate().map_err(|error| RemoteError {
                source: None,
                kind: RemoteFailureKind::InvalidResponse,
                message: error.to_string(),
            })
        })
    }

    /// Reads the authenticated account identity used to validate a durable mutation capture.
    fn read_actor(
        &self,
        _repository: GithubRepositoryId,
    ) -> Pin<Box<dyn Future<Output = Result<RemoteActor, RemoteError>> + Send + '_>> {
        Box::pin(async {
            Err(RemoteError {
                source: None,
                kind: RemoteFailureKind::Unauthorized,
                message: "remote does not provide authenticated actor identity".into(),
            })
        })
    }

    /// Read the validated identity, lifecycle, title and raw body of a pull request.
    fn read_pull_request(
        &self,
        target: PullRequestTarget,
    ) -> Pin<Box<dyn Future<Output = Result<PullRequestState, RemoteError>> + Send + '_>>;

    /// Merges repository user sources while retaining diagnostics from partially failed reads.
    fn read_repository_users(
        &self,
        repository: GithubRepositoryId,
    ) -> Pin<Box<dyn Future<Output = Result<RepositoryUsers, RemoteError>> + Send + '_>>;

    fn read_issues(
        &self,
        request: IssuePageRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssuePage, RemoteError>> + Send + '_>>;

    fn read_issue_detail(
        &self,
        request: IssueDetailRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssueDetail, RemoteError>> + Send + '_>>;

    /// Read one comment, or `None` when GitHub no longer has it.
    fn read_comment(
        &self,
        _target: CommentTarget,
    ) -> Pin<Box<dyn Future<Output = Result<Option<CommentState>, RemoteError>> + Send + '_>> {
        Box::pin(async { Err(unsupported("comment reads")) })
    }

    /// Read one page of a pull request section.
    fn read_review(
        &self,
        _request: ReviewReadRequest,
    ) -> Pin<Box<dyn Future<Output = Result<ReviewPage, RemoteError>> + Send + '_>> {
        Box::pin(async { Err(unsupported("review reads")) })
    }

    /// Split a captured write into ordered steps that GitHub can confirm separately.
    fn plan_review_write(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = Result<Vec<ReviewMutation>, RemoteError>> + Send + '_>> {
        Box::pin(async move { Ok(vec![request.mutation]) })
    }

    /// Read the remote record the user selected as the result of an unknown write.
    fn read_review_write_result(
        &self,
        _request: ReviewMutationRequest,
        _remote_id: u64,
    ) -> Pin<Box<dyn Future<Output = Result<ReviewReceipt, RemoteError>> + Send + '_>> {
        Box::pin(async { Err(unsupported("write results")) })
    }

    /// Check a captured write against remote state without changing it.
    fn validate_review_write(
        &self,
        _request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = Result<(), RemoteError>> + Send + '_>> {
        Box::pin(async { Err(unsupported("review writes")) })
    }

    /// Send one planned step. An error after dispatch must report an unknown outcome.
    fn mutate_review(
        &self,
        _request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = ReviewMutationOutcome> + Send + '_>> {
        Box::pin(async { ReviewMutationOutcome::Rejected(unsupported("review writes")) })
    }
}

fn unsupported(operation: &str) -> RemoteError {
    RemoteError {
        source: None,
        kind: RemoteFailureKind::InvalidResponse,
        message: format!("remote does not provide {operation}"),
    }
}
