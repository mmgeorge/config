use std::future::Future;
use std::pin::Pin;

use serde::{Deserialize, Serialize};

use crate::metadata::RepositoryUsers;
use crate::model::{ClosedIssue, GithubRepositoryId, IssueDetail, IssueRecord, SyncScope};
use crate::pull_request::{
    PullRequestMutation, PullRequestMutationOutcome, PullRequestState, PullRequestTarget,
};

mod api;
pub use api::project_change::{ProjectChange, ProjectChangeResult, ProjectEditOutcome};
pub use api::projects;
pub(crate) use api::rest_prefix;
pub use api::{CreationContext, GithubClient, PendingReviewExpected, ReviewSubmissionContext};
pub use api::{ReviewReceipt, UploadedImage};

/// Repository collections available for GitHub field completion.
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
    pub repository: GithubRepositoryId,
    pub scope: SyncScope,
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

/// GitHub node identities observed together for an issue or pull request conversation.
#[derive(Debug, Serialize)]
pub struct ConversationHead {
    /// Node ID of the issue or pull request.
    pub parent_node_id: String,
    /// Last visible top-level comment's node ID, or `None` for an empty conversation.
    pub latest_id: Option<String>,
    /// GitHub creation timestamp of that comment, present whenever `latest_id` is set.
    pub latest_created_at: Option<String>,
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
pub struct RemoteFailure {
    pub kind: RemoteFailureKind,
    pub message: String,
    /// Retain local validation and transport errors without serializing private details.
    #[serde(skip)]
    pub source: Option<std::sync::Arc<dyn std::error::Error + Send + Sync>>,
}

impl RemoteFailure {
    fn with_source(mut self, source: impl std::error::Error + Send + Sync + 'static) -> Self {
        self.source = Some(std::sync::Arc::new(source));
        self
    }
}

impl std::fmt::Debug for RemoteFailure {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("RemoteFailure")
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

impl std::fmt::Display for RemoteFailure {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "{:?}: {}", self.kind, self.message)
    }
}

impl std::error::Error for RemoteFailure {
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
    ) -> Pin<Box<dyn Future<Output = Result<crate::header::HeaderValues, RemoteFailure>> + Send + '_>>
    {
        Box::pin(async {
            Err(RemoteFailure {
                source: None,
                kind: RemoteFailureKind::InvalidResponse,
                message: "remote does not provide header metadata".into(),
            })
        })
    }

    /// Check captured fields before dispatching a separate group of writes.
    fn validate_header(
        &self,
        _repository: GithubRepositoryId,
        _number: u64,
        edit: crate::header::HeaderEdit,
    ) -> Pin<Box<dyn Future<Output = Result<(), RemoteFailure>> + Send + '_>> {
        Box::pin(async move {
            edit.validate().map_err(|error| RemoteFailure {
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
    ) -> Pin<Box<dyn Future<Output = Result<RemoteActor, RemoteFailure>> + Send + '_>> {
        Box::pin(async {
            Err(RemoteFailure {
                source: None,
                kind: RemoteFailureKind::Unauthorized,
                message: "remote does not provide authenticated actor identity".into(),
            })
        })
    }

    /// Reads validated PR identity and lifecycle, selecting title and raw body when include_text is true.
    fn read_pull_request(
        &self,
        target: PullRequestTarget,
        include_text: bool,
    ) -> Pin<Box<dyn Future<Output = Result<PullRequestState, RemoteFailure>> + Send + '_>>;

    /// Performs exactly one write attempt and distinguishes proven rejection from uncertainty.
    fn mutate_pull_request(
        &self,
        target: PullRequestTarget,
        mutation: PullRequestMutation,
    ) -> Pin<Box<dyn Future<Output = PullRequestMutationOutcome> + Send + '_>>;

    /// Merges repository user sources while retaining diagnostics from partially failed reads.
    fn read_repository_users(
        &self,
        repository: GithubRepositoryId,
    ) -> Pin<Box<dyn Future<Output = Result<RepositoryUsers, RemoteFailure>> + Send + '_>>;

    fn read_issues(
        &self,
        request: IssuePageRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssuePage, RemoteFailure>> + Send + '_>>;

    fn read_issue_detail(
        &self,
        request: IssueDetailRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssueDetail, RemoteFailure>> + Send + '_>>;
}
