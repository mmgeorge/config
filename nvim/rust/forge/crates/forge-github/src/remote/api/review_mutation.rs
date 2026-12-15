use std::{future::Future, pin::Pin};

use super::{GraphQuery, MutationVariables, NodeVariables};
use crate::error::{GithubError, Result};
use crate::recovery::RecoveryResourceKind;
use crate::review_api::RequestedReviewers;
use crate::review_mutation::{DiffSide, ReviewEvent};
use serde::{Deserialize, Serialize, de::DeserializeOwned};

use super::{ApiRequest, GithubClient, remote_result, request_not_sent};
use crate::remote::{GithubRemote, RemoteFailure, RemoteFailureKind};
use crate::review_mutation::{
    GithubReviewWriteRemote, PendingReviewMember, ReviewMutation, ReviewMutationOutcome,
    ReviewMutationRequest, ReviewSubmissionComment, ReviewSubmissionReply,
};

#[derive(Serialize)]
#[serde(untagged)]
enum ReviewBody<'a> {
    CommentMutation(GraphQuery<'a, MutationVariables<PendingCommentInput<'a>>>),
    ThreadMutation(GraphQuery<'a, MutationVariables<ThreadReplyInput<'a>>>),
    PendingQuery(GraphQuery<'a, NodeVariables<'a>>),
    Create {
        title: &'a str,
        body: &'a str,
        base: &'a str,
        head: &'a str,
        draft: bool,
    },
    Comment {
        body: &'a str,
    },
    Inline {
        body: &'a str,
        path: &'a str,
        line: u32,
        side: DiffSide,
        commit_id: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        start_line: Option<u32>,
        #[serde(skip_serializing_if = "Option::is_none")]
        start_side: Option<DiffSide>,
    },
    Pending {
        commit_id: &'a str,
    },
    Submit {
        body: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        event: Option<ReviewEvent>,
        #[serde(skip_serializing_if = "Option::is_none")]
        commit_id: Option<&'a str>,
        #[serde(skip_serializing_if = "Option::is_none")]
        comments: Option<&'a [ReviewSubmissionComment]>,
    },
    Reviewers {
        reviewers: &'a [String],
        team_reviewers: &'a [String],
    },
    Milestone {
        milestone: Option<u64>,
    },
    CreateMilestone {
        title: &'a str,
    },
    Edit {
        #[serde(skip_serializing_if = "Option::is_none")]
        title: Option<&'a str>,
        #[serde(skip_serializing_if = "Option::is_none")]
        body: Option<&'a str>,
    },
    Assignees {
        assignees: &'a [String],
    },
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct PendingCommentInput<'a> {
    pull_request_review_id: &'a str,
    body: &'a str,
    path: &'a str,
    position: u32,
    #[serde(rename = "commitOID")]
    commit_id: &'a str,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct ThreadReplyInput<'a> {
    pull_request_review_id: &'a str,
    pull_request_review_thread_id: &'a str,
    body: &'a str,
    client_mutation_id: String,
}

/// GitHub returns the receipt itself, without a discriminant. Decode specific
/// shapes before the general numbered issue or milestone and REST review records.
#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(untagged)]
pub enum ReviewReceipt {
    /// Retain the complete observation that confirmed a header write.
    Header(Box<crate::header::HeaderValues>),
    PullRequest(crate::pull_request::PullRequestState),
    Created(Box<CreatedPullRequest>),
    Requested(RequestedReviewers),
    Pending(Box<ReviewGraph>),
    Issue(Box<IssueReceipt>),
    Review(Box<RestReview>),
    Empty,
}

impl ReviewReceipt {
    pub fn milestone(number: u64, title: String) -> Self {
        Self::Issue(Box::new(IssueReceipt {
            number,
            title: Some(title),
            node_id: None,
            body: None,
            milestone: None,
            assignees: None,
        }))
    }

    pub fn review(id: u64, state: Option<String>, body: Option<String>) -> Self {
        Self::Review(Box::new(RestReview {
            id: Some(id),
            state,
            body,
            node_id: None,
            html_url: None,
            anchor: None,
            commit_id: None,
            user: None,
            issue_url: None,
            pull_request_url: None,
            in_reply_to_id: None,
        }))
    }

    pub fn comment(comment: crate::recovery::ConfirmedComment, actor: String) -> Self {
        Self::Review(Box::new(RestReview {
            id: Some(comment.id),
            node_id: Some(comment.node_id),
            body: Some(comment.body),
            html_url: Some(comment.html_url),
            user: Some(RepositoryNode {
                node_id: Some(actor),
            }),
            state: None,
            anchor: None,
            commit_id: None,
            issue_url: None,
            pull_request_url: None,
            in_reply_to_id: None,
        }))
    }

    pub(crate) fn confirmed_comment(&self) -> Option<crate::recovery::ConfirmedComment> {
        let Self::Review(review) = self else {
            return None;
        };
        Some(crate::recovery::ConfirmedComment {
            node_id: review.node_id.clone()?,
            id: review.id?,
            body: review.body.clone()?,
            html_url: review.html_url.clone()?,
        })
    }
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
struct RepositoryNode {
    node_id: Option<String>,
}

#[derive(Deserialize)]
struct BranchRef {
    r#ref: Option<String>,
    object: Option<GitObject>,
}

#[derive(Deserialize)]
struct GitObject {
    r#type: Option<String>,
    sha: Option<String>,
}

#[derive(Deserialize)]
struct Notification {
    repository: Option<NotificationRepository>,
}

#[derive(Deserialize)]
struct NotificationRepository {
    full_name: Option<String>,
}

#[derive(Deserialize)]
struct ReviewParent {
    number: Option<u64>,
    node_id: Option<String>,
    head: Option<PullHead>,
    // The issues endpoint also returns pull requests with this marker.
    pull_request: Option<serde::de::IgnoredAny>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
struct PullHead {
    r#ref: Option<String>,
    sha: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
struct PullBase {
    r#ref: String,
    repo: RepositoryNode,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub struct CreatedPullRequest {
    #[serde(skip_serializing_if = "Option::is_none")]
    html_url: Option<String>,
    number: u64,
    node_id: String,
    title: String,
    // GitHub returns null for an empty description. An omitted field cannot confirm it.
    #[serde(deserialize_with = "Option::deserialize")]
    body: Option<String>,
    draft: bool,
    base: PullBase,
    head: PullHead,
    user: RepositoryNode,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub struct RestReview {
    #[serde(deserialize_with = "Option::deserialize")]
    pub id: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    html_url: Option<String>,
    #[serde(flatten)]
    #[serde(skip_serializing_if = "Option::is_none")]
    anchor: Option<InlineAnchor>,
    #[serde(skip_serializing_if = "Option::is_none")]
    node_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    state: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    body: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    commit_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    user: Option<RepositoryNode>,
    #[serde(skip_serializing_if = "Option::is_none")]
    issue_url: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pull_request_url: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    in_reply_to_id: Option<u64>,
}

impl RestReview {
    fn actor(&self) -> Option<&str> {
        self.user.as_ref()?.node_id.as_deref()
    }

    fn belongs_to(&self, request: &ReviewMutationRequest, conversation: bool) -> bool {
        let (url, kind) = if conversation {
            (self.issue_url.as_deref(), "issues")
        } else {
            (self.pull_request_url.as_deref(), "pulls")
        };
        let suffix = format!(
            "/repos/{}/{kind}/{}",
            request.resource.repository.repository_name(),
            request.resource.number
        );
        url.is_some_and(|url| url.to_ascii_lowercase().ends_with(&suffix))
    }
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
struct InlineAnchor {
    path: String,
    line: u64,
    side: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    start_line: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    start_side: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
struct CommentIdentity {
    #[serde(rename = "databaseId")]
    database_id: Option<u64>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub struct ReviewGraph {
    #[serde(deserialize_with = "Option::deserialize")]
    data: Option<ReviewData>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(rename_all = "camelCase")]
struct ReviewData {
    #[serde(skip_serializing_if = "Option::is_none")]
    node: Option<PendingReview>,
    #[serde(skip_serializing_if = "Option::is_none")]
    add_pull_request_review_comment: Option<CommentMutation>,
    #[serde(skip_serializing_if = "Option::is_none")]
    add_pull_request_review_thread_reply: Option<CommentMutation>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
struct CommentMutation {
    comment: Option<PendingComment>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(rename_all = "camelCase")]
struct PendingComment {
    #[serde(skip_serializing_if = "Option::is_none")]
    database_id: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    body: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    viewer_did_author: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pull_request_review: Option<GraphIdentity>,
    #[serde(skip_serializing_if = "Option::is_none")]
    reply_to: Option<CommentIdentity>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
struct GraphIdentity {
    id: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(rename_all = "camelCase")]
struct PendingReview {
    id: Option<String>,
    state: Option<String>,
    author: Option<GraphIdentity>,
    pull_request: Option<GraphParent>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
struct GraphParent {
    number: Option<u64>,
    repository: Option<GraphRepository>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
struct GraphRepository {
    #[serde(rename = "nameWithOwner")]
    name_with_owner: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
struct Reviewer {
    login: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub struct IssueReceipt {
    pub number: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    node_id: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    title: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    body: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    milestone: Option<Milestone>,
    #[serde(skip_serializing_if = "Option::is_none")]
    assignees: Option<Vec<Reviewer>>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
struct Milestone {
    number: Option<u64>,
    title: Option<String>,
}

struct ReviewReplyTarget<'capture> {
    thread: String,
    root_comment_id: u64,
    body: &'capture str,
}

impl GithubReviewWriteRemote for GithubClient {
    fn plan_review_write(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = Result<Vec<ReviewMutation>, RemoteFailure>> + Send + '_>> {
        Box::pin(self.plan_review_write_at(request))
    }
    fn read_review_write_result(
        &self,
        request: ReviewMutationRequest,
        remote_id: u64,
    ) -> Pin<Box<dyn Future<Output = Result<ReviewReceipt, RemoteFailure>> + Send + '_>> {
        Box::pin(self.read_review_write_result_at(request, remote_id))
    }
    fn validate_review_write(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = Result<(), RemoteFailure>> + Send + '_>> {
        Box::pin(self.validate_review_write_at(request))
    }
    fn mutate_review(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = ReviewMutationOutcome> + Send + '_>> {
        Box::pin(self.mutate_review_at(request))
    }
}

impl GithubClient {
    async fn plan_review_write_at(
        &self,
        request: ReviewMutationRequest,
    ) -> Result<Vec<ReviewMutation>, RemoteFailure> {
        use crate::pull_request::PullRequestTarget;
        if let ReviewMutation::HeaderEdit { edit } = &request.mutation {
            return self.header_plan(&request, edit).await;
        }
        if let ReviewMutation::IssueEdit {
            title,
            body,
            add_assignees,
            remove_assignees,
        } = &request.mutation
        {
            let mut plan = Vec::new();
            if title.is_some() || body.is_some() {
                plan.push(ReviewMutation::IssueEdit {
                    title: title.clone(),
                    body: body.clone(),
                    add_assignees: Vec::new(),
                    remove_assignees: Vec::new(),
                });
            }
            if !remove_assignees.is_empty() {
                plan.push(ReviewMutation::IssueAssigneeRemove {
                    assignee: remove_assignees.clone(),
                });
            }
            if !add_assignees.is_empty() {
                plan.push(ReviewMutation::IssueAssigneeAdd {
                    assignee: add_assignees.clone(),
                });
            }
            return Ok(plan);
        }
        if let ReviewMutation::MilestoneCreateAndAssign { title } = &request.mutation {
            return Ok(vec![
                ReviewMutation::MilestoneCreate {
                    title: title.clone(),
                },
                ReviewMutation::MilestoneAssignCreated,
            ]);
        }
        if let ReviewMutation::ReviewerChange { add, remove } = &request.mutation {
            let mut plan = Vec::new();
            if !remove.reviewer.is_empty() || !remove.team.is_empty() {
                plan.push(ReviewMutation::ReviewerRemove {
                    reviewer: remove.reviewer.clone(),
                    team: remove.team.clone(),
                });
            }
            if !add.reviewer.is_empty() || !add.team.is_empty() {
                plan.push(ReviewMutation::ReviewerAdd {
                    reviewer: add.reviewer.clone(),
                    team: add.team.clone(),
                });
            }
            return Ok(plan);
        }
        let ReviewMutation::PullRequestTransition { node_id, desired } = &request.mutation else {
            return Ok(vec![request.mutation]);
        };
        let observed = self
            .read_pr(
                PullRequestTarget {
                    repository: request.resource.repository.clone(),
                    number: request.resource.number,
                    node_id: node_id.clone(),
                },
                false,
            )
            .await?;
        let plan = lifecycle_actions(observed.state, observed.is_draft, *desired)?;
        if plan.is_empty() {
            return Ok(vec![ReviewMutation::PullRequestObserve {
                node_id: node_id.clone(),
            }]);
        }
        Ok(plan
            .into_iter()
            .map(|action| ReviewMutation::PullRequestStep {
                node_id: node_id.clone(),
                action,
            })
            .collect())
    }

    async fn read_review_write_result_at(
        &self,
        request: ReviewMutationRequest,
        remote_id: u64,
    ) -> Result<ReviewReceipt, RemoteFailure> {
        request
            .validate()
            .map_err(|error| invalid(error.to_string()).with_source(error))?;
        if matches!(request.mutation, ReviewMutation::PullRequestCreate { .. }) {
            let endpoint = format!(
                "repos/{}/pulls/{remote_id}",
                request.resource.repository.repository_name()
            );
            let value: ReviewReceipt =
                remote_result(self.review_json_at(&request, endpoint, "GET", None).await)?;
            if !matches!(&value, ReviewReceipt::Created(parent) if parent.number == remote_id) {
                return Err(invalid("selected PR creation identity changed"));
            }
            validate_confirmation(&value, &request)?;
            return Ok(value);
        }
        if let ReviewMutation::HeaderEdit { edit } = &request.mutation {
            if remote_id != request.resource.number {
                return Err(invalid("selected header recovery identity changed"));
            }
            return self.confirm_header(&request, edit).await;
        }
        if let ReviewMutation::PullRequestEdit { node_id, .. }
        | ReviewMutation::PullRequestTransition { node_id, .. } = &request.mutation
        {
            if remote_id != request.resource.number {
                return Err(invalid("selected PR recovery identity changed"));
            }
            let target = crate::pull_request::PullRequestTarget {
                repository: request.resource.repository.clone(),
                number: remote_id,
                node_id: node_id.clone(),
            };
            let observed = self.read_pr(target, true).await?;
            validate_pull_request(&observed, &request.mutation)?;
            return Ok(ReviewReceipt::PullRequest(observed));
        }
        let prefix = format!("repos/{}", request.resource.repository.repository_name());
        let number = request.resource.number;
        if matches!(
            request.mutation,
            ReviewMutation::IssueEdit { .. }
                | ReviewMutation::IssueAssigneeAdd { .. }
                | ReviewMutation::IssueAssigneeRemove { .. }
        ) {
            if remote_id != number {
                return Err(invalid("selected issue recovery identity changed"));
            }
            let value: ReviewReceipt = remote_result(
                self.review_json_at(&request, format!("{prefix}/issues/{number}"), "GET", None)
                    .await,
            )?;
            if request.parent_node_id.as_ref().is_some_and(|identity| {
                !matches!(&value, ReviewReceipt::Issue(issue) if issue.node_id.as_ref() == Some(identity))
            }) {
                return Err(invalid("selected issue recovery node changed"));
            }
            validate_confirmation(&value, &request)?;
            return Ok(value);
        }
        let (endpoint, conversation) = match request.mutation {
            ReviewMutation::ConversationCreate { .. } | ReviewMutation::ConversationEdit { .. } => {
                if request.resource.kind == RecoveryResourceKind::Issue {
                    self.validate_review_write_at(request.clone()).await?;
                }
                (format!("{prefix}/issues/comments/{remote_id}"), true)
            }
            ReviewMutation::InlineCreate { .. }
            | ReviewMutation::InlineEdit { .. }
            | ReviewMutation::ReplyCreate { .. } => {
                (format!("{prefix}/pulls/comments/{remote_id}"), false)
            }
            ReviewMutation::ReviewSubmit { .. } | ReviewMutation::PendingReviewCreate { .. } => (
                format!("{prefix}/pulls/{number}/reviews/{remote_id}"),
                false,
            ),
            _ => {
                return Err(invalid(
                    "this operation requires explicit unknown closure or operation-specific reconciliation",
                ));
            }
        };
        let value: ReviewReceipt =
            remote_result(self.review_json_at(&request, endpoint, "GET", None).await)?;
        let ReviewReceipt::Review(record) = &value else {
            return Err(invalid(
                "selected recovery result has a different identity, parent, or actor",
            ));
        };
        if record.id != Some(remote_id)
            || !record.belongs_to(&request, conversation)
            || record.actor() != Some(request.actor_node_id.as_str())
        {
            return Err(invalid(
                "selected recovery result has a different identity, parent, or actor",
            ));
        }
        let review_id = validate_confirmation(&value, &request)?;
        self.validate_submitted_members_at(&request, review_id)
            .await?;
        Ok(value)
    }

    async fn validate_submitted_members_at(
        &self,
        request: &ReviewMutationRequest,
        review_id: Option<u64>,
    ) -> Result<(), RemoteFailure> {
        if let ReviewMutation::ReviewSubmit {
            pending_comment: Some(captured),
            comment,
            reply,
            pending_review_id,
            ..
        } = &request.mutation
        {
            // A single review POST creates every comment or fails as a whole, so its 2xx response
            // is proof enough; only a pending review built in steps needs its members re-read.
            if pending_review_id.is_none() && reply.is_empty() {
                return Ok(());
            }
            let review = review_id.ok_or_else(|| invalid("submitted review omitted identity"))?;
            let observed = self
                .pending_members_at(
                    &request.resource.repository,
                    request.resource.number,
                    review,
                )
                .await?;
            if pending_review_id.is_some() && &observed != captured {
                return Err(invalid(
                    "submitted review membership or text differs from capture",
                ));
            }
            if pending_review_id.is_none() {
                let targets = self.review_reply_targets(request, reply, false).await?;
                validate_review_members(&observed, comment, &targets)?;
            }
        }
        Ok(())
    }

    /// Resolve captured comments to the exact existing threads before writing the pending review.
    async fn review_reply_targets<'capture>(
        &self,
        request: &ReviewMutationRequest,
        replies: &'capture [ReviewSubmissionReply],
        writing: bool,
    ) -> Result<Vec<ReviewReplyTarget<'capture>>, RemoteFailure> {
        use crate::review_api::{GithubReviewRemote, ReviewReadRequest, ReviewSection};

        if replies.is_empty() {
            return Ok(Vec::new());
        }
        let repository = &request.resource.repository;
        let number = request.resource.number;
        let prefix = format!("repos/{}", repository.repository_name());
        let mut roots = Vec::with_capacity(replies.len());
        for reply in replies {
            let parent: RestReview = remote_result(
                self.review_json_at(
                    request,
                    format!("{prefix}/pulls/comments/{}", reply.parent_comment_id),
                    "GET",
                    None,
                )
                .await,
            )?;
            if parent.id != Some(reply.parent_comment_id)
                || parent
                    .pull_request_url
                    .as_deref()
                    .is_none_or(|url| !url.ends_with(&format!("/{prefix}/pulls/{number}")))
            {
                return Err(invalid(
                    "captured review reply belongs to a different pull request",
                ));
            }
            roots.push(parent.in_reply_to_id.unwrap_or(reply.parent_comment_id));
        }
        let mut needed: std::collections::BTreeSet<_> = roots.iter().copied().collect();
        let mut threads = std::collections::BTreeMap::new();
        let mut seen = std::collections::BTreeSet::new();
        let mut cursor = None;
        while !needed.is_empty() {
            let page = self
                .read_review(ReviewReadRequest {
                    repository: repository.clone(),
                    number,
                    view: ReviewSection::Threads,
                    cursor,
                })
                .await?;
            for thread in page.records {
                let crate::review_api::ReviewRecord::Thread(thread) = thread else {
                    continue;
                };
                let Some(root) = thread
                    .comments
                    .nodes
                    .first()
                    .map(|comment| comment.database_id)
                else {
                    continue;
                };
                if needed.remove(&root) {
                    if writing && !thread.viewer_can_reply {
                        return Err(invalid(
                            "GitHub no longer allows replies to a captured thread",
                        ));
                    }
                    if thread.id.is_empty() {
                        return Err(invalid("GitHub reply thread omitted its identity"));
                    }
                    threads.insert(root, thread.id);
                }
            }
            if needed.is_empty() {
                break;
            }
            let next = page
                .next_cursor
                .ok_or_else(|| invalid("captured GitHub review thread is unavailable"))?;
            if !seen.insert(next.clone()) {
                return Err(invalid("GitHub review thread cursor did not advance"));
            }
            cursor = Some(next);
        }
        Ok(replies
            .iter()
            .zip(roots)
            .map(|(reply, root)| ReviewReplyTarget {
                thread: threads[&root].clone(),
                root_comment_id: root,
                body: &reply.body,
            })
            .collect())
    }

    /// Add existing-thread replies to a private pending review before publishing the captured batch.
    async fn submit_review_with_replies(
        &self,
        request: &ReviewMutationRequest,
        commit: &str,
        summary: &str,
        event: crate::review_mutation::ReviewEvent,
        comments: &[ReviewSubmissionComment],
        replies: &[ReviewSubmissionReply],
    ) -> ReviewMutationOutcome {
        use ReviewMutationOutcome::{Confirmed, OutcomeUnknown, Rejected};
        let targets = match self.review_reply_targets(request, replies, true).await {
            Ok(targets) => targets,
            Err(failure) => return Rejected(failure),
        };
        let repository = &request.resource.repository;
        let number = request.resource.number;
        let review_path = format!(
            "repos/{}/pulls/{number}/reviews",
            repository.repository_name()
        );
        let marker = review_capture_marker(request);
        let pending = match self.matching_pending_review(request, &marker).await {
            Ok(Some(pending)) => pending,
            Ok(None) => {
                let payload = ReviewBody::Submit {
                    body: &marker,
                    commit_id: Some(commit),
                    comments: (!comments.is_empty()).then_some(comments),
                    event: None,
                };
                let result = self
                    .review_json_at(request, review_path.clone(), "POST", Some(payload))
                    .await;
                let not_sent = result.as_ref().err().is_some_and(request_not_sent);
                match remote_result(result) {
                    Ok(pending) => pending,
                    Err(failure) if not_sent => return Rejected(failure),
                    Err(failure) => return OutcomeUnknown(failure),
                }
            }
            Err(failure) => return Rejected(failure),
        };
        let (Some(id), Some(node)) = (
            pending.id.filter(|id| *id > 0),
            pending.node_id.as_deref().filter(|node| !node.is_empty()),
        ) else {
            return OutcomeUnknown(invalid("pending review creation omitted its identity"));
        };
        let submitted = async {
            validate_pending_review(&pending, request, id, node, commit, &marker)?;
            let members = self.pending_members_at(repository, number, id).await?;
            let existing = members.len().checked_sub(comments.len()).filter(|count| *count <= targets.len())
                .ok_or_else(|| invalid("pending GitHub review membership differs from the captured prefix"))?;
            validate_review_members(&members, comments, &targets[..existing])?;
            for (index, target) in targets.iter().enumerate().skip(existing) {
                let value: ReviewGraph = remote_result(self.review_json_at(request, "graphql".into(), "POST", Some(ReviewBody::ThreadMutation(GraphQuery {
                    query: "mutation($input:AddPullRequestReviewThreadReplyInput!){addPullRequestReviewThreadReply(input:$input){comment{databaseId body viewerDidAuthor pullRequestReview{id} replyTo{databaseId}}}}",
                    variables: MutationVariables { input:ThreadReplyInput {
                        pull_request_review_id:node, pull_request_review_thread_id:&target.thread, body:target.body,
                        client_mutation_id:format!("{}:{index}",request.operation_id),
                    }},
                }))).await)?;
                let confirmed = value.data.and_then(|data|data.add_pull_request_review_thread_reply).and_then(|mutation|mutation.comment)
                    .ok_or_else(|| invalid("GitHub did not confirm the pending review reply"))?;
                if confirmed.body.as_deref() != Some(target.body)
                    || confirmed.pull_request_review.as_ref().and_then(|review|review.id.as_deref()) != Some(node)
                    || confirmed.reply_to.and_then(|reply|reply.database_id) != Some(target.root_comment_id)
                    || confirmed.viewer_did_author != Some(true)
                {
                    return Err(invalid("GitHub pending reply differs from the captured reply"));
                }
            }
            let observed = remote_result(self.review_json_at(
                request, format!("{review_path}/{id}"), "GET", None,
            ).await)?;
            validate_pending_review(&observed, request, id, node, commit, &marker)?;
            let members = self.pending_members_at(repository, number, id).await?;
            validate_review_members(&members, comments, &targets)?;
            self.validate_review_write_at(request.clone()).await?;
            let actor = self.read_actor(repository.clone()).await?;
            if actor.node_id != request.actor_node_id {
                return Err(invalid("authenticated actor changed before publishing the pending review"));
            }
            let value: ReviewReceipt = remote_result(self.review_json_at(
                request, format!("{review_path}/{id}/events"), "POST", Some(ReviewBody::Submit {body:summary,event:Some(event),comments:None,commit_id:None}),
            ).await)?;
            if !matches!(&value, ReviewReceipt::Review(record) if record.id == Some(id) && record.commit_id.as_deref()==Some(commit) && record.actor()==Some(request.actor_node_id.as_str()))
            {
                return Err(invalid("submitted pending review differs from the captured review"));
            }
            validate_confirmation(&value, request)?;
            let members = self.pending_members_at(repository, number, id).await?;
            validate_review_members(&members, comments, &targets)?;
            Ok(value)
        }.await;
        match submitted {
            Ok(value) => Confirmed(value),
            Err(mut failure) => {
                failure.message = format!("GitHub review {id}: {}", failure.message);
                OutcomeUnknown(failure)
            }
        }
    }

    /// Find an unfinished attempt of the same immutable capture without adopting someone else's draft.
    async fn matching_pending_review(
        &self,
        request: &ReviewMutationRequest,
        marker: &str,
    ) -> Result<Option<RestReview>, RemoteFailure> {
        use crate::review_api::{GithubReviewRemote, ReviewReadRequest, ReviewSection};

        let mut cursor = None;
        let mut seen = std::collections::BTreeSet::new();
        loop {
            let page = self
                .read_review(ReviewReadRequest {
                    repository: request.resource.repository.clone(),
                    number: request.resource.number,
                    view: ReviewSection::Reviews,
                    cursor,
                })
                .await?;
            for review in page.records {
                let crate::review_api::ReviewRecord::Review(review) = review else {
                    continue;
                };
                if review.state.as_deref() == Some("PENDING")
                    && review.user.as_ref().and_then(|user| user.node_id.as_ref())
                        == Some(&request.actor_node_id)
                {
                    if review.body.as_deref() != Some(marker) {
                        return Err(invalid(
                            "GitHub already has a different pending review for this account",
                        ));
                    }
                    return Ok(Some(RestReview {
                        html_url: None,
                        anchor: None,
                        id: match review.id {
                            crate::review_api::ReviewId::Number(id) => Some(id),
                            crate::review_api::ReviewId::String(_) => None,
                        },
                        node_id: review.node_id,
                        state: review.state,
                        body: review.body,
                        commit_id: review.commit_id,
                        user: review.user.map(|user| RepositoryNode {
                            node_id: user.node_id,
                        }),
                        issue_url: None,
                        pull_request_url: None,
                        in_reply_to_id: None,
                    }));
                }
            }
            let Some(next) = page.next_cursor else {
                return Ok(None);
            };
            if !seen.insert(next.clone()) {
                return Err(invalid("GitHub review cursor did not advance"));
            }
            cursor = Some(next);
        }
    }

    async fn review_json_at<Response: DeserializeOwned>(
        &self,
        request: &ReviewMutationRequest,
        endpoint: String,
        method: &'static str,
        body: Option<ReviewBody<'_>>,
    ) -> Result<Result<Response, RemoteFailure>> {
        let method =
            reqwest::Method::from_bytes(method.as_bytes()).map_err(GithubError::HttpMethod)?;
        let hostname = request.resource.repository.hostname();
        let api_request = match (endpoint.as_str(), &body) {
            ("graphql", Some(payload)) => ApiRequest::graphql(hostname, payload),
            (_, Some(body)) => ApiRequest::get(hostname, endpoint)
                .with_method(method)
                .with_json(body),
            (_, None) => ApiRequest::get(hostname, endpoint).with_method(method),
        };
        self.send(api_request, |response| {
            if response.status.is_success() && response.body.is_empty() {
                return Response::deserialize(serde::de::value::UnitDeserializer::<
                    serde::de::value::Error,
                >::new())
                .map_err(|error| invalid(error.to_string()).with_source(error));
            }
            response.into_json()
        })
        .await
    }

    async fn validate_review_write_at(
        &self,
        request: ReviewMutationRequest,
    ) -> Result<(), RemoteFailure> {
        request
            .validate()
            .map_err(|error| invalid(error.to_string()).with_source(error))?;
        if matches!(&request.mutation, ReviewMutation::HeaderEdit { .. }) {
            // The planner needs the same complete metadata to validate and order lifecycle steps.
            return Ok(());
        }
        let prefix = format!("repos/{}", request.resource.repository.repository_name());
        let number = request.resource.number;
        if let ReviewMutation::PullRequestCreate {
            repository_node_id,
            base,
            head,
            head_commit,
            ..
        } = &request.mutation
        {
            let repository: RepositoryNode = remote_result(
                self.review_json_at(&request, prefix.clone(), "GET", None)
                    .await,
            )?;
            if repository.node_id.as_ref() != Some(repository_node_id) {
                return Err(invalid("creation repository identity changed"));
            }
            for (branch, expected) in [(base, None), (head, Some(head_commit))] {
                let endpoint = format!("{prefix}/git/ref/heads/{}", encode_component(branch));
                let observed: BranchRef =
                    remote_result(self.review_json_at(&request, endpoint, "GET", None).await)?;
                if observed.r#ref.as_deref() != Some(format!("refs/heads/{branch}").as_str())
                    || observed
                        .object
                        .as_ref()
                        .and_then(|object| object.r#type.as_deref())
                        != Some("commit")
                    || expected.is_some_and(|expected| {
                        observed
                            .object
                            .as_ref()
                            .and_then(|object| object.sha.as_ref())
                            != Some(expected)
                    })
                {
                    return Err(invalid(
                        "creation branch or head commit changed after capture",
                    ));
                }
            }
            return Ok(());
        }
        if matches!(
            request.mutation,
            ReviewMutation::NotificationRead
                | ReviewMutation::NotificationDone
                | ReviewMutation::NotificationUnsubscribe
        ) {
            let thread: Notification = remote_result(
                self.review_json_at(
                    &request,
                    format!("notifications/threads/{number}"),
                    "GET",
                    None,
                )
                .await,
            )?;
            if thread
                .repository
                .and_then(|repository| repository.full_name)
                .is_none_or(|name| {
                    !name.eq_ignore_ascii_case(&request.resource.repository.repository_name())
                })
            {
                return Err(invalid("notification belongs to another repository"));
            }
            return Ok(());
        }
        let issue = request.resource.kind == RecoveryResourceKind::Issue;
        let parent: ReviewParent = remote_result(
            self.review_json_at(
                &request,
                format!(
                    "{prefix}/{}/{number}",
                    if issue { "issues" } else { "pulls" }
                ),
                "GET",
                None,
            )
            .await,
        )?;
        if parent.number != Some(number) || (issue && parent.pull_request.is_some()) {
            return Err(invalid("remote parent identity changed"));
        }
        let expected_node = match &request.mutation {
            ReviewMutation::PullRequestEdit { node_id, .. }
            | ReviewMutation::PullRequestTransition { node_id, .. }
            | ReviewMutation::PullRequestStep { node_id, .. }
            | ReviewMutation::PullRequestObserve { node_id } => Some(node_id),
            _ => request.parent_node_id.as_ref(),
        };
        if expected_node.is_some_and(|node_id| parent.node_id.as_ref() != Some(node_id)) {
            return Err(invalid("remote parent node identity changed"));
        }
        let commit = match &request.mutation {
            ReviewMutation::InlineCreate { commit_id, .. }
            | ReviewMutation::PendingReviewCreate { commit_id }
            | ReviewMutation::PendingReviewComment { commit_id, .. } => Some(commit_id),
            ReviewMutation::ReviewSubmit {
                commit_id: Some(commit_id),
                ..
            } => Some(commit_id),
            _ => None,
        };
        if commit.is_some_and(|commit| {
            parent.head.as_ref().and_then(|head| head.sha.as_deref()) != Some(commit.as_str())
        }) {
            return Err(invalid("pull request head changed after capture"));
        }
        let comment = match request.mutation {
            ReviewMutation::ConversationEdit { comment_id, .. }
            | ReviewMutation::ConversationDelete { comment_id } => Some((comment_id, true, true)),
            ReviewMutation::InlineEdit { comment_id, .. }
            | ReviewMutation::InlineDelete { comment_id } => Some((comment_id, false, true)),
            ReviewMutation::ReplyCreate {
                parent_comment_id, ..
            } => Some((parent_comment_id, false, false)),
            _ => None,
        };
        if let Some((id, conversation, owned)) = comment {
            let observed: RestReview = remote_result(
                self.review_json_at(
                    &request,
                    format!(
                        "{prefix}/{}/comments/{id}",
                        if conversation { "issues" } else { "pulls" }
                    ),
                    "GET",
                    None,
                )
                .await,
            )?;
            if observed.id != Some(id) || !observed.belongs_to(&request, conversation) {
                return Err(invalid("comment identity or parent changed"));
            }
            if owned && observed.actor() != Some(request.actor_node_id.as_str()) {
                return Err(invalid("comment is not authored by the captured actor"));
            }
        }
        if let ReviewMutation::ReviewSubmit {
            pending_review_id: Some(id),
            ..
        } = request.mutation
        {
            let observed: RestReview = remote_result(
                self.review_json_at(
                    &request,
                    format!("{prefix}/pulls/{number}/reviews/{id}"),
                    "GET",
                    None,
                )
                .await,
            )?;
            if observed.id != Some(id)
                || observed.state.as_deref() != Some("PENDING")
                || observed.actor() != Some(request.actor_node_id.as_str())
            {
                return Err(invalid("pending review identity, state, or actor changed"));
            }
            if let ReviewMutation::ReviewSubmit {
                pending_comment: Some(ref captured),
                ..
            } = request.mutation
            {
                let observed = self
                    .pending_members_at(&request.resource.repository, number, id)
                    .await?;
                if &observed != captured {
                    return Err(invalid(
                        "pending review membership or text changed after capture",
                    ));
                }
            }
        }
        if let ReviewMutation::PendingReviewComment {
            ref review_node_id, ..
        } = request.mutation
        {
            let body = ReviewBody::PendingQuery(GraphQuery {
                query: "query($id:ID!){node(id:$id){... on PullRequestReview{id state author{... on User{id}} pullRequest{number repository{nameWithOwner}}}}}",
                variables: NodeVariables { id: review_node_id },
            });
            let observed: ReviewGraph = remote_result(
                self.review_json_at(&request, "graphql".into(), "POST", Some(body))
                    .await,
            )?;
            let review = observed
                .data
                .and_then(|data| data.node)
                .ok_or_else(|| invalid("pending review is missing"))?;
            if review.id.as_ref() != Some(review_node_id)
                || review.state.as_deref() != Some("PENDING")
                || review.author.as_ref().and_then(|author| author.id.as_ref())
                    != Some(&request.actor_node_id)
                || review.pull_request.as_ref().and_then(|pull| pull.number) != Some(number)
                || review
                    .pull_request
                    .and_then(|pull| pull.repository)
                    .and_then(|repo| repo.name_with_owner)
                    .is_none_or(|name| {
                        !name.eq_ignore_ascii_case(&request.resource.repository.repository_name())
                    })
            {
                return Err(invalid(
                    "pending review identity, parent, state, or actor changed",
                ));
            }
        }
        Ok(())
    }

    async fn mutate_review_at(&self, request: ReviewMutationRequest) -> ReviewMutationOutcome {
        use crate::pull_request::{
            PullRequestEdit, PullRequestMutation, PullRequestMutationOutcome, PullRequestTarget,
        };
        use crate::review_mutation::PullRequestAction;
        if let ReviewMutation::HeaderEdit { edit } = &request.mutation {
            return self.mutate_header(&request, edit).await;
        }
        if let ReviewMutation::ReviewSubmit {
            commit_id: Some(commit),
            body,
            event,
            comment,
            reply,
            ..
        } = &request.mutation
            && !reply.is_empty()
        {
            return self
                .submit_review_with_replies(&request, commit, body, *event, comment, reply)
                .await;
        }
        let native_pr = match &request.mutation {
            ReviewMutation::PullRequestEdit {
                node_id,
                title,
                body,
            } => Some((
                node_id,
                PullRequestMutation::Edit(Box::new(PullRequestEdit {
                    title: title.clone(),
                    body: body.clone(),
                })),
            )),
            ReviewMutation::PullRequestStep { node_id, action } => Some((
                node_id,
                match action {
                    PullRequestAction::Close => PullRequestMutation::Close,
                    PullRequestAction::Reopen => PullRequestMutation::Reopen,
                    PullRequestAction::Draft => PullRequestMutation::Draft,
                    PullRequestAction::Ready => PullRequestMutation::Ready,
                },
            )),
            _ => None,
        };
        if let Some((node_id, mutation)) = native_pr {
            let target = PullRequestTarget {
                repository: request.resource.repository.clone(),
                number: request.resource.number,
                node_id: node_id.clone(),
            };
            return match self.mutate_pr(target, mutation).await {
                PullRequestMutationOutcome::Confirmed(state) => {
                    match validate_pull_request(&state, &request.mutation) {
                        Ok(()) => {
                            ReviewMutationOutcome::Confirmed(ReviewReceipt::PullRequest(state))
                        }
                        Err(failure) => ReviewMutationOutcome::OutcomeUnknown(failure),
                    }
                }
                PullRequestMutationOutcome::Rejected(failure) => {
                    ReviewMutationOutcome::Rejected(failure)
                }
                PullRequestMutationOutcome::Uncertain(failure) => {
                    ReviewMutationOutcome::OutcomeUnknown(failure)
                }
            };
        }
        if let ReviewMutation::PullRequestObserve { node_id } = &request.mutation {
            let target = PullRequestTarget {
                repository: request.resource.repository.clone(),
                number: request.resource.number,
                node_id: node_id.clone(),
            };
            return match self.read_pr(target, false).await {
                Ok(result) => ReviewMutationOutcome::Confirmed(ReviewReceipt::PullRequest(result)),
                Err(failure) => ReviewMutationOutcome::Rejected(failure),
            };
        }
        let prefix = format!("repos/{}", request.resource.repository.repository_name());
        let number = request.resource.number;
        let pull = format!("{prefix}/pulls/{number}");
        let (endpoint, method, body) = match &request.mutation {
            ReviewMutation::PullRequestCreate {
                title,
                body,
                base,
                head,
                draft,
                ..
            } => (
                format!("{prefix}/pulls"),
                "POST",
                Some(ReviewBody::Create {
                    title,
                    body,
                    base,
                    head,
                    draft: *draft,
                }),
            ),
            ReviewMutation::HeaderEdit { .. }
            | ReviewMutation::PullRequestTransition { .. }
            | ReviewMutation::ReviewerChange { .. }
            | ReviewMutation::MilestoneCreateAndAssign { .. }
            | ReviewMutation::MilestoneAssignCreated
            | ReviewMutation::PullRequestStep { .. }
            | ReviewMutation::PullRequestEdit { .. }
            | ReviewMutation::PullRequestObserve { .. } => {
                return ReviewMutationOutcome::Rejected(invalid(
                    "PR mutation requires its validated native plan",
                ));
            }
            ReviewMutation::ConversationCreate { body } => (
                format!("{prefix}/issues/{number}/comments"),
                "POST",
                Some(ReviewBody::Comment { body }),
            ),
            ReviewMutation::InlineCreate {
                body,
                path,
                line,
                side,
                commit_id,
                start_line,
                start_side,
            } => {
                let payload = Some(ReviewBody::Inline {
                    body,
                    path,
                    line: *line,
                    side: *side,
                    commit_id,
                    start_line: *start_line,
                    start_side: *start_side,
                });
                (format!("{pull}/comments"), "POST", payload)
            }
            ReviewMutation::ReplyCreate {
                body,
                parent_comment_id,
            } => (
                format!("{pull}/comments/{parent_comment_id}/replies"),
                "POST",
                Some(ReviewBody::Comment { body }),
            ),
            ReviewMutation::PendingReviewCreate { commit_id } => (
                format!("{pull}/reviews"),
                "POST",
                Some(ReviewBody::Pending { commit_id }),
            ),
            ReviewMutation::PendingReviewComment {
                body,
                review_node_id,
                path,
                position,
                commit_id,
            } => (
                "graphql".into(),
                "POST",
                Some(ReviewBody::CommentMutation(GraphQuery {
                    query: "mutation($input:AddPullRequestReviewCommentInput!){addPullRequestReviewComment(input:$input){comment{id databaseId body viewerDidAuthor path position author{login} pullRequestReview{id}}}}",
                    variables: MutationVariables {
                        input: PendingCommentInput {
                            pull_request_review_id: review_node_id,
                            body,
                            path,
                            position: *position,
                            commit_id,
                        },
                    },
                })),
            ),
            ReviewMutation::ReviewSubmit {
                body,
                event,
                pending_review_id,
                commit_id,
                comment,
                ..
            } => {
                let payload = Some(ReviewBody::Submit {
                    body,
                    event: Some(*event),
                    comments: (!comment.is_empty()).then_some(comment),
                    commit_id: commit_id.as_deref().filter(|_| pending_review_id.is_none()),
                });
                (
                    pending_review_id.map_or_else(
                        || format!("{pull}/reviews"),
                        |id| format!("{pull}/reviews/{id}/events"),
                    ),
                    "POST",
                    payload,
                )
            }
            ReviewMutation::ConversationEdit { comment_id, body } => (
                format!("{prefix}/issues/comments/{comment_id}"),
                "PATCH",
                Some(ReviewBody::Comment { body }),
            ),
            ReviewMutation::InlineEdit { comment_id, body } => (
                format!("{prefix}/pulls/comments/{comment_id}"),
                "PATCH",
                Some(ReviewBody::Comment { body }),
            ),
            ReviewMutation::ConversationDelete { comment_id } => (
                format!("{prefix}/issues/comments/{comment_id}"),
                "DELETE",
                None,
            ),
            ReviewMutation::InlineDelete { comment_id } => (
                format!("{prefix}/pulls/comments/{comment_id}"),
                "DELETE",
                None,
            ),
            ReviewMutation::ReviewerAdd { reviewer, team } => (
                format!("{pull}/requested_reviewers"),
                "POST",
                Some(ReviewBody::Reviewers {
                    reviewers: reviewer,
                    team_reviewers: team,
                }),
            ),
            ReviewMutation::ReviewerRemove { reviewer, team } => (
                format!("{pull}/requested_reviewers"),
                "DELETE",
                Some(ReviewBody::Reviewers {
                    reviewers: reviewer,
                    team_reviewers: team,
                }),
            ),
            ReviewMutation::MilestoneAssign { milestone_number } => (
                format!("{prefix}/issues/{number}"),
                "PATCH",
                Some(ReviewBody::Milestone {
                    milestone: *milestone_number,
                }),
            ),
            ReviewMutation::MilestoneCreate { title } => (
                format!("{prefix}/milestones"),
                "POST",
                Some(ReviewBody::CreateMilestone { title }),
            ),
            ReviewMutation::IssueEdit { title, body, .. } => (
                format!("{prefix}/issues/{number}"),
                "PATCH",
                Some(ReviewBody::Edit {
                    title: title.as_deref(),
                    body: body.as_deref(),
                }),
            ),
            ReviewMutation::IssueAssigneeAdd { assignee } => (
                format!("{prefix}/issues/{number}/assignees"),
                "POST",
                Some(ReviewBody::Assignees {
                    assignees: assignee,
                }),
            ),
            ReviewMutation::IssueAssigneeRemove { assignee } => (
                format!("{prefix}/issues/{number}/assignees"),
                "DELETE",
                Some(ReviewBody::Assignees {
                    assignees: assignee,
                }),
            ),
            ReviewMutation::NotificationRead => {
                (format!("notifications/threads/{number}"), "PATCH", None)
            }
            ReviewMutation::NotificationDone => {
                (format!("notifications/threads/{number}"), "DELETE", None)
            }
            ReviewMutation::NotificationUnsubscribe => (
                format!("notifications/threads/{number}/subscription"),
                "DELETE",
                None,
            ),
        };
        let response = self.review_json_at(&request, endpoint, method, body).await;
        let not_started = response.as_ref().err().is_some_and(request_not_sent);
        let response = match remote_result(response) {
            Ok(_)
                if matches!(
                    request.mutation,
                    ReviewMutation::ReviewerAdd { .. } | ReviewMutation::ReviewerRemove { .. }
                ) =>
            {
                remote_result(
                    self.review_json_at(
                        &request,
                        format!("{pull}/requested_reviewers"),
                        "GET",
                        None,
                    )
                    .await,
                )
            }
            result => result,
        };
        match response {
            Ok(value) => match validate_confirmation(&value, &request) {
                Ok(review_id) => match self
                    .validate_submitted_members_at(&request, review_id)
                    .await
                {
                    Ok(()) => ReviewMutationOutcome::Confirmed(value),
                    Err(failure) => ReviewMutationOutcome::OutcomeUnknown(failure),
                },
                Err(failure) => ReviewMutationOutcome::OutcomeUnknown(failure),
            },
            Err(failure) if not_started => ReviewMutationOutcome::Rejected(failure),
            Err(failure) => ReviewMutationOutcome::OutcomeUnknown(failure),
        }
    }
}

/// Select the steps required to reach the requested PR state.
pub(super) fn lifecycle_actions(
    current: crate::pull_request::PullRequestLifecycle,
    draft: bool,
    desired: crate::pull_request::DesiredPullRequestState,
) -> Result<Vec<crate::review_mutation::PullRequestAction>, RemoteFailure> {
    use crate::pull_request::{DesiredPullRequestState, PullRequestLifecycle};
    use crate::review_mutation::PullRequestAction;
    if current == PullRequestLifecycle::Merged {
        return Err(invalid("merged pull request cannot change lifecycle"));
    }
    let mut plan = Vec::new();
    if desired == DesiredPullRequestState::Closed {
        if current != PullRequestLifecycle::Closed {
            plan.push(PullRequestAction::Close);
        }
    } else {
        if current == PullRequestLifecycle::Closed {
            plan.push(PullRequestAction::Reopen);
        }
        if desired == DesiredPullRequestState::Draft && !draft {
            plan.push(PullRequestAction::Draft);
        }
        if desired == DesiredPullRequestState::Open && draft {
            plan.push(PullRequestAction::Ready);
        }
    }
    Ok(plan)
}

fn validate_pending_review(
    review: &RestReview,
    request: &ReviewMutationRequest,
    id: u64,
    node: &str,
    commit: &str,
    marker: &str,
) -> Result<(), RemoteFailure> {
    if review.state.as_deref() != Some("PENDING")
        || review.id != Some(id)
        || review.node_id.as_deref() != Some(node)
        || review.commit_id.as_deref() != Some(commit)
        || review.body.as_deref() != Some(marker)
        || review.actor() != Some(request.actor_node_id.as_str())
    {
        return Err(invalid(
            "pending review identity, actor, or state differs from the captured review",
        ));
    }
    Ok(())
}

fn review_capture_marker(request: &ReviewMutationRequest) -> String {
    use sha2::{Digest, Sha256};
    // A new explicit submit may resume the same private draft after the previous outcome was closed.
    let capture = serde_json::to_vec(&(
        &request.resource,
        &request.parent_node_id,
        &request.actor_node_id,
        &request.mutation,
    ))
    .expect("serialize the immutable GitHub review capture");
    format!(
        "<!-- Forge pending review {:x} -->",
        Sha256::digest(capture)
    )
}

/// Get the GitHub spelling used in inline comment receipts.
fn side_name(side: DiffSide) -> &'static str {
    match side {
        DiffSide::Left => "LEFT",
        DiffSide::Right => "RIGHT",
    }
}

fn validate_review_members(
    observed: &[PendingReviewMember],
    comments: &[ReviewSubmissionComment],
    replies: &[ReviewReplyTarget<'_>],
) -> Result<(), RemoteFailure> {
    if observed.len() != comments.len() + replies.len() {
        return Err(invalid("GitHub review membership differs from capture"));
    }
    let mut inline = observed.iter().filter(|item| item.in_reply_to.is_none());
    for captured in comments {
        let matched = inline.next().is_some_and(|item| {
            item.body == captured.body
                && item.path == captured.path
                && item.line == Some(captured.line)
                && item.side.as_deref() == Some(side_name(captured.side))
        });
        if !matched {
            return Err(invalid("GitHub review inline comments differ from capture"));
        }
    }
    if inline.next().is_some() {
        return Err(invalid("GitHub review has an uncaptured inline comment"));
    }
    let mut actual: Vec<_> = observed
        .iter()
        .filter_map(|item| item.in_reply_to.map(|parent| (parent, item.body.as_str())))
        .collect();
    let mut expected: Vec<_> = replies
        .iter()
        .map(|item| (item.root_comment_id, item.body))
        .collect();
    actual.sort_unstable();
    expected.sort_unstable();
    if actual != expected {
        return Err(invalid("GitHub review replies differ from capture"));
    }
    Ok(())
}

fn validate_pull_request(
    observed: &crate::pull_request::PullRequestState,
    mutation: &ReviewMutation,
) -> Result<(), RemoteFailure> {
    use crate::pull_request::{DesiredPullRequestState, PullRequestLifecycle};
    use crate::review_mutation::PullRequestAction;
    let open = observed.state == PullRequestLifecycle::Open;
    let matches = match mutation {
        ReviewMutation::PullRequestTransition { desired, .. } => match desired {
            DesiredPullRequestState::Closed => observed.state == PullRequestLifecycle::Closed,
            DesiredPullRequestState::Open => open && !observed.is_draft,
            DesiredPullRequestState::Draft => open && observed.is_draft,
        },
        ReviewMutation::PullRequestStep { action, .. } => match action {
            PullRequestAction::Close => observed.state == PullRequestLifecycle::Closed,
            PullRequestAction::Reopen => open,
            PullRequestAction::Ready => open && !observed.is_draft,
            PullRequestAction::Draft => open && observed.is_draft,
        },
        ReviewMutation::PullRequestEdit { title, body, .. } => {
            title
                .as_ref()
                .is_none_or(|title| observed.title.as_ref() == Some(title))
                && body
                    .as_ref()
                    .is_none_or(|body| observed.body.as_ref() == Some(body))
        }
        _ => false,
    };
    if !matches {
        return Err(invalid(
            "remote response does not confirm the captured mutation target",
        ));
    }
    Ok(())
}

impl CreatedPullRequest {
    fn confirms(&self, request: &ReviewMutationRequest) -> bool {
        let ReviewMutation::PullRequestCreate {
            repository_node_id,
            title,
            body,
            base,
            head,
            head_commit,
            draft,
        } = &request.mutation
        else {
            return false;
        };
        (1..=i32::MAX as u64).contains(&self.number)
            && !self.node_id.is_empty()
            && self.title == *title
            && self.body.as_deref().unwrap_or_default() == body.as_str()
            && self.draft == *draft
            && self.base.r#ref == *base
            && self.head.r#ref.as_ref() == Some(head)
            && self.head.sha.as_ref() == Some(head_commit)
            && self.base.repo.node_id.as_ref() == Some(repository_node_id)
            && self.user.node_id.as_ref() == Some(&request.actor_node_id)
    }
}

/// Validate the receipt in place and return the submitted review ID for membership checks.
fn validate_confirmation(
    value: &ReviewReceipt,
    request: &ReviewMutationRequest,
) -> Result<Option<u64>, RemoteFailure> {
    let mut review_id = None;
    let mismatch = || invalid("remote response does not confirm the captured mutation target");
    let matches = match &request.mutation {
        ReviewMutation::PullRequestCreate { .. } => {
            if !matches!(value, ReviewReceipt::Created(created) if created.confirms(request)) {
                return Err(invalid(
                    "PR creation confirmation changed captured identity or text",
                ));
            }
            true
        }
        ReviewMutation::PendingReviewComment {
            body,
            review_node_id,
            ..
        } => {
            let ReviewReceipt::Pending(graph) = value else {
                return Err(mismatch());
            };
            let comment = graph
                .data
                .as_ref()
                .and_then(|data| data.add_pull_request_review_comment.as_ref())
                .and_then(|mutation| mutation.comment.as_ref())
                .ok_or_else(|| invalid("pending comment response is missing"))?;
            if comment.body.as_ref() != Some(body)
                || comment.viewer_did_author != Some(true)
                || comment
                    .pull_request_review
                    .as_ref()
                    .and_then(|review| review.id.as_ref())
                    != Some(review_node_id)
            {
                return Err(invalid(
                    "pending comment confirmation changed capture identity",
                ));
            }
            true
        }
        ReviewMutation::ReviewerAdd { reviewer, team }
        | ReviewMutation::ReviewerRemove { reviewer, team } => {
            let expected_present = matches!(request.mutation, ReviewMutation::ReviewerAdd { .. });
            let ReviewReceipt::Requested(requested) = value else {
                return Err(mismatch());
            };
            reviewer.iter().all(|name| {
                requested
                    .users
                    .iter()
                    .any(|user| user.login.eq_ignore_ascii_case(name))
                    == expected_present
            }) && team.iter().all(|name| {
                requested
                    .teams
                    .iter()
                    .any(|team| team.slug.eq_ignore_ascii_case(name))
                    == expected_present
            })
        }
        ReviewMutation::ConversationCreate { body }
        | ReviewMutation::InlineCreate { body, .. }
        | ReviewMutation::ReplyCreate { body, .. }
        | ReviewMutation::ConversationEdit { body, .. }
        | ReviewMutation::InlineEdit { body, .. }
        | ReviewMutation::ReviewSubmit { body, .. } => {
            let changed =
                || invalid("remote write confirmation does not match captured body and actor");
            let ReviewReceipt::Review(record) = value else {
                return Err(changed());
            };
            if record.body.as_ref() != Some(body)
                || record.actor() != Some(request.actor_node_id.as_str())
                || record.id.is_none_or(|id| id == 0)
            {
                return Err(changed());
            }
            match &request.mutation {
                ReviewMutation::ConversationCreate { .. }
                    if request.resource.kind == RecoveryResourceKind::Issue =>
                {
                    record.belongs_to(request, true)
                        && record.node_id.as_ref().is_some_and(|id| !id.is_empty())
                        && record.html_url.as_ref().is_some_and(|url| !url.is_empty())
                }
                ReviewMutation::InlineCreate {
                    path,
                    line,
                    commit_id,
                    side,
                    start_line,
                    start_side,
                    ..
                } => {
                    let anchor = record.anchor.as_ref().ok_or_else(mismatch)?;
                    anchor.path == *path
                        && anchor.line == u64::from(*line)
                        && record.commit_id.as_ref() == Some(commit_id)
                        && anchor.side == side_name(*side)
                        && start_line.is_none_or(|line| anchor.start_line == Some(u64::from(line)))
                        && start_side.is_none_or(|side| {
                            anchor.start_side.as_deref() == Some(side_name(side))
                        })
                }
                ReviewMutation::ReplyCreate {
                    parent_comment_id, ..
                } => record.in_reply_to_id == Some(*parent_comment_id),
                ReviewMutation::ConversationEdit { comment_id, .. }
                | ReviewMutation::InlineEdit { comment_id, .. } => record.id == Some(*comment_id),
                ReviewMutation::ReviewSubmit {
                    event,
                    pending_review_id,
                    ..
                } => {
                    review_id = record.id;
                    let expected = match event {
                        ReviewEvent::Approve => "APPROVED",
                        ReviewEvent::RequestChanges => "CHANGES_REQUESTED",
                        ReviewEvent::Comment => "COMMENTED",
                    };
                    record.state.as_deref() == Some(expected)
                        && pending_review_id.is_none_or(|id| record.id == Some(id))
                }
                _ => true,
            }
        }
        ReviewMutation::PendingReviewCreate { commit_id } => {
            let ReviewReceipt::Review(review) = value else {
                return Err(mismatch());
            };
            review.state.as_deref() == Some("PENDING")
                && review.commit_id.as_ref() == Some(commit_id)
                && review.actor() == Some(request.actor_node_id.as_str())
                && review.id.is_some_and(|id| id > 0)
        }
        ReviewMutation::MilestoneCreate { title } => {
            let ReviewReceipt::Issue(milestone) = value else {
                return Err(mismatch());
            };
            milestone.title.as_ref() == Some(title) && milestone.number > 0
        }
        ReviewMutation::MilestoneAssign { .. }
        | ReviewMutation::IssueEdit { .. }
        | ReviewMutation::IssueAssigneeAdd { .. }
        | ReviewMutation::IssueAssigneeRemove { .. } => {
            let ReviewReceipt::Issue(issue) = value else {
                return Err(mismatch());
            };
            issue.number == request.resource.number
                && match &request.mutation {
                    ReviewMutation::MilestoneAssign { milestone_number } => {
                        issue
                            .milestone
                            .as_ref()
                            .and_then(|milestone| milestone.number)
                            == *milestone_number
                    }
                    ReviewMutation::IssueEdit {
                        title,
                        body,
                        add_assignees,
                        remove_assignees,
                    } => {
                        title
                            .as_ref()
                            .is_none_or(|title| issue.title.as_ref() == Some(title))
                            && body
                                .as_ref()
                                .is_none_or(|body| issue.body.as_ref() == Some(body))
                            && confirm_assignees(issue, add_assignees, remove_assignees)
                    }
                    ReviewMutation::IssueAssigneeAdd { assignee } => {
                        confirm_assignees(issue, assignee, &[])
                    }
                    ReviewMutation::IssueAssigneeRemove { assignee } => {
                        confirm_assignees(issue, &[], assignee)
                    }
                    _ => false,
                }
        }
        _ => true,
    };
    if !matches {
        return Err(mismatch());
    }
    Ok(review_id)
}

fn confirm_assignees(value: &IssueReceipt, added: &[String], removed: &[String]) -> bool {
    if added.is_empty() && removed.is_empty() {
        return true;
    }
    let Some(assignee) = value.assignees.as_ref() else {
        return false;
    };
    let mut login = std::collections::HashSet::new();
    for entry in assignee {
        let Some(name) = entry.login.as_deref() else {
            return false;
        };
        login.insert(name.to_ascii_lowercase());
    }
    added
        .iter()
        .all(|name| login.contains(&name.to_ascii_lowercase()))
        && removed
            .iter()
            .all(|name| !login.contains(&name.to_ascii_lowercase()))
}

/// Encode one REST path component without allowing embedded separators.
pub(super) fn encode_component(value: &str) -> String {
    let mut encoded = String::with_capacity(value.len());
    for byte in value.bytes() {
        if byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_' | b'.' | b'~') {
            encoded.push(char::from(byte));
        } else {
            use std::fmt::Write;
            write!(encoded, "%{byte:02X}").expect("string write");
        }
    }
    encoded
}

/// Describe invalid input or a mismatched response from the GitHub API.
pub(super) fn invalid(message: impl Into<String>) -> RemoteFailure {
    RemoteFailure {
        source: None,
        kind: RemoteFailureKind::InvalidResponse,
        message: message.into(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn draft_creation_confirmation_accepts_null_only_for_a_blank_body() {
        let head_commit = "a".repeat(40);
        let mut request = ReviewMutationRequest {
            parent_node_id: None,
            resource: crate::recovery::RecoveryResource {
                repository: crate::model::GithubRepositoryId::new("github.com", "owner", "repo")
                    .unwrap(),
                kind: crate::recovery::RecoveryResourceKind::Repository,
                number: 0,
            },
            operation_id: "create".into(),
            actor_node_id: "actor".into(),
            edit_sequence: Some(1),
            draft_target: Some("pr:create".into()),
            mutation: ReviewMutation::PullRequestCreate {
                repository_node_id: "repo".into(),
                title: "First commit".into(),
                body: String::new(),
                base: "main".into(),
                head: "feature".into(),
                head_commit: head_commit.clone(),
                draft: true,
            },
        };
        let mut receipt = CreatedPullRequest {
            html_url: None,
            number: 7,
            node_id: "pr".into(),
            title: "First commit".into(),
            body: None,
            draft: true,
            base: PullBase {
                r#ref: "main".into(),
                repo: RepositoryNode {
                    node_id: Some("repo".into()),
                },
            },
            head: PullHead {
                r#ref: Some("feature".into()),
                sha: Some(head_commit),
            },
            user: RepositoryNode {
                node_id: Some("actor".into()),
            },
        };
        assert!(receipt.confirms(&request));
        receipt.body = Some("".into());
        assert!(receipt.confirms(&request));
        let ReviewMutation::PullRequestCreate { body, .. } = &mut request.mutation else {
            unreachable!()
        };
        *body = "Template\n".into();
        receipt.body = None;
        assert!(!receipt.confirms(&request));
        receipt.body = Some("Template".into());
        assert!(!receipt.confirms(&request));
        receipt.body = Some("Template\n".into());
        assert!(receipt.confirms(&request));
    }

    #[test]
    fn pending_review_marker_binds_the_immutable_capture_across_explicit_attempts() {
        let mut request = ReviewMutationRequest {
            parent_node_id: Some("pr".into()),
            resource: crate::recovery::RecoveryResource {
                repository: crate::model::GithubRepositoryId::new("github.com", "owner", "repo")
                    .unwrap(),
                kind: crate::recovery::RecoveryResourceKind::PullRequest,
                number: 7,
            },
            operation_id: "first-attempt".into(),
            actor_node_id: "actor".into(),
            edit_sequence: Some(1),
            draft_target: Some("review:submission".into()),
            mutation: ReviewMutation::ReviewSubmit {
                body: "summary".into(),
                event: crate::review_mutation::ReviewEvent::Comment,
                pending_review_id: None,
                commit_id: Some("a".repeat(40)),
                pending_comment: Some(vec![]),
                comment: vec![],
                reply: vec![ReviewSubmissionReply {
                    parent_comment_id: 17,
                    body: "reply".into(),
                }],
            },
        };
        let marker = review_capture_marker(&request);
        request.operation_id = "later-attempt".into();
        request.edit_sequence = Some(5);
        assert_eq!(review_capture_marker(&request), marker);
        let ReviewMutation::ReviewSubmit { reply, .. } = &mut request.mutation else {
            unreachable!()
        };
        reply[0].body = "edited reply".into();
        assert_ne!(review_capture_marker(&request), marker);
    }

    #[test]
    fn review_membership_checks_reply_parent_and_exact_body_before_submission() {
        let comments = [ReviewSubmissionComment {
            body: "finding".into(),
            path: "file.rs".into(),
            line: 6,
            side: DiffSide::Right,
            start_line: None,
            start_side: None,
        }];
        let replies = [ReviewReplyTarget {
            thread: "thread".into(),
            root_comment_id: 17,
            body: "exact reply",
        }];
        let inline = PendingReviewMember {
            id: 21,
            node_id: "inline".into(),
            body: "finding".into(),
            path: "file.rs".into(),
            commit_id: "a".repeat(40),
            position: None,
            line: Some(6),
            side: Some("RIGHT".into()),
            in_reply_to: None,
        };
        let reply = PendingReviewMember {
            id: 22,
            node_id: "reply".into(),
            body: "exact reply".into(),
            in_reply_to: Some(17),
            ..inline.clone()
        };
        let mut observed = [inline, reply];
        assert!(validate_review_members(&observed, &comments, &replies).is_ok());
        assert!(validate_review_members(&observed[..1], &comments, &replies).is_err());
        observed[1].in_reply_to = Some(18);
        assert!(validate_review_members(&observed, &comments, &replies).is_err());
        observed[1].in_reply_to = Some(17);
        observed[1].body = "other reply".into();
        assert!(validate_review_members(&observed, &comments, &replies).is_err());
    }
}
