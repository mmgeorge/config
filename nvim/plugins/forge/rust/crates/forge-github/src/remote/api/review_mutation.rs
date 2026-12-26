use crate::error::{GithubError, Result};
use crate::recovery::RecoveryResourceKind;
use crate::review_api::RequestedReviewers;
use crate::review_mutation::ReviewEvent;
use serde::{Deserialize, Serialize, de::DeserializeOwned};

use super::{ApiRequest, GithubClient, remote_result, request_not_sent, request_refused};
use crate::remote::{RemoteError, RemoteFailureKind};
use crate::review_mutation::{
    ReviewMutation, ReviewMutationOutcome, ReviewMutationRequest, ReviewSubmissionComment,
};

#[derive(Serialize)]
#[serde(untagged)]
enum ReviewBody<'a> {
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
    Submit {
        body: &'a str,
        event: ReviewEvent,
        #[serde(skip_serializing_if = "Option::is_none")]
        commit_id: Option<&'a str>,
        #[serde(skip_serializing_if = "Option::is_none")]
        comments: Option<&'a [ReviewSubmissionComment]>,
    },
    Reviewers {
        reviewers: &'a [String],
        team_reviewers: &'a [String],
    },
}

/// GitHub returns the receipt itself, without a discriminant. Decode specific
/// shapes before the general REST review record.
#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(untagged)]
pub enum ReviewReceipt {
    /// Retain the complete observation that confirmed a header write.
    Header(Box<crate::header::HeaderValues>),
    PullRequest(crate::pull_request::PullRequestState),
    Created(Box<CreatedPullRequest>),
    Requested(RequestedReviewers),
    Review(Box<RestReview>),
    Empty,
}

impl ReviewReceipt {
    pub fn review(id: u64, state: Option<String>, body: Option<String>) -> Self {
        Self::Review(Box::new(RestReview {
            id: Some(id),
            state,
            body,
            node_id: None,
            html_url: None,
            commit_id: None,
            user: None,
            issue_url: None,
            pull_request_url: None,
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
    pub(crate) id: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    html_url: Option<String>,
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

impl GithubClient {
    pub(super) async fn plan_review_write_at(
        &self,
        request: ReviewMutationRequest,
    ) -> Result<Vec<ReviewMutation>, RemoteError> {
        if let ReviewMutation::HeaderEdit { edit } = &request.mutation {
            return self.header_plan(&request, edit).await;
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
        Ok(vec![request.mutation])
    }

    pub(super) async fn read_review_write_result_at(
        &self,
        request: ReviewMutationRequest,
        remote_id: u64,
    ) -> Result<ReviewReceipt, RemoteError> {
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
        let prefix = format!("repos/{}", request.resource.repository.repository_name());
        let number = request.resource.number;
        let (endpoint, conversation) = match request.mutation {
            ReviewMutation::ConversationCreate { .. } | ReviewMutation::ConversationEdit { .. } => {
                if request.resource.kind == RecoveryResourceKind::Issue {
                    self.validate_review_write_at(request.clone()).await?;
                }
                (format!("{prefix}/issues/comments/{remote_id}"), true)
            }
            ReviewMutation::ReviewSubmit { .. } => (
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
        validate_confirmation(&value, &request)?;
        Ok(value)
    }

    async fn review_json_at<Response: DeserializeOwned>(
        &self,
        request: &ReviewMutationRequest,
        endpoint: String,
        method: &'static str,
        body: Option<ReviewBody<'_>>,
    ) -> Result<Result<Response, RemoteError>> {
        let method =
            reqwest::Method::from_bytes(method.as_bytes()).map_err(GithubError::HttpMethod)?;
        let hostname = request.resource.repository.hostname();
        let mut api_request = ApiRequest::get(hostname, endpoint).with_method(method);
        if let Some(body) = &body {
            api_request = api_request.with_json(body);
        }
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

    pub(super) async fn validate_review_write_at(
        &self,
        request: ReviewMutationRequest,
    ) -> Result<(), RemoteError> {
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
                let reference: BranchRef =
                    remote_result(self.review_json_at(&request, endpoint, "GET", None).await)?;
                if reference.r#ref.as_deref() != Some(format!("refs/heads/{branch}").as_str())
                    || reference
                        .object
                        .as_ref()
                        .and_then(|object| object.r#type.as_deref())
                        != Some("commit")
                    || expected.is_some_and(|expected| {
                        reference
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
            ReviewMutation::PullRequestStep { node_id, .. } => Some(node_id),
            _ => request.parent_node_id.as_ref(),
        };
        if expected_node.is_some_and(|node_id| parent.node_id.as_ref() != Some(node_id)) {
            return Err(invalid("remote parent node identity changed"));
        }
        let commit = match &request.mutation {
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
            | ReviewMutation::ConversationDelete { comment_id } => Some(comment_id),
            _ => None,
        };
        if let Some(id) = comment {
            let review: RestReview = remote_result(
                self.review_json_at(
                    &request,
                    format!("{prefix}/issues/comments/{id}"),
                    "GET",
                    None,
                )
                .await,
            )?;
            if review.id != Some(id) || !review.belongs_to(&request, true) {
                return Err(invalid("comment identity or parent changed"));
            }
            if review.actor() != Some(request.actor_node_id.as_str()) {
                return Err(invalid("comment is not authored by the captured actor"));
            }
        }
        Ok(())
    }

    pub(super) async fn mutate_review_at(
        &self,
        request: ReviewMutationRequest,
    ) -> ReviewMutationOutcome {
        use crate::pull_request::{PullRequestMutationOutcome, PullRequestTarget};
        if let ReviewMutation::HeaderEdit { edit } = &request.mutation {
            return self.mutate_header(&request, edit).await;
        }
        if let ReviewMutation::PullRequestStep { node_id, action } = &request.mutation {
            let target = PullRequestTarget {
                repository: request.resource.repository.clone(),
                number: request.resource.number,
                node_id: node_id.clone(),
            };
            return match self.mutate_pr(target, *action).await {
                PullRequestMutationOutcome::Confirmed(state) => {
                    match validate_pull_request(&state, *action) {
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
            | ReviewMutation::ReviewerChange { .. }
            | ReviewMutation::PullRequestStep { .. } => {
                return ReviewMutationOutcome::Rejected(invalid(
                    "PR mutation requires its validated native plan",
                ));
            }
            ReviewMutation::ConversationCreate { body } => (
                format!("{prefix}/issues/{number}/comments"),
                "POST",
                Some(ReviewBody::Comment { body }),
            ),
            ReviewMutation::ReviewSubmit {
                body,
                event,
                commit_id,
                comment,
            } => (
                format!("{pull}/reviews"),
                "POST",
                Some(ReviewBody::Submit {
                    body,
                    event: *event,
                    comments: (!comment.is_empty()).then_some(comment),
                    commit_id: commit_id.as_deref(),
                }),
            ),
            ReviewMutation::ConversationEdit { comment_id, body } => (
                format!("{prefix}/issues/comments/{comment_id}"),
                "PATCH",
                Some(ReviewBody::Comment { body }),
            ),
            ReviewMutation::ConversationDelete { comment_id } => (
                format!("{prefix}/issues/comments/{comment_id}"),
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
        };
        let response = self.review_json_at(&request, endpoint, method, body).await;
        let not_sent = response.as_ref().err().is_some_and(request_not_sent);
        let response = remote_result(response);
        // Judge only the write. A refused reviewer read below follows a write GitHub accepted.
        let rejected = not_sent || response.as_ref().err().is_some_and(request_refused);
        let response = match response {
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
                Ok(()) => ReviewMutationOutcome::Confirmed(value),
                Err(failure) => ReviewMutationOutcome::OutcomeUnknown(failure),
            },
            Err(failure) if rejected => ReviewMutationOutcome::Rejected(failure),
            Err(failure) => ReviewMutationOutcome::OutcomeUnknown(failure),
        }
    }
}

/// Select the steps required to reach the requested PR state.
pub(super) fn lifecycle_actions(
    current: crate::pull_request::PullRequestLifecycle,
    draft: bool,
    desired: crate::pull_request::DesiredPullRequestState,
) -> Result<Vec<crate::review_mutation::PullRequestAction>, RemoteError> {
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

fn validate_pull_request(
    current: &crate::pull_request::PullRequestState,
    action: crate::review_mutation::PullRequestAction,
) -> Result<(), RemoteError> {
    use crate::pull_request::PullRequestLifecycle;
    use crate::review_mutation::PullRequestAction;
    let open = current.state == PullRequestLifecycle::Open;
    let matches = match action {
        PullRequestAction::Close => current.state == PullRequestLifecycle::Closed,
        PullRequestAction::Reopen => open,
        PullRequestAction::Ready => open && !current.is_draft,
        PullRequestAction::Draft => open && current.is_draft,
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

/// Validate that the receipt confirms the captured mutation.
fn validate_confirmation(
    value: &ReviewReceipt,
    request: &ReviewMutationRequest,
) -> Result<(), RemoteError> {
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
        | ReviewMutation::ConversationEdit { body, .. }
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
                ReviewMutation::ConversationEdit { comment_id, .. } => {
                    record.id == Some(*comment_id)
                }
                ReviewMutation::ReviewSubmit { event, .. } => {
                    let expected = match event {
                        ReviewEvent::Approve => "APPROVED",
                        ReviewEvent::RequestChanges => "CHANGES_REQUESTED",
                        ReviewEvent::Comment => "COMMENTED",
                    };
                    record.state.as_deref() == Some(expected)
                }
                _ => true,
            }
        }
        _ => true,
    };
    if !matches {
        return Err(mismatch());
    }
    Ok(())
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
pub(super) fn invalid(message: impl Into<String>) -> RemoteError {
    RemoteError {
        source: None,
        kind: RemoteFailureKind::InvalidResponse,
        message: message.into(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::remote::api::ApiResponse;

    #[test]
    fn only_a_client_error_proves_that_github_refused_a_write() {
        for (status, refused) in [(422, true), (403, true), (408, false), (502, false)] {
            let response = ApiResponse {
                status: reqwest::StatusCode::from_u16(status).unwrap(),
                headers: Default::default(),
                graphql: false,
                body: b"{}".to_vec(),
            };
            let failure = response.into_success().unwrap_err();
            assert_eq!(request_refused(&failure), refused, "HTTP {status}");
        }
    }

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
}
