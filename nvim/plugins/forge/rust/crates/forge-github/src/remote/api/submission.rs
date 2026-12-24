use serde::{Deserialize, Serialize};

use super::{ApiRequest, GithubClient, remote_result};
use crate::{
    model::GithubRepositoryId,
    remote::{GithubRemote, RemoteError, RemoteFailureKind},
    review_mutation::PendingReviewMember,
};

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PendingReviewExpected {
    pub id: u64,
    pub body: String,
}

#[derive(Clone, Debug, Serialize)]
pub struct ReviewSubmissionContext {
    pub actor_node_id: String,
    pub commit_id: String,
    pub pending_review_id: Option<u64>,
    pub pending_comment: Vec<PendingReviewMember>,
}

#[derive(Deserialize)]
struct PullRequest {
    number: u64,
    head: Head,
}

#[derive(Deserialize)]
struct Head {
    sha: String,
}

#[derive(Deserialize)]
struct Review {
    id: u64,
    state: String,
    user: Reviewer,
}

#[derive(Deserialize)]
struct Reviewer {
    node_id: String,
}

#[derive(Deserialize)]
struct ReviewComment {
    id: u64,
    node_id: String,
    body: String,
    path: String,
    commit_id: String,
    position: Option<u32>,
    line: Option<u32>,
    side: Option<String>,
    in_reply_to_id: Option<u64>,
}

impl GithubClient {
    pub async fn submission_context(
        &self,
        repository: GithubRepositoryId,
        number: u64,
        pending_review_id: Option<u64>,
        mut expected: Vec<PendingReviewExpected>,
    ) -> Result<ReviewSubmissionContext, RemoteError> {
        if number == 0 || number > i32::MAX as u64 || pending_review_id == Some(0) {
            return Err(invalid("invalid review submission capture"));
        }
        expected.sort_by_key(|member| member.id);
        if expected.iter().any(|member| member.id == 0)
            || expected.windows(2).any(|pair| pair[0].id == pair[1].id)
        {
            return Err(invalid("review submission repeats a comment identity"));
        }
        let actor = self.read_actor(repository.clone()).await?;
        let prefix = format!("repos/{}/pulls/{number}", repository.repository_name());
        let parent: PullRequest = self.submission_json_at(&repository, prefix.clone()).await?;
        if parent.number != number {
            return Err(invalid("review submission parent identity changed"));
        }
        let commit_id = parent.head.sha;
        if !valid_object_id(&commit_id) {
            return Err(invalid("PR head identity is unavailable"));
        }
        let pending_comment = if let Some(review) = pending_review_id {
            let current_review: Review = self
                .submission_json_at(&repository, format!("{prefix}/reviews/{review}"))
                .await?;
            if current_review.id != review
                || current_review.state != "PENDING"
                || current_review.user.node_id != actor.node_id
            {
                return Err(invalid("pending review identity, state, or actor changed"));
            }
            self.pending_members_at(&repository, number, review).await?
        } else {
            Vec::new()
        };
        if pending_comment.len() != expected.len()
            || pending_comment
                .iter()
                .zip(&expected)
                .any(|(actual, expected)| {
                    actual.id != expected.id || actual.body != expected.body
                })
        {
            return Err(invalid(
                "pending review membership or text changed after verdict capture",
            ));
        }
        Ok(ReviewSubmissionContext {
            actor_node_id: actor.node_id,
            commit_id,
            pending_review_id,
            pending_comment,
        })
    }
}

impl GithubClient {
    async fn submission_json_at<Response: serde::de::DeserializeOwned>(
        &self,
        repository: &GithubRepositoryId,
        endpoint: String,
    ) -> Result<Response, RemoteError> {
        remote_result(
            self.send(
                ApiRequest::get(repository.hostname(), endpoint),
                super::ApiResponse::into_json,
            )
            .await,
        )
    }

    pub(super) async fn pending_members_at(
        &self,
        repository: &GithubRepositoryId,
        number: u64,
        review: u64,
    ) -> Result<Vec<PendingReviewMember>, RemoteError> {
        let mut result = Vec::new();
        let mut seen = std::collections::HashSet::new();
        let mut page = 1u64;
        loop {
            let api_request = ApiRequest::get(
                repository.hostname(),
                format!(
                    "repos/{}/pulls/{number}/reviews/{review}/comments?per_page=100&page={page}",
                    repository.repository_name()
                ),
            );
            let members = remote_result(
                self.send(api_request, |response| {
                    response
                        .into_json::<Vec<ReviewComment>>()?
                        .into_iter()
                        .map(decode_member)
                        .collect::<Result<Vec<_>, _>>()
                })
                .await,
            )?;
            let complete = members.len() < 100;
            for member in &members {
                if !seen.insert(member.id) {
                    return Err(invalid("pending review membership repeats an identity"));
                }
            }
            result.extend(members);
            if complete {
                result.sort_by_key(|member| member.id);
                if result.windows(2).any(|pair| pair[0].id == pair[1].id) {
                    return Err(invalid("pending review membership repeats an identity"));
                }
                return Ok(result);
            }
            page = page
                .checked_add(1)
                .ok_or_else(|| invalid("pending review page number overflow"))?;
        }
    }
}

fn decode_member(record: ReviewComment) -> Result<PendingReviewMember, RemoteError> {
    if record.id == 0 {
        return Err(invalid("pending review comment omitted identity"));
    }
    if !valid_object_id(&record.commit_id) {
        return Err(invalid("pending review comment omitted commit identity"));
    }
    if record.position == Some(0) || record.line == Some(0) {
        return Err(invalid("invalid pending review coordinate"));
    }
    Ok(PendingReviewMember {
        id: record.id,
        node_id: record.node_id,
        body: record.body,
        path: record.path,
        commit_id: record.commit_id,
        position: record.position,
        line: record.line,
        side: record.side,
        in_reply_to: record.in_reply_to_id,
    })
}

fn invalid(message: impl Into<String>) -> RemoteError {
    RemoteError {
        source: None,
        kind: RemoteFailureKind::InvalidResponse,
        message: message.into(),
    }
}

fn valid_object_id(value: &str) -> bool {
    matches!(value.len(), 40 | 64) && value.bytes().all(|byte| byte.is_ascii_hexdigit())
}
