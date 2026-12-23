use std::collections::BTreeMap;

use super::ReviewSectionKind;
use crate::error::{Result, ensure};
use forge_github::{
    model::GithubRepositoryId,
    pull_request::{PullRequestEdit, PullRequestTarget},
    review_api::{
        Branch, HeadCommit, Milestone, Overview, RequestedReviewers, RequestedTeam, RequestedUser,
        ReviewPage, ReviewRecord,
    },
};
use serde::Deserialize;

/// Fields already fetched by the status view's pull request lookup.
#[derive(Clone, Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct PullRequestSnapshot {
    number: u64,
    id: String,
    title: String,
    body: String,
    author: Option<forge_github::review_api::ReviewUser>,
    #[serde(default)]
    labels: Vec<forge_github::review_api::Label>,
    #[serde(default)]
    assignees: Vec<RequestedUser>,
    url: Option<String>,
    state: Option<String>,
    is_draft: Option<bool>,
    base_ref_oid: Option<String>,
    base_ref_name: Option<String>,
    head_ref_oid: Option<String>,
    head_ref_name: Option<String>,
    milestone: Option<Milestone>,
    created_at: Option<String>,
    updated_at: Option<String>,
    #[serde(default)]
    commits: Vec<SnapshotCommit>,
    review_requests: Vec<ReviewRequest>,
}

#[derive(Clone, Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
struct SnapshotCommit {
    oid: String,
    message_headline: String,
    committed_date: String,
}

#[derive(Clone, Debug, Deserialize)]
#[serde(untagged)]
enum ReviewRequest {
    Nested {
        #[serde(rename = "requestedReviewer")]
        reviewer: Reviewer,
    },
    Direct(Reviewer),
}

#[derive(Clone, Debug, Deserialize)]
#[serde(untagged)]
enum Reviewer {
    User(RequestedUser),
    Team(RequestedTeam),
}

/// Decode the requested users and teams in the same order for display and reconciliation.
pub(super) fn reviewer_details(reviewers: RequestedReviewers) -> Result<Vec<(String, String)>> {
    let mut detail = Vec::with_capacity(reviewers.users.len() + reviewers.teams.len());
    for user in reviewers.users {
        ensure!(!user.login.contains('\0'), "review record omitted login");
        detail.push(("users".into(), user.login));
    }
    for team in reviewers.teams {
        ensure!(!team.slug.contains('\0'), "review record omitted slug");
        detail.push(("teams".into(), team.slug));
    }
    Ok(detail)
}

/// Converts one status lookup into the native PR fields and complete header pages.
pub(super) fn decode(
    repository: GithubRepositoryId,
    number: u64,
    snapshot: PullRequestSnapshot,
) -> Result<(
    PullRequestTarget,
    PullRequestEdit,
    BTreeMap<ReviewSectionKind, ReviewPage>,
)> {
    ensure!(snapshot.number == number, "PR snapshot number changed");
    let target = PullRequestTarget {
        repository,
        number,
        node_id: snapshot.id,
    };
    let text = PullRequestEdit {
        title: Some(snapshot.title.clone()),
        body: Some(snapshot.body.clone()),
    };
    let head_commit = snapshot
        .commits
        .into_iter()
        .find(|commit| Some(&commit.oid) == snapshot.head_ref_oid.as_ref())
        .map(|commit| HeadCommit {
            sha: commit.oid,
            headline: commit.message_headline,
            committed_at: commit.committed_date,
        });
    let overview = Overview {
        number,
        node_id: Some(target.node_id.clone()),
        title: snapshot.title,
        user: snapshot.author,
        labels: snapshot.labels,
        assignees: snapshot.assignees,
        body: Some(snapshot.body),
        html_url: snapshot.url,
        state: snapshot.state,
        draft: snapshot.is_draft,
        base: Some(Branch {
            sha: snapshot.base_ref_oid,
            r#ref: snapshot.base_ref_name,
            repo: None,
        }),
        head: Some(Branch {
            sha: snapshot.head_ref_oid,
            r#ref: snapshot.head_ref_name,
            repo: None,
        }),
        milestone: snapshot.milestone,
        created_at: snapshot.created_at,
        updated_at: snapshot.updated_at,
        head_commit,
    };
    let mut users = Vec::new();
    let mut teams = Vec::new();
    for request in snapshot.review_requests {
        let (ReviewRequest::Nested { reviewer } | ReviewRequest::Direct(reviewer)) = request;
        match reviewer {
            Reviewer::User(user) => users.push(user),
            Reviewer::Team(team) => teams.push(team),
        }
    }
    let page = |record| ReviewPage {
        records: vec![record],
        next_cursor: None,
        complete: true,
    };
    let initial = BTreeMap::from([
        (
            ReviewSectionKind::Overview,
            page(ReviewRecord::Overview(overview)),
        ),
        (
            ReviewSectionKind::RequestedReviewers,
            page(ReviewRecord::RequestedReviewers(RequestedReviewers {
                users,
                teams,
            })),
        ),
    ]);
    Ok((target, text, initial))
}
