use serde::{Deserialize, Serialize};

use crate::pull_request::PullRequestState;

/// The requested section selects the decoder. Several GitHub endpoints share field names,
/// so guessing a variant from the shape of a response would be ambiguous.
#[derive(Clone, Debug, Serialize)]
#[serde(untagged)]
pub enum ReviewRecord {
    Overview(Overview),
    EditableFields(PullRequestState),
    RequestedReviewers(RequestedReviewers),
    Commit(CommitRecord),
    File(ChangedFile),
    Comment(ConversationComment),
    Check(Check),
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct Overview {
    pub number: u64,
    pub node_id: Option<String>,
    pub title: String,
    pub body: Option<String>,
    pub state: Option<String>,
    pub html_url: Option<String>,
    pub created_at: Option<String>,
    pub updated_at: Option<String>,
    pub draft: Option<bool>,
    pub base: Option<Branch>,
    pub head: Option<Branch>,
    pub milestone: Option<Milestone>,
    pub head_commit: Option<HeadCommit>,
    pub user: Option<ReviewUser>,
    #[serde(default)]
    pub labels: Vec<Label>,
    #[serde(default)]
    pub assignees: Vec<RequestedUser>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Label {
    pub name: String,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Branch {
    pub sha: Option<String>,
    pub r#ref: Option<String>,
    pub repo: Option<BranchRepository>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct BranchRepository {
    pub full_name: String,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Milestone {
    pub title: String,
    pub(crate) number: Option<u64>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct HeadCommit {
    pub sha: String,
    pub headline: String,
    pub committed_at: String,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub struct RequestedReviewers {
    pub users: Vec<RequestedUser>,
    pub teams: Vec<RequestedTeam>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub struct RequestedUser {
    pub login: String,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub struct RequestedTeam {
    pub slug: String,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct CommitRecord {
    pub sha: String,
    pub commit: CommitDetails,
    pub html_url: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct CommitDetails {
    pub message: String,
    pub committer: Option<CommitSignature>,
    pub author: Option<CommitSignature>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct CommitSignature {
    pub date: String,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ChangedFile {
    pub filename: String,
    pub sha: String,
    pub status: String,
    pub previous_filename: Option<String>,
    pub patch: Option<String>,
    pub html_url: Option<String>,
    pub additions: Option<u64>,
    pub deletions: Option<u64>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(untagged)]
pub enum ReviewId {
    String(String),
    Number(u64),
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ReviewUser {
    pub login: Option<String>,
    pub node_id: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ConversationComment {
    pub id: ReviewId,
    pub node_id: Option<String>,
    pub body: Option<String>,
    pub user: Option<ReviewUser>,
    pub updated_at: Option<String>,
    pub created_at: Option<String>,
    pub html_url: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Check {
    pub id: ReviewId,
    pub name: Option<String>,
    pub context: Option<String>,
    pub status: Option<String>,
    pub conclusion: Option<String>,
    pub state: Option<String>,
    #[serde(alias = "workflow_name")]
    pub workflow_name: Option<String>,
    pub workflow: Option<Workflow>,
    pub check_suite: Option<CheckSuite>,
    pub details_url: Option<String>,
    pub target_url: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct CheckSuite {
    pub workflow_run: Option<WorkflowRun>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct WorkflowRun {
    pub workflow: Option<Workflow>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Workflow {
    pub name: String,
}
