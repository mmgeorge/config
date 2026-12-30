use {
  crate::pull_request::PullRequestState,
  serde::{Deserialize, Serialize},
};

/// The requested section selects the decoder. Several GitHub endpoints share
/// field names, so guessing a variant from the shape of a response would be
/// ambiguous.
#[derive(Clone, Debug, Serialize)]
#[serde(untagged)]
pub(crate) enum ReviewRecord {
  Overview(Overview),
  EditableFields(PullRequestState),
  RequestedReviewers(RequestedReviewers),
  Commit(CommitRecord),
  File(ChangedFile),
  Comment(ConversationComment),
  Check(Check),
}

#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub(crate) struct Overview {
  pub(crate) number: u64,
  pub(crate) node_id: Option<String>,
  pub(crate) title: String,
  pub(crate) body: Option<String>,
  pub(crate) state: Option<String>,
  pub(crate) html_url: Option<String>,
  pub(crate) created_at: Option<String>,
  pub(crate) updated_at: Option<String>,
  pub(crate) draft: Option<bool>,
  pub(crate) base: Option<Branch>,
  pub(crate) head: Option<Branch>,
  pub(crate) milestone: Option<Milestone>,
  pub(crate) head_commit: Option<HeadCommit>,
  pub(crate) user: Option<ReviewUser>,
  #[serde(default)]
  pub(crate) labels: Vec<Label>,
  #[serde(default)]
  pub(crate) assignees: Vec<RequestedUser>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct Label {
  pub(crate) name: String,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct Branch {
  pub(crate) sha: Option<String>,
  pub(crate) r#ref: Option<String>,
  pub(crate) repo: Option<BranchRepository>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct BranchRepository {
  pub(crate) full_name: String,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct Milestone {
  pub(crate) title: String,
  pub(crate) number: Option<u64>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct HeadCommit {
  pub(crate) sha: String,
  pub(crate) headline: String,
  pub(crate) committed_at: String,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub(crate) struct RequestedReviewers {
  pub(crate) users: Vec<RequestedUser>,
  pub(crate) teams: Vec<RequestedTeam>,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub(crate) struct RequestedUser {
  pub(crate) login: String,
}

#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub(crate) struct RequestedTeam {
  pub(crate) slug: String,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct CommitRecord {
  pub(crate) sha: String,
  pub(crate) commit: CommitDetails,
  pub(crate) html_url: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct CommitDetails {
  pub(crate) message: String,
  pub(crate) committer: Option<CommitSignature>,
  pub(crate) author: Option<CommitSignature>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct CommitSignature {
  pub(crate) date: String,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct ChangedFile {
  pub(crate) filename: String,
  pub(crate) sha: String,
  pub(crate) status: String,
  pub(crate) previous_filename: Option<String>,
  pub(crate) patch: Option<String>,
  pub(crate) html_url: Option<String>,
  pub(crate) additions: Option<u64>,
  pub(crate) deletions: Option<u64>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(untagged)]
pub(crate) enum ReviewId {
  String(String),
  Number(u64),
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct ReviewUser {
  pub(crate) login: Option<String>,
  pub(crate) node_id: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct ConversationComment {
  pub(crate) id: ReviewId,
  pub(crate) node_id: Option<String>,
  pub(crate) body: Option<String>,
  pub(crate) user: Option<ReviewUser>,
  pub(crate) updated_at: Option<String>,
  pub(crate) created_at: Option<String>,
  pub(crate) html_url: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct Check {
  pub(crate) id: ReviewId,
  pub(crate) name: Option<String>,
  pub(crate) context: Option<String>,
  pub(crate) status: Option<String>,
  pub(crate) conclusion: Option<String>,
  pub(crate) state: Option<String>,
  #[serde(alias = "workflow_name")]
  pub(crate) workflow_name: Option<String>,
  pub(crate) workflow: Option<Workflow>,
  pub(crate) check_suite: Option<CheckSuite>,
  pub(crate) details_url: Option<String>,
  pub(crate) target_url: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct CheckSuite {
  pub(crate) workflow_run: Option<WorkflowRun>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct WorkflowRun {
  pub(crate) workflow: Option<Workflow>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct Workflow {
  pub(crate) name: String,
}
