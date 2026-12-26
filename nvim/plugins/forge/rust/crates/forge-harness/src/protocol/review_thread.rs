//! Review-owned discussion records and mutations.

use super::thread::{SourceAnchor, SourceScope};
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

/// Identify the review document independently of the source revision of an individual thread.
#[derive(Clone, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum ReviewThreadScope {
    /// Review working changes against the captured HEAD.
    Worktree {
        workspace: String,
        head: String,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        checkout: Option<String>,
    },
    /// Review the saved worktree against a moving named reference.
    Branch {
        workspace: String,
        checkout: String,
        reference: String,
    },
    /// Review the saved worktree against an immutable base commit.
    BranchCommit {
        workspace: String,
        checkout: String,
        commit: String,
    },
    /// Review one immutable commit across worktrees.
    Commit { workspace: String, commit: String },
    /// Review a pull request across revisions.
    PullRequest {
        host: String,
        repository: String,
        number: u64,
    },
    /// Review a particular plan revision.
    PlanReview {
        session_id: String,
        plan: String,
        revision: String,
    },
}

/// Select the modification to one review thread.
#[derive(Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum ReviewThreadAction {
    /// Record a submitted prompt and create its thread if necessary.
    Append {
        source_scope: SourceScope,
        anchor: Box<SourceAnchor>,
        entry: ReviewThreadEntry,
    },
    /// Hide only this review thread.
    Archive {},
    /// Associate the admitted exchange with the queued input that opened it.
    LinkExchange {
        session_id: String,
        input_id: String,
        exchange_id: String,
    },
}

/// Identify a prompt and its eventual exchange without transferring thread ownership to a session.
#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ReviewThreadEntry {
    pub session_id: String,
    pub input_id: String,
    pub prompt: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub exchange_id: Option<String>,
}

/// Retain the source placement and ordered prompts owned by a review.
#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ReviewThread {
    pub thread_id: String,
    pub(crate) source_scope: SourceScope,
    pub(crate) anchor: SourceAnchor,
    pub entries: Vec<ReviewThreadEntry>,
    pub(crate) archived: bool,
}

/// List active threads in the requested review.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ListReviewThreads {
    pub scope: ReviewThreadScope,
}

impl RpcRequest for ListReviewThreads {
    const METHOD: &'static str = "review.thread.list";
    type Response = Vec<ReviewThread>;
}

/// Update one thread without changing any Harness session.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct UpdateReviewThread {
    pub scope: ReviewThreadScope,
    pub thread_id: String,
    pub action: ReviewThreadAction,
}

impl RpcRequest for UpdateReviewThread {
    const METHOD: &'static str = "review.thread.update";
    type Response = ReviewThread;
}
