//! Typed operations and wire results for Status documents and repository context.

mod context;
mod discussion;
mod document;
mod reply;

use {
  self::reply::{Closed, StatusPatch, StatusWrite, TimedAcceptance},
  forge_buffer::identity::DocumentId,
  forge_git::{rpc::write::WriteReceipt, worktree},
  serde::{Deserialize, Serialize},
  serde_json::value::RawValue,
  std::path::PathBuf,
};

pub use reply::Resync;
pub(crate) use {
  context::context,
  discussion::{DiscussionReply, DiscussionRequest, discussion},
  document::document,
};
#[cfg(test)]
pub(crate) use discussion::DiscussionSnapshot;

/// Operations on a Status document and its views.
#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub(crate) enum StatusRequest {
  RestoreBranchIndex {
    input: crate::StatusInput,
    selection: Option<crate::StatusSelection>,
  },
  Review {
    input: crate::StatusInput,
    selection: Option<crate::StatusSelection>,
  },
  Commit {
    document: DocumentId,
    message: String,
  },
  LineCounts {
    document: DocumentId,
    files: Vec<crate::protocol::CountTarget>,
  },
  FilterFiles {
    document: DocumentId,
    revision: forge_buffer::identity::DocumentRevision,
    files: Vec<crate::protocol::CountTarget>,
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
  WorktreePreview {
    document: DocumentId,
    workspace: PathBuf,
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
    action: crate::stash::StashAction,
  },
  Demand {
    input: crate::StatusInput,
  },
  DiffView {
    input: crate::StatusInput,
    #[serde(default)]
    related: Vec<DocumentId>,
  },
  SourceSection {
    input: crate::StatusInput,
  },
  ExpandGap {
    input: crate::StatusInput,
    gap: forge_buffer::block::GapExpansion,
  },
  OpenTarget {
    input: crate::StatusInput,
  },
  RevealLine {
    input: crate::StatusInput,
    filename: PathBuf,
    line: usize,
  },
  Input {
    input: crate::StatusInput,
    selection: Option<crate::StatusSelection>,
  },
  CloseView {
    document: DocumentId,
    view: forge_buffer::identity::ViewId,
  },
  Close {
    document: DocumentId,
  },
}

/// Operations on the repository context behind a Status view.
#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub(crate) enum StatusContextRequest {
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
    input: crate::StatusInput,
  },
  Issues {
    input: crate::StatusInput,
    text: String,
  },
}

/// Result of a context operation, encoded in the shape selected by the request.
#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum StatusContextReply {
  Worktrees(worktree::WorktreeList),
  Checkout(worktree::Checkout),
  Removal(worktree::Removal),
  Action(crate::context::ContextAction),
  Receipt(WriteReceipt),
}

/// Result of a document operation, encoded in the shape selected by the request.
#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum StatusDocumentReply {
  Snapshot(crate::StatusSnapshot),
  Delta(crate::StatusDelta),
  Refresh(Option<crate::StatusDelta>),
  Counts(Vec<crate::protocol::FileCount>),
  Matches(Vec<crate::protocol::FileMatch>),
  Stashes(Vec<forge_git::stash::StashEntry>),
  Stash(crate::stash::StashResult),
  Body(crate::FileBodyUpdate),
  Views(Vec<crate::StatusUpdate>),
  Target(crate::StatusOpenTarget),
  Line(crate::SourceLineReply),
  Write(StatusWrite),
  /// Snapshot encoded before reporting serialization time in a progress event.
  Open(Box<RawValue>),
  Accepted(TimedAcceptance),
  Patch(StatusPatch),
  Closed(Closed),
  ViewClosed(()),
}
