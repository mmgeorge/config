//! Typed operations and wire results for Status documents and repository context.

mod context;
mod document;
mod reply;

use {
  crate::{DiscussionSource, error::{Result, ensure}},
  forge_buffer::identity::DocumentId,
  forge_git::{rpc::write::WriteReceipt, worktree},
  forge_syntax::source::SourceSide as Side,
  serde::{Deserialize, Serialize},
  serde_json::value::RawValue,
  std::path::PathBuf,
};

pub(crate) use {context::context, document::document};
pub use reply::{Acceptance, Closed, Refresh, Resync, StatusPatch, StatusWrite, TimedAcceptance};

/// Operations on a Status document and its views.
#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub enum StatusRequest {
  RestoreBranchIndex {
    input: crate::StatusInput,
    selection: Option<crate::StatusSelection>,
  },
  Review {
    input: crate::StatusInput,
    selection: Option<crate::StatusSelection>,
  },
  CaptureDiscussion {
    source: DiscussionRequest,
  },
  MapDiscussion {
    source: DiscussionRequest,
    blob: String,
    ranges: Vec<[u64; 2]>,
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
pub enum StatusContextRequest {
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
  CommitMessage {
    document: DocumentId,
    workspace: PathBuf,
    oid: String,
  },
  AboutMessage {
    document: DocumentId,
    text: String,
  },
}

/// Select the displayed source of a file for a discussion.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DiscussionRequest {
  data_root: PathBuf,
  document: DocumentId,
  base: String,
  checkout: Option<String>,
  file: u64,
  generation: u64,
  side: Side,
}

/// Provide the host with the Status result or a resolved source for history storage.
pub enum StatusDocumentOutcome {
  Reply(StatusDocumentReply),
  Capture {
    data_root: PathBuf,
    workspace: PathBuf,
    source: DiscussionSource,
  },
  Map {
    data_root: PathBuf,
    source: DiscussionSource,
    blob: String,
    ranges: Vec<[u64; 2]>,
  },
}

/// Provide the host with a Status result or text to publish in its source registry.
pub enum StatusContextOutcome {
  Reply(StatusContextReply),
  Text {
    document: DocumentId,
    title: String,
    contents: Vec<u8>,
  },
}

/// Result of a context operation, encoded in the shape selected by the request.
#[derive(Serialize)]
#[serde(untagged)]
pub enum StatusContextReply {
  Worktrees(worktree::WorktreeList),
  Checkout(worktree::Checkout),
  Removal(worktree::Removal),
  Action(crate::context::ContextAction),
  Receipt(WriteReceipt),
}

/// Result of a document operation, encoded in the shape selected by the request.
#[derive(Serialize)]
#[serde(untagged)]
pub enum StatusDocumentReply {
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

/// Identify a captured discussion blob and the resolved side.
#[derive(Serialize)]
pub struct DiscussionSnapshot {
  /// Object ID for the captured bytes.
  pub blob: String,
  /// Side from which Status resolved the displayed source.
  pub side: Side,
}

impl DiscussionRequest {
  async fn resolve(self, status: &crate::StatusService) -> Result<(PathBuf, PathBuf, DiscussionSource)> {
    ensure!(self.data_root.is_absolute(), "Harness data root must be absolute");
    let (workspace, source) = status
      .discussion_source(
        &self.document,
        &self.base,
        self.checkout.as_deref(),
        self.file,
        self.generation,
        self.side,
      )
      .await?;
    Ok((self.data_root, workspace, source))
  }
}
