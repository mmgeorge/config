mod status_anchor;

use {
  forge_rpc_macros::commands,
  crate::{
    error::{Result, ensure},
    rpc::git::receipt,
    services::reply,
  },
  base64::{Engine, engine::general_purpose::STANDARD},
  forge_buffer::identity::DocumentId,
  forge_git::{store::RepositoryStore, worktree, writer::GitWriteService},
  forge_protocol::{
    RequestContext,
    contract::{DocumentEventName, RequestEventName},
    message::{DocumentEvent, OutboundMessage, RequestEvent},
    outbound::MessageSender,
  },
  forge_source_view::source_document::SourceDocumentService,
  forge_status::StatusService,
  serde::{Deserialize, Serialize},
  serde_json::value::{RawValue, to_raw_value},
  std::{path::PathBuf, sync::Arc},
};

/// Result of a context operation, encoded in the shape selected by the request.
#[derive(Serialize)]
#[serde(untagged)]
enum StatusContextReply {
  Worktrees(worktree::WorktreeList),
  Checkout(worktree::Checkout),
  Removal(worktree::Removal),
  Action(forge_status::context::ContextAction),
  Receipt(crate::rpc::git::WriteReceipt),
  Text(forge_source_view::source_document::SourceOpen),
}

/// Result of a document operation, encoded in the shape selected by the request.
#[derive(Serialize)]
#[serde(untagged)]
enum StatusDocumentReply {
  Snapshot(forge_status::StatusSnapshot),
  Delta(forge_status::StatusDelta),
  Refresh(Option<forge_status::StatusDelta>),
  Discussion(status_anchor::Snapshot),
  Placement(forge_status::DiscussionPlacement),
  Counts(Vec<forge_status::protocol::FileCount>),
  Matches(Vec<forge_status::protocol::FileMatch>),
  Stashes(Vec<forge_git::stash::StashEntry>),
  Stash(forge_status::stash::StashResult),
  Body(forge_status::FileBodyUpdate),
  Views(Vec<forge_status::StatusUpdate>),
  Target(forge_status::StatusOpenTarget),
  Line(forge_status::SourceLineReply),
  Write(reply::StatusWrite),
  /// Snapshot encoded before reporting serialization time in a progress event.
  Open(Box<RawValue>),
  Accepted(reply::TimedAcceptance),
  Patch(reply::StatusPatch),
  Closed(reply::Closed),
  ViewClosed(()),
}

/// Operations on a Status document and its views.
#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
enum StatusRequest {
  RestoreBranchIndex {
    input: forge_status::StatusInput,
    selection: Option<forge_status::StatusSelection>,
  },
  Review {
    input: forge_status::StatusInput,
    selection: Option<forge_status::StatusSelection>,
  },
  CaptureDiscussion {
    source: status_anchor::Source,
  },
  MapDiscussion {
    source: status_anchor::Source,
    blob: String,
    ranges: Vec<[u64; 2]>,
  },
  Commit {
    document: DocumentId,
    message: String,
  },
  LineCounts {
    document: DocumentId,
    files: Vec<forge_status::protocol::CountTarget>,
  },
  FilterFiles {
    document: DocumentId,
    revision: forge_buffer::identity::DocumentRevision,
    files: Vec<forge_status::protocol::CountTarget>,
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
    action: forge_status::stash::StashAction,
  },
  Demand {
    input: forge_status::StatusInput,
  },
  DiffView {
    input: forge_status::StatusInput,
    #[serde(default)]
    related: Vec<DocumentId>,
  },
  SourceSection {
    input: forge_status::StatusInput,
  },
  ExpandGap {
    input: forge_status::StatusInput,
    gap: forge_buffer::block::GapExpansion,
  },
  OpenTarget {
    input: forge_status::StatusInput,
  },
  RevealLine {
    input: forge_status::StatusInput,
    filename: PathBuf,
    line: usize,
  },
  Input {
    input: forge_status::StatusInput,
    selection: Option<forge_status::StatusSelection>,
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
enum StatusContextRequest {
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
    input: forge_status::StatusInput,
  },
  Issues {
    input: forge_status::StatusInput,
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

/// Coordinate Status RPCs that use other services or deliver editor events.
pub(crate) struct StatusHost {
  /// Status documents and their actions.
  pub(crate) status: Arc<StatusService>,
  /// Repository access for worktree queries.
  pub(crate) repositories: Arc<RepositoryStore>,
  /// Worktree and branch writes.
  pub(crate) writer: Arc<GitWriteService>,
  /// Document registry for text opened by Status.
  pub(crate) sources: Arc<SourceDocumentService>,
}

#[commands]
impl StatusHost {
  #[command("repository.status.context")]
  async fn context(&self, request: StatusContextRequest) -> Result<StatusContextReply> {
    let Self {
      status,
      repositories,
      writer,
      sources,
    } = self;
    Ok(match request {
      StatusContextRequest::WorktreeBranches { workspace } => {
        StatusContextReply::Worktrees(worktree::branches(repositories, workspace).await?)
      },
      StatusContextRequest::WorktreeList { workspace } => {
        StatusContextReply::Worktrees(worktree::list(repositories, workspace).await?)
      },
      StatusContextRequest::WorktreeCreate(create) => {
        StatusContextReply::Checkout(create.run(writer).await?)
      },
      StatusContextRequest::BranchDelete(delete) => {
        StatusContextReply::Removal(delete.run(writer).await?)
      },
      StatusContextRequest::WorktreeRemove(remove) => {
        StatusContextReply::Removal(remove.run(writer).await?)
      },
      StatusContextRequest::WorktreeCopy(copy) => {
        StatusContextReply::Checkout(copy.run(writer).await?)
      },
      StatusContextRequest::WorktreeVerify {
        workspace,
        root,
        source,
        checkout,
      } => StatusContextReply::Checkout(
        worktree::verify(repositories, workspace, root, source, checkout).await?,
      ),
      StatusContextRequest::Action { input } => {
        StatusContextReply::Action(status.context_action(input).await?)
      },
      StatusContextRequest::Issues { input, text } => {
        let ticket = status.context_issues(input, &text).await?;
        let outcome = ticket.finish().await?;
        StatusContextReply::Receipt(receipt(&outcome))
      },
      StatusContextRequest::CommitMessage {
        document,
        workspace,
        oid,
      } => {
        let title = format!("Commit {oid}");
        let mut text = status.context_commit_message(workspace, oid).await?;
        text.push_str("\n\n");
        StatusContextReply::Text(sources.open_text(document, title, text.into_bytes())?)
      },
      StatusContextRequest::AboutMessage { document, text } => StatusContextReply::Text(
        sources.open_text(document, "About".into(), text.into_bytes())?,
      ),
    })
  }

  #[command("repository.status.document")]
  async fn document(
    &self,
    request: StatusRequest,
    context: &RequestContext,
  ) -> Result<StatusDocumentReply> {
    let status = &self.status;
    let sink = context.sender();
    Ok(match request {
      StatusRequest::Commit { document, message } => {
        commit(status, document, message).await?
      },
      StatusRequest::Local {
        document,
        filename,
        diff_view,
      } => {
        ensure!(filename.is_absolute(), "local diff requires an absolute file path");
        StatusDocumentReply::Snapshot(
          status
            .open_local_with_view(document, filename, diff_view)
            .await?,
        )
      },
      StatusRequest::Comparison {
        document,
        workspace,
        reference,
        worktree,
        path,
        diff_view,
      } => {
        let path = path
          .map(|path| {
            forge_git::identity::RepositoryPath::new(STANDARD.decode(path).map_err(|error| {
              forge_git::GitError::external("comparison path is not valid base64", error)
            })?)
          })
          .transpose()?;
        let snapshot = status
          .open_comparison(
            document,
            workspace,
            forge_git::revision::comparison::ComparisonRequest {
              reference,
              head: None,
              worktree,
              path,
            },
            diff_view.unwrap_or_default(),
          )
          .await?;
        if worktree {
          watch_status(status, &snapshot.document, sink).await?;
        }
        StatusDocumentReply::Snapshot(snapshot)
      },
      StatusRequest::Open {
        document,
        workspace,
        diff_view,
      } => {
        open(status, document, workspace, diff_view, context.id(), sink).await?
      },
      StatusRequest::RestoreBranchIndex { input, selection } => {
        StatusDocumentReply::Snapshot(status.restore_branch_index(input, selection).await?)
      },
      StatusRequest::Review { input, selection } => {
        StatusDocumentReply::Delta(status.review(input, selection).await?)
      },
      StatusRequest::CaptureDiscussion { source } => {
        StatusDocumentReply::Discussion(source.capture(status).await?)
      },
      StatusRequest::MapDiscussion {
        source,
        blob,
        ranges,
      } => StatusDocumentReply::Placement(source.translate(status, blob, ranges).await?),
      StatusRequest::LineCounts { document, files } => {
        StatusDocumentReply::Counts(status.line_counts(&document, files).await?)
      },
      StatusRequest::FilterFiles {
        document,
        revision,
        files,
        filters,
      } => StatusDocumentReply::Matches(
        status
          .filter_files(&document, revision, files, filters)
          .await?,
      ),
      StatusRequest::WorktreePreview {
        document,
        workspace,
      } => StatusDocumentReply::Snapshot(status.worktree_preview(document, workspace).await?),
      StatusRequest::Snapshot { document } => {
        StatusDocumentReply::Snapshot(status.snapshot(&document).await?)
      },
      StatusRequest::Refresh { document } => {
        StatusDocumentReply::Refresh(status.refresh(&document).await?)
      },
      StatusRequest::StashList { document } => {
        StatusDocumentReply::Stashes(status.stash_list(&document).await?)
      },
      StatusRequest::StashOpen {
        parent,
        document,
        target,
        side,
        diff_view,
      } => StatusDocumentReply::Snapshot(
        status
          .stash_open(&parent, document, target, side, diff_view)
          .await?,
      ),
      StatusRequest::StashWrite { document, action } => {
        StatusDocumentReply::Stash(status.stash_write(&document, action).await?)
      },
      StatusRequest::Demand { input } => {
        StatusDocumentReply::Body(status.demand(input).await?)
      },
      StatusRequest::DiffView { input, related } => {
        StatusDocumentReply::Views(status.change_diff_views(input, related).await?)
      },
      StatusRequest::SourceSection { input } => {
        StatusDocumentReply::Body(status.source_section(input).await?)
      },
      StatusRequest::ExpandGap { input, gap } => {
        StatusDocumentReply::Body(status.expand_gap(input, gap).await?)
      },
      StatusRequest::OpenTarget { input } => {
        StatusDocumentReply::Target(status.open_target(input).await?)
      },
      StatusRequest::RevealLine {
        input,
        filename,
        line,
      } => StatusDocumentReply::Line(status.reveal_line(input, &filename, line).await?),
      StatusRequest::Input { input, selection } => {
        apply_input(status, input, selection).await?
      },
      StatusRequest::CloseView { document, view } => {
        status.close_view(&document, &view).await?;
        StatusDocumentReply::ViewClosed(())
      },
      StatusRequest::BodySnapshot {
        document,
        file,
        generation,
      } => {
        StatusDocumentReply::Body(status.body_snapshot(&document, file, generation).await?)
      },
      StatusRequest::Close { document } => StatusDocumentReply::Closed(reply::Closed {
        closed: status.close_collected(&document).await,
      }),
    })
  }
}

async fn commit(
  status: &StatusService,
  document: DocumentId,
  message: String,
) -> Result<StatusDocumentReply> {
  let outcome = status.commit_message(&document, message).await?;
  let refresh = match status.refresh(&document).await {
    Ok(patch) => reply::Refresh::Patch {
      patch: patch.map(Box::new),
    },
    Err(error) => reply::Refresh::Failure {
      refresh_error: format!("{error:#}"),
    },
  };
  Ok(StatusDocumentReply::Write(reply::StatusWrite {
    receipt: receipt(&outcome),
    refresh: Some(refresh),
  }))
}

async fn open(
  status: &StatusService,
  document: DocumentId,
  workspace: PathBuf,
  diff_view: forge_diff_view::view::DiffViewOptions,
  request_id: u64,
  sink: &MessageSender,
) -> Result<StatusDocumentReply> {
  let (snapshot, timing) = status
    .open_with_view(document, workspace, diff_view)
    .await?;
  watch_status(status, &snapshot.document, sink).await?;
  let serialization_started = std::time::Instant::now();
  let result = to_raw_value(&snapshot)?;
  sink.send_progress(OutboundMessage::RequestEvent(RequestEvent::new(
    request_id,
    RequestEventName::RepositoryStatusDocumentProgress,
    reply::OpenProgress {
      phase: "open",
      native: timing,
      router_serialization_ms: serialization_started.elapsed().as_millis(),
    },
  )?))?;
  Ok(StatusDocumentReply::Open(result))
}

async fn apply_input(
  status: &StatusService,
  input: forge_status::StatusInput,
  selection: Option<forge_status::StatusSelection>,
) -> Result<StatusDocumentReply> {
  let discard =
    (input.action == "discard").then(|| (input.document.clone(), input.revision));
  Ok(match status.act(input, selection).await? {
    forge_status::StatusAction::Accepted(accepted, _) => {
      let serialization_started = std::time::Instant::now();
      // The status subscription already carries every accepted update.
      let accepted = if accepted.update.phase == "accepted" && !accepted.update.resync {
        reply::Acceptance::Published {
          operation_id: accepted.operation_id,
          accepted_revision: accepted.update.delta.next,
          native_us: accepted.update.elapsed_us,
        }
      }
      else {
        reply::Acceptance::Inline(accepted)
      };
      StatusDocumentReply::Accepted(reply::TimedAcceptance {
        accepted,
        started: serialization_started,
      })
    },
    forge_status::StatusAction::Write(ticket) => {
      let outcome = ticket.finish().await?;
      let mut value = reply::StatusWrite {
        receipt: receipt(&outcome),
        refresh: None,
      };
      if let Some((id, base)) = discard {
        match status.discard_settlement(&id, base, &outcome).await {
          Ok(Some(delta)) => {
            value.refresh = Some(reply::Refresh::Patch {
              patch: Some(Box::new(delta)),
            })
          },
          Ok(None) => {},
          Err(error) => {
            value.receipt.settlement_diagnostic =
              Some(format!("Status discard reconciliation failed: {error:#}"));
          },
        }
      }
      StatusDocumentReply::Write(value)
    },
    forge_status::StatusAction::Delta(patch) => {
      StatusDocumentReply::Patch(reply::StatusPatch {
        success: true,
        patch,
      })
    },
  })
}

async fn watch_status(
  status: &StatusService,
  document: &forge_buffer::identity::DocumentId,
  sink: &MessageSender,
) -> Result<()> {
  let target = document.clone();
  let reply_sink = sink.clone();
  status
    .watch_worktree(document, move |failure| {
      let sink = reply_sink.clone();
      let document = target.0.clone();
      async move {
        let Ok(event) =
          DocumentEvent::new(document, DocumentEventName::StatusChanged, crate::rpc::status::Resync {
            diagnostic: failure.into_iter().collect(),
          })
        else {
          return false;
        };
        sink.send_wait(OutboundMessage::DocumentEvent(event)).await.is_ok()
      }
    })
    .await?;
  Ok(())
}
