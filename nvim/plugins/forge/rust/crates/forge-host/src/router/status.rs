use {
  super::{reply, status_anchor},
  crate::{
    error::{Result, ensure},
    rpc::git::receipt,
  },
  base64::{Engine, engine::general_purpose::STANDARD},
  forge_buffer::identity::DocumentId,
  forge_git::worktree,
  forge_protocol::{
    contract::{DocumentEventName, RequestEventName},
    message::{DocumentEvent, Message, Request, RequestEvent},
    outbound::MessageSender,
  },
  serde::Deserialize,
  std::{path::PathBuf, sync::Arc},
};

pub(crate) enum Route {
  RepositoryStatusNavigate,
  RepositoryStatusContext,
  RepositoryStatusDocument,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct StatusNavigationParams {
  input: forge_status::StatusInput,
  forward: bool,
}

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

/// Execute a Status request and encode its result.
pub(super) async fn route(
  operation: Route,
  status: &forge_status::StatusService,
  repositories: &Arc<forge_git::store::RepositoryStore>,
  writer: &Arc<forge_git::writer::GitWriteService>,
  sources: &forge_source_view::source_document::SourceDocumentService,
  mut request: Request,
  sink: &MessageSender,
) -> Result<reply::Payload> {
  match operation {
    Route::RepositoryStatusNavigate => {
      let params: StatusNavigationParams = request.take_params()?;
      let result = status.navigate(params.input, params.forward).await?;
      reply::encode(result)
    },
    Route::RepositoryStatusContext => {
      let params: StatusContextRequest = request.take_params()?;
      match params {
        StatusContextRequest::WorktreeBranches { workspace } => {
          reply::encode(worktree::branches(repositories, workspace).await?)
        },
        StatusContextRequest::WorktreeList { workspace } => {
          reply::encode(worktree::list(repositories, workspace).await?)
        },
        StatusContextRequest::WorktreeCreate(create) => {
          reply::encode(create.run(writer).await?)
        },
        StatusContextRequest::BranchDelete(delete) => {
          reply::encode(delete.run(writer).await?)
        },
        StatusContextRequest::WorktreeRemove(remove) => {
          reply::encode(remove.run(writer).await?)
        },
        StatusContextRequest::WorktreeCopy(copy) => {
          reply::encode(copy.run(writer).await?)
        },
        StatusContextRequest::WorktreeVerify {
          workspace,
          root,
          source,
          checkout,
        } => reply::encode(
          worktree::verify(repositories, workspace, root, source, checkout).await?,
        ),
        StatusContextRequest::Action { input } => {
          reply::encode(status.context_action(input).await?)
        },
        StatusContextRequest::Issues { input, text } => {
          let ticket = status.context_issues(input, &text).await?;
          let outcome = ticket.finish().await?;
          reply::encode(receipt(&outcome))
        },
        StatusContextRequest::CommitMessage {
          document,
          workspace,
          oid,
        } => {
          let title = format!("Commit {oid}");
          let mut text = status.context_commit_message(workspace, oid).await?;
          text.push_str("\n\n");
          reply::encode(sources.open_text(document, title, text.into_bytes())?)
        },
        StatusContextRequest::AboutMessage { document, text } => reply::encode(
          sources.open_text(document, "About".into(), text.into_bytes())?,
        ),
      }
    },
    Route::RepositoryStatusDocument => {
      let params = request.take_params()?;
      match params {
        StatusRequest::Commit { document, message } => {
          let outcome = status.commit_message(&document, message).await?;
          let refresh = match status.refresh(&document).await {
            Ok(patch) => reply::Refresh::Patch {
              patch: patch.map(Box::new),
            },
            Err(error) => reply::Refresh::Failure {
              refresh_error: format!("{error:#}"),
            },
          };
          reply::encode(reply::StatusWrite {
            receipt: receipt(&outcome),
            refresh: Some(refresh),
          })
        },
        StatusRequest::Local {
          document,
          filename,
          diff_view,
        } => {
          ensure!(filename.is_absolute(), "local diff requires an absolute file path");
          reply::encode(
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
          reply::encode(snapshot)
        },
        StatusRequest::Open {
          document,
          workspace,
          diff_view,
        } => {
          let (snapshot, timing) = status
            .open_with_view(document, workspace, diff_view)
            .await?;
          watch_status(status, &snapshot.document, sink).await?;
          let serialization_started = std::time::Instant::now();
          let result = reply::encode(snapshot)?;
          sink.send_progress(Message::RequestEvent(RequestEvent::new(
            request.id,
            RequestEventName::RepositoryStatusDocumentProgress,
            reply::OpenProgress {
              phase: "open",
              native: timing,
              router_serialization_ms: serialization_started.elapsed().as_millis(),
            },
          )?))?;
          Ok(result)
        },
        StatusRequest::RestoreBranchIndex { input, selection } => {
          reply::encode(status.restore_branch_index(input, selection).await?)
        },
        StatusRequest::Review { input, selection } => {
          reply::encode(status.review(input, selection).await?)
        },
        StatusRequest::CaptureDiscussion { source } => {
          reply::encode(source.capture(status).await?)
        },
        StatusRequest::MapDiscussion {
          source,
          blob,
          ranges,
        } => reply::encode(source.translate(status, blob, ranges).await?),
        StatusRequest::LineCounts { document, files } => {
          reply::encode(status.line_counts(&document, files).await?)
        },
        StatusRequest::FilterFiles {
          document,
          revision,
          files,
          filters,
        } => reply::encode(
          status
            .filter_files(&document, revision, files, filters)
            .await?,
        ),
        StatusRequest::WorktreePreview {
          document,
          workspace,
        } => reply::encode(status.worktree_preview(document, workspace).await?),
        StatusRequest::Snapshot { document } => {
          reply::encode(status.snapshot(&document).await?)
        },
        StatusRequest::Refresh { document } => {
          reply::encode(status.refresh(&document).await?)
        },
        StatusRequest::StashList { document } => {
          reply::encode(status.stash_list(&document).await?)
        },
        StatusRequest::StashOpen {
          parent,
          document,
          target,
          side,
          diff_view,
        } => reply::encode(
          status
            .stash_open(&parent, document, target, side, diff_view)
            .await?,
        ),
        StatusRequest::StashWrite { document, action } => {
          reply::encode(status.stash_write(&document, action).await?)
        },
        StatusRequest::Demand { input } => {
          reply::encode(status.demand(input).await?)
        },
        StatusRequest::DiffView { input, related } => {
          reply::encode(status.change_diff_views(input, related).await?)
        },
        StatusRequest::SourceSection { input } => {
          reply::encode(status.source_section(input).await?)
        },
        StatusRequest::ExpandGap { input, gap } => {
          reply::encode(status.expand_gap(input, gap).await?)
        },
        StatusRequest::OpenTarget { input } => {
          reply::encode(status.open_target(input).await?)
        },
        StatusRequest::RevealLine {
          input,
          filename,
          line,
        } => reply::encode(status.reveal_line(input, &filename, line).await?),
        StatusRequest::Input { input, selection } => {
          let discard =
            (input.action == "discard").then(|| (input.document.clone(), input.revision));
          match status.act(input, selection).await? {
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
              reply::encode(reply::TimedAcceptance {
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
              reply::encode(value)
            },
            forge_status::StatusAction::Delta(patch) => {
              reply::encode(reply::StatusPatch {
                success: true,
                patch,
              })
            },
          }
        },
        StatusRequest::CloseView { document, view } => {
          status.close_view(&document, &view).await?;
          reply::encode(())
        },
        StatusRequest::BodySnapshot {
          document,
          file,
          generation,
        } => {
          reply::encode(status.body_snapshot(&document, file, generation).await?)
        },
        StatusRequest::Close { document } => reply::encode(reply::Closed {
          closed: status.close_collected(&document).await,
        }),
      }
    },
  }
}

async fn watch_status(
  status: &forge_status::StatusService,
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
          DocumentEvent::new(document, DocumentEventName::StatusChanged, reply::Resync {
            diagnostic: failure.into_iter().collect(),
          })
        else {
          return false;
        };
        sink.send_wait(Message::DocumentEvent(event)).await.is_ok()
      }
    })
    .await?;
  Ok(())
}
