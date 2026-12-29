use {
  super::{StatusDocumentOutcome, StatusDocumentReply, StatusRequest, reply},
  crate::{StatusService, error::{Result, ensure}},
  base64::{Engine, engine::general_purpose::STANDARD},
  forge_buffer::identity::DocumentId,
  forge_git::rpc::write::receipt,
  forge_protocol::{
    RequestContext,
    contract::{DocumentEventName, RequestEventName},
    message::{DocumentEvent, RequestEvent},
    outbound,
  },
  serde_json::value::to_raw_value,
  std::path::PathBuf,
};

/// Execute a document operation and deliver its advisory events.
pub(crate) async fn document(
  status: &StatusService,
  request: StatusRequest,
  context: &RequestContext,
) -> Result<StatusDocumentOutcome> {
  let reply = match request {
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
        watch_status(status, &snapshot.document, context.sender()).await?;
      }
      StatusDocumentReply::Snapshot(snapshot)
    },
    StatusRequest::Open {
      document,
      workspace,
      diff_view,
    } => {
      open(status, document, workspace, diff_view, context).await?
    },
    StatusRequest::RestoreBranchIndex { input, selection } => {
      StatusDocumentReply::Snapshot(status.restore_branch_index(input, selection).await?)
    },
    StatusRequest::Review { input, selection } => {
      StatusDocumentReply::Delta(status.review(input, selection).await?)
    },
    StatusRequest::CaptureDiscussion { source } => {
      let (data_root, workspace, source) = source.resolve(status).await?;
      return Ok(StatusDocumentOutcome::Capture { data_root, workspace, source });
    },
    StatusRequest::MapDiscussion {
      source,
      blob,
      ranges,
    } => {
      let (data_root, _, source) = source.resolve(status).await?;
      return Ok(StatusDocumentOutcome::Map { data_root, source, blob, ranges });
    },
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
  };
  Ok(StatusDocumentOutcome::Reply(reply))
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
  context: &RequestContext,
) -> Result<StatusDocumentReply> {
  let (snapshot, timing) = status
    .open_with_view(document, workspace, diff_view)
    .await?;
  watch_status(status, &snapshot.document, context.sender()).await?;
  let serialization_started = std::time::Instant::now();
  let result = to_raw_value(&snapshot)?;
  context.sender().send_progress(RequestEvent::new(
    context.id(),
    RequestEventName::RepositoryStatusDocumentProgress,
    reply::OpenProgress {
      phase: "open",
      native: timing,
      router_serialization_ms: serialization_started.elapsed().as_millis(),
    },
  )?)?;
  Ok(StatusDocumentReply::Open(result))
}

async fn apply_input(
  status: &StatusService,
  input: crate::StatusInput,
  selection: Option<crate::StatusSelection>,
) -> Result<StatusDocumentReply> {
  let discard =
    (input.action == "discard").then(|| (input.document.clone(), input.revision));
  Ok(match status.act(input, selection).await? {
    crate::StatusAction::Accepted(accepted, ticket) => {
      let serialization_started = std::time::Instant::now();
      drop(ticket);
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
    crate::StatusAction::Write(ticket) => {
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
    crate::StatusAction::Delta(patch) => {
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
  sink: &outbound::Sender,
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
        sink.send(event).await.is_ok()
      }
    })
    .await?;
  Ok(())
}
