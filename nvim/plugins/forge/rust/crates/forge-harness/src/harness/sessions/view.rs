//! Handle transcript and review requests for an open session.

use {
  super::*,
  crate::{
    plan::review_document::PlanReviewStore,
    session::{
      provider::{SessionProvider, terminal_status::BackgroundTerminalStatus},
      timeline::{SessionTimeline, TranscriptSync, ViewReply, ViewRequest, diff_view::DiffUpdate},
    },
  },
  forge_buffer::patch::BufferSnapshot,
  forge_plan_review::review_document::WalkthroughResponse,
};

/// Release the timeline lock before the transport encodes a view reply.
#[derive(serde::Serialize)]
#[serde(untagged)]
pub enum SessionViewReply {
  Empty {},
  Saved {
    saved: bool,
  },
  Export {
    path: PathBuf,
  },
  Generated {
    text: String,
  },
  Terminals(BackgroundTerminalStatus),
  Unavailable {
    supported: bool,
    reason: &'static str,
    terminal: [(); 0],
  },
  Diff(DiffUpdate),
  Review(ReviewResponse),
  Walkthrough(Box<WalkthroughResponse>),
  Transcript(ViewReply),
}

impl SessionViewReply {
  /// Take the requested transcript or status document.
  pub fn into_snapshot(self) -> Result<BufferSnapshot> {
    let Self::Transcript(ViewReply::Snapshot { snapshot, .. }) = self
    else {
      crate::error::bail!("expected a document snapshot")
    };
    Ok(*snapshot)
  }

  /// Take the incremental transcript changes.
  pub fn into_sync(self) -> Result<TranscriptSync> {
    let Self::Transcript(ViewReply::Sync(sync)) = self
    else {
      crate::error::bail!("expected a synchronized transcript")
    };
    Ok(*sync)
  }
}

pub(super) async fn render_view(
  host: &HarnessHost,
  registry: &SessionRegistry,
  session: &Arc<SessionHandle>,
  request: ViewRequest,
) -> Result<SessionViewReply> {
  let session_view = &session.context.view;
  let reviews = session.get::<PlanReviewStore>();
  match &request {
    ViewRequest::PlanOpen {
      expanded_files,
      document,
      view,
      plan_id,
      digest,
      revision,
      width,
      saved_source_digest,
      focused_annotation: _,
    } => {
      let admission = reviews.admit(document.clone())?;
      let mut source = if let Some(revision) = revision {
        let source = session_view
          .plans()
          .capture_plan_revision(plan_id, *revision)?;
        ensure!(
          forge_plan::digest_serialized(&source.document)? == *digest,
          "plan revision changed before opening"
        );
        source
      }
      else {
        session_view.plans().capture_plan_review(plan_id, digest)?
      };
      source.execution_review = session_view.execution_review(plan_id).await?;
      admission.check()?;
      if let Some(expected) = saved_source_digest {
        ensure!(
          expected == &source.saved_digest,
          "saved plan source changed before recovering annotations"
        );
      }
      source.open_files(expanded_files)?;
      source
        .analyze(&host.syntax, || Ok(admission.check()?))
        .await?;
      admission.check()?;
      let document = crate::plan::review_document::ReadOnlyPlanReview::new(
        document.clone(),
        view.clone(),
        source,
        width.clone(),
      )?;
      return Ok(SessionViewReply::Review(reviews.insert(document, admission)?));
    },
    ViewRequest::PlanBody {
      document,
      saved_source_digest,
      file,
    } => {
      return Ok(SessionViewReply::Review(
        reviews
          .load_body(document, saved_source_digest, file, &host.syntax)
          .await?,
      ));
    },
    ViewRequest::PlanAction {
      input,
      selected_blocks,
    } => {
      if matches!(input.action.as_str(), "walkthrough_next" | "walkthrough_previous") {
        return Ok(SessionViewReply::Walkthrough(Box::new(
          reviews.walkthrough(input, &host.syntax).await?,
        )));
      }
      let result = reviews.action(input.clone(), selected_blocks.as_deref())?;
      return Ok(SessionViewReply::Review(result));
    },
    ViewRequest::PlanDefinition {
      input,
      source,
      target,
    } => {
      return Ok(SessionViewReply::Review(reviews.definition(input, source, target)?));
    },
    ViewRequest::PlanSaveAnnotations {
      document,
      saved_source_digest,
      annotation,
    } => {
      reviews.save_annotations(document, saved_source_digest, annotation.clone())?;
      return Ok(SessionViewReply::Saved { saved: true });
    },
    ViewRequest::PlanView {
      document,
      view,
      width,
    } => {
      return Ok(SessionViewReply::Review(reviews.view(
        document,
        view.clone(),
        width.clone(),
      )?));
    },
    ViewRequest::PlanClose { document } => {
      reviews.close(document).await?;
      return Ok(SessionViewReply::Empty {});
    },
    _ => {},
  }
  let timeline = session.get::<SharedTimeline>();
  render_transcript(host, registry, Some(session), timeline, request).await
}

/// Serve a transcript document. Without a live `session`, the editor asks for
/// highlighting.
pub(super) async fn render_transcript(
  host: &HarnessHost,
  registry: &SessionRegistry,
  session: Option<&Arc<SessionHandle>>,
  timeline: &SharedTimeline,
  request: ViewRequest,
) -> Result<SessionViewReply> {
  let data_root = Path::new(&registry.initialize.data_root);
  let result = match request {
    ViewRequest::Highlight { document } => {
      let workspace = match session {
        Some(session) => PathBuf::from(&session.get::<SessionProvider>().catalog.read().await.workspace),
        None => registry.runtime.workspace_kind().path().to_owned(),
      };
      crate::session::timeline::syntax::highlight(
        timeline,
        &document,
        &host.syntax,
        Some(&workspace),
        host.markdown_math.as_deref(),
        crate::session::timeline::linked_diff::Reader {
          root: data_root,
          workspace: &workspace,
          repositories: &host.repositories,
          engine: &host.diff,
        },
      )
      .await?;
      return Ok(SessionViewReply::Empty {});
    },
    ViewRequest::ToolExport { document } => {
      let path = timeline.update(|timeline| timeline.export_tool(&document))?;
      return Ok(SessionViewReply::Export { path });
    },
    ViewRequest::Open {
      document,
      view,
      width,
    } => {
      timeline.with_open(data_root, width, |timeline, width, loaded| {
        if let Some(session) = session {
          attachment::sync_pending_input(session, timeline)?;
        }
        let mut opened = timeline.open_prepared_attachment(document, view, width, None, loaded)?;
        if let Some(session) = session.filter(|_| opened.state.syntax_pending) {
          host.schedule_syntax(session, timeline);
          opened.state.syntax_pending = false;
        }
        Ok(ViewReply::Open(Box::new(opened)))
      })?
    },
    ViewRequest::Sync {
      ref document,
      revision,
    }
    | ViewRequest::HistoryBefore {
      ref document,
      revision,
    } => {
      let sync = |timeline: &mut SessionTimeline| {
        if let Some(session) = session {
          attachment::sync_pending_input(session, timeline)?;
        }
        let mut sync = timeline.sync(document, revision)?;
        if let Some(session) = session.filter(|_| sync.state.syntax_pending) {
          host.schedule_syntax(session, timeline);
          sync.state.syntax_pending = false;
        }
        Ok(ViewReply::Sync(Box::new(sync)))
      };
      match request {
        ViewRequest::HistoryBefore { .. } => timeline.with_older(document, sync)?,
        _ => timeline.update(sync)?,
      }
    },
    request => timeline.apply_request(request)?,
  };
  Ok(SessionViewReply::Transcript(result))
}

/// Name the captured opening or the current session using the Utility provider.
pub(super) async fn generate_session_name(
  host: &HarnessHost,
  registry: &SessionRegistry,
  session: &SessionHandle,
  mut generation: TextGenerationConfig,
  opening_exchange_id: Option<String>,
) -> Result<String> {
  let data_root = session.context.view.data_root.clone();
  let session_id = session.context.view.session_id().to_owned();
  let outline = tokio::task::spawn_blocking(move || {
    let store = crate::history::ReadStore::current(&data_root)?;
    match opening_exchange_id {
      Some(id) => crate::history::transcript::opening_name_outline(&store, &session_id, &id),
      None => crate::history::transcript::session_name_outline(&store, &session_id),
    }
  })
  .await
  .context("read the session naming outline")??;
  let workspace = session
    .get::<SessionProvider>()
    .catalog
    .read()
    .await
    .workspace
    .clone();
  generation.provider = registry
    .runtime
    .configured_provider_launch(generation.provider);
  host
    .utility_providers
    .generate(
      &generation,
      &workspace,
      crate::session::provider::TextGeneration::SessionName,
      &outline,
      None,
    )
    .await
}

/// Generate a recap from indexed history with the requested model.
pub(super) async fn generate_recap(
  host: &HarnessHost,
  registry: &SessionRegistry,
  session: &SessionHandle,
  model: String,
) -> Result<String> {
  let history = {
    let store = crate::history::ReadStore::current(&session.context.view.data_root)?;
    crate::session::provider::text_generation::indexed_recap(
      &store,
      session.context.view.session_id(),
    )?
  };
  let workspace = session
    .get::<SessionProvider>()
    .catalog
    .read()
    .await
    .workspace
    .clone();
  let provider = session.provider_handle().descriptor().kind.clone();
  let launch = registry.runtime.provider_launch(provider.as_str())?;
  let generation = TextGenerationConfig {
    provider: registry.runtime.configured_provider_launch(launch),
    model,
    reasoning_effort: None,
    service_tier: Default::default(),
    data_root: session.context.view.data_root.clone(),
  };
  host
    .utility_providers
    .recap(&generation, &workspace, &history)
    .await
}

/// Ask the owning provider to terminate only the addressed terminal.
pub(super) async fn terminate_terminal(session: &SessionHandle, id: String) -> Result<()> {
  let request = session.get::<SessionProvider>().catalog.read().await.clone();
  tokio::time::timeout(
    Duration::from_secs(8),
    session
      .provider_handle()
      .terminal_terminate(request, &crate::session::provider::terminal::TerminalId::new(id)?),
  )
  .await
  .context("background terminal termination timed out")??;
  Ok(())
}

/// Read current terminal status when the binding supports background terminals.
pub(super) async fn terminals(session: &SessionHandle) -> Result<Option<BackgroundTerminalStatus>> {
  if !session
    .provider_handle()
    .descriptor()
    .capability
    .background_terminals
  {
    return Ok(None);
  }
  Ok(Some(session.background_terminals().await?))
}
