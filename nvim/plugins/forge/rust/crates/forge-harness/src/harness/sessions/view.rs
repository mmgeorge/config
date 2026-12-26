//! Handle transcript and review requests for an open session.

use super::*;
use crate::session::timeline::SessionTimeline;

use crate::session::provider::terminal_status::BackgroundTerminalStatus;
use crate::session::timeline::{TranscriptSync, ViewReply, ViewRequest, diff_view::DiffUpdate};
use forge_buffer::patch::BufferSnapshot;
use forge_plan_review::review_document::WalkthroughResponse;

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
        let Self::Transcript(ViewReply::Snapshot { snapshot, .. }) = self else {
            crate::error::bail!("expected a document snapshot")
        };
        Ok(*snapshot)
    }

    /// Take the incremental transcript changes.
    pub fn into_sync(self) -> Result<TranscriptSync> {
        let Self::Transcript(ViewReply::Sync(sync)) = self else {
            crate::error::bail!("expected a synchronized transcript")
        };
        Ok(*sync)
    }
}

impl HarnessHost {
    /// Use the addressed session until its reply has left the timeline lock.
    pub async fn view(
        &self,
        session_id: Option<String>,
        request: ViewRequest,
    ) -> Result<SessionViewReply> {
        let _activity = self.admit().await?;
        let registry = self.registry().await?;
        let session_id = session_id.context("an explicit session_id is required")?;
        let (session, timeline) = registry.transcript(&session_id, request.document()).await?;
        if let Some(result) = crate::session::timeline::diff_view::update(
            timeline.clone(),
            &request,
            PathBuf::from(&registry.initialize.data_root),
            self.diff.clone(),
            self.syntax.clone(),
            self.repositories.clone(),
        )
        .await?
        {
            return Ok(SessionViewReply::Diff(result));
        }
        let Some(session) = session else {
            let closing = matches!(request, ViewRequest::Close { .. });
            let reply = self
                .render_transcript(&registry, None, &timeline, request)
                .await?;
            if closing {
                registry.release_closed_timelines().await;
            }
            return Ok(reply);
        };
        Ok(match request {
            ViewRequest::Recap { model } => SessionViewReply::Generated {
                text: self.generate_recap(&registry, &session, model).await?,
            },
            ViewRequest::SessionName {
                generation,
                opening_exchange_id,
            } => SessionViewReply::Generated {
                text: self
                    .generate_session_name(&registry, &session, *generation, opening_exchange_id)
                    .await?,
            },
            ViewRequest::TerminateTerminal { id } => {
                session.terminate_terminal(id).await?;
                SessionViewReply::Empty {}
            }
            ViewRequest::BackgroundTerminals => match session.terminals().await? {
                Some(snapshot) => SessionViewReply::Terminals(snapshot),
                None => SessionViewReply::Unavailable {
                    supported: false,
                    reason: "Provider does not expose background terminal inventory",
                    terminal: [],
                },
            },
            request => self.render_view(&registry, &session, request).await?,
        })
    }

    /// Read the saved source selected by the transcript.
    pub async fn saved_diff(
        &self,
        session_id: Option<String>,
        input: forge_buffer::input::DocumentInput,
    ) -> Result<forge_diff::saved_source::SavedDiffSource> {
        let _activity = self.admit().await?;
        let registry = self.registry().await?;
        let session_id = session_id.context("an explicit session_id is required")?;
        let (_session, timeline) = registry
            .transcript(&session_id, Some(&input.document))
            .await?;
        let action = SessionTimeline::lock(&timeline)?.action(input)?;
        let forge_transcript::action::TranscriptAction::Diff { source, .. } = action else {
            crate::error::bail!("transcript target is not a saved diff")
        };
        crate::session::timeline::saved_diff::load(
            source,
            Path::new(&registry.initialize.data_root),
            &self.repositories.reads,
            &self.diff,
        )
        .await
    }

    async fn render_view(
        &self,
        registry: &SessionRegistry,
        session: &Arc<SessionHandle>,
        request: ViewRequest,
    ) -> Result<SessionViewReply> {
        let session_view = &session.services.view;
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
                let admission = session.plan_review.admit(document.clone())?;
                let mut source = if let Some(revision) = revision {
                    let source = session_view
                        .plans()
                        .capture_plan_revision(plan_id, *revision)?;
                    ensure!(
                        forge_plan::digest_serialized(&source.document)? == *digest,
                        "plan revision changed before opening"
                    );
                    source
                } else {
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
                    .analyze(&self.syntax, || Ok(admission.check()?))
                    .await?;
                admission.check()?;
                let document = crate::plan::review_document::ReadOnlyPlanReview::new(
                    document.clone(),
                    view.clone(),
                    source,
                    width.clone(),
                )?;
                return Ok(SessionViewReply::Review(
                    session.plan_review.insert(document, admission)?,
                ));
            }
            ViewRequest::PlanBody {
                document,
                saved_source_digest,
                file,
            } => {
                return Ok(SessionViewReply::Review(
                    session
                        .plan_review
                        .load_body(document, saved_source_digest, file, &self.syntax)
                        .await?,
                ));
            }
            ViewRequest::PlanAction {
                input,
                selected_blocks,
            } => {
                if matches!(
                    input.action.as_str(),
                    "walkthrough_next" | "walkthrough_previous"
                ) {
                    return Ok(SessionViewReply::Walkthrough(Box::new(
                        session.plan_review.walkthrough(input, &self.syntax).await?,
                    )));
                }
                let result = session
                    .plan_review
                    .action(input.clone(), selected_blocks.as_deref())?;
                return Ok(SessionViewReply::Review(result));
            }
            ViewRequest::PlanDefinition {
                input,
                source,
                target,
            } => {
                return Ok(SessionViewReply::Review(
                    session.plan_review.definition(input, source, target)?,
                ));
            }
            ViewRequest::PlanSaveAnnotations {
                document,
                saved_source_digest,
                annotation,
            } => {
                session.plan_review.save_annotations(
                    document,
                    saved_source_digest,
                    annotation.clone(),
                )?;
                return Ok(SessionViewReply::Saved { saved: true });
            }
            ViewRequest::PlanView {
                document,
                view,
                width,
            } => {
                return Ok(SessionViewReply::Review(session.plan_review.view(
                    document,
                    view.clone(),
                    width.clone(),
                )?));
            }
            ViewRequest::PlanClose { document } => {
                session.plan_review.close(document).await?;
                return Ok(SessionViewReply::Empty {});
            }
            _ => {}
        }
        self.render_transcript(registry, Some(session), &session_view.timeline, request)
            .await
    }

    /// Serve a transcript document. Without a live `session`, the editor asks for highlighting.
    async fn render_transcript(
        &self,
        registry: &SessionRegistry,
        session: Option<&Arc<SessionHandle>>,
        timeline: &std::sync::Mutex<SessionTimeline>,
        request: ViewRequest,
    ) -> Result<SessionViewReply> {
        let data_root = Path::new(&registry.initialize.data_root);
        let result = match request {
            ViewRequest::Highlight { document } => {
                let workspace = match session {
                    Some(session) => {
                        PathBuf::from(&session.services.provider.catalog.read().await.workspace)
                    }
                    None => registry.runtime.workspace_kind().path().to_owned(),
                };
                crate::session::timeline::syntax::highlight(
                    timeline,
                    &document,
                    &self.syntax,
                    Some(&workspace),
                    self.markdown_math.as_deref(),
                    crate::session::timeline::linked_diff::Reader {
                        root: data_root,
                        workspace: &workspace,
                        repositories: &self.repositories,
                        engine: &self.diff,
                    },
                )
                .await?;
                return Ok(SessionViewReply::Empty {});
            }
            ViewRequest::ToolExport { document } => {
                let path = SessionTimeline::lock(timeline)?.export_tool(&document)?;
                return Ok(SessionViewReply::Export { path });
            }
            ViewRequest::Open {
                document,
                view,
                width,
            } => {
                let (mut timeline, loaded) =
                    SessionTimeline::lock_for_open(timeline, data_root, &width)?;
                if let Some(session) = session {
                    session.sync_pending_input(&mut timeline)?;
                }
                let mut opened =
                    timeline.open_prepared_attachment(document, view, width, None, loaded)?;
                if let Some(session) = session.filter(|_| opened.state.syntax_pending) {
                    self.schedule_syntax(session, &mut timeline);
                    opened.state.syntax_pending = false;
                }
                ViewReply::Open(Box::new(opened))
            }
            ViewRequest::Sync {
                ref document,
                revision,
            }
            | ViewRequest::HistoryBefore {
                ref document,
                revision,
            } => {
                let mut timeline = match request {
                    ViewRequest::HistoryBefore { .. } => {
                        SessionTimeline::lock_for_older(timeline, document)?
                    }
                    _ => SessionTimeline::lock(timeline)?,
                };
                if let Some(session) = session {
                    session.sync_pending_input(&mut timeline)?;
                }
                let mut sync = timeline.sync(document, revision)?;
                if let Some(session) = session.filter(|_| sync.state.syntax_pending) {
                    self.schedule_syntax(session, &mut timeline);
                    sync.state.syntax_pending = false;
                }
                ViewReply::Sync(Box::new(sync))
            }
            request => SessionTimeline::apply_request(timeline, request)?,
        };
        Ok(SessionViewReply::Transcript(result))
    }

    /// Name the captured opening or the current session using the Utility provider.
    async fn generate_session_name(
        &self,
        registry: &SessionRegistry,
        session: &SessionHandle,
        mut generation: TextGenerationConfig,
        opening_exchange_id: Option<String>,
    ) -> Result<String> {
        let data_root = session.services.view.data_root.clone();
        let session_id = session.services.view.session_id().to_owned();
        let outline = tokio::task::spawn_blocking(move || {
            let store = crate::history::ReadStore::current(&data_root)?;
            match opening_exchange_id {
                Some(id) => store.opening_name_outline(&session_id, &id),
                None => store.session_name_outline(&session_id),
            }
        })
        .await
        .context("read the session naming outline")??;
        let workspace = session
            .services
            .provider
            .catalog
            .read()
            .await
            .workspace
            .clone();
        generation.provider = registry
            .runtime
            .configured_provider_launch(generation.provider);
        self.utility_providers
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
    async fn generate_recap(
        &self,
        registry: &SessionRegistry,
        session: &SessionHandle,
        model: String,
    ) -> Result<String> {
        let history = {
            let store = crate::history::ReadStore::current(&session.services.view.data_root)?;
            crate::session::provider::text_generation::indexed_recap(
                &store,
                session.services.view.session_id(),
            )?
        };
        let workspace = session
            .services
            .provider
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
            data_root: session.services.view.data_root.clone(),
        };
        self.utility_providers
            .recap(&generation, &workspace, &history)
            .await
    }
}

impl SessionHandle {
    /// Ask the owning provider to terminate only the addressed terminal.
    async fn terminate_terminal(&self, id: String) -> Result<()> {
        let request = self.services.provider.catalog.read().await.clone();
        tokio::time::timeout(
            Duration::from_secs(8),
            self.provider_handle().terminal_terminate(
                request,
                &crate::session::provider::terminal::TerminalId::new(id)?,
            ),
        )
        .await
        .context("background terminal termination timed out")??;
        Ok(())
    }

    /// Read current terminal status when the binding supports background terminals.
    async fn terminals(&self) -> Result<Option<BackgroundTerminalStatus>> {
        if !self
            .provider_handle()
            .descriptor()
            .capability
            .background_terminals
        {
            return Ok(None);
        }
        Ok(Some(self.background_terminals().await?))
    }
}
