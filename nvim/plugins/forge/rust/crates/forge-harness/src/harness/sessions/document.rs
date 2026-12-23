//! Retain the addressed session and admission while a document request is active.

use super::*;

use crate::session::presentation::session::{
    PresentationOpen, PresentationReply, PresentationRequest, PresentationSync,
    diff_view::DiffUpdate,
};
use crate::session::provider::terminal_status::BackgroundTerminalStatus;
use forge_buffer::patch::{BufferPatch, BufferSnapshot};
use forge_plan_review::review_document::WalkthroughDelivery;

/// The owner releases presentation locks before the transport encodes the selected delivery.
#[derive(serde::Serialize)]
#[serde(untagged)]
pub enum DocumentReply {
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
    Review(ReviewDelivery),
    Walkthrough(Box<WalkthroughDelivery>),
    Presentation(PresentationReply),
}

impl DocumentReply {
    /// Take the requested transcript or status document.
    pub fn into_snapshot(self) -> Result<BufferSnapshot> {
        let Self::Presentation(PresentationReply::Snapshot { snapshot, .. }) = self else {
            crate::error::bail!("expected a document snapshot")
        };
        Ok(*snapshot)
    }

    /// Take the initial transcript and its status document.
    pub fn into_open(self) -> Result<PresentationOpen> {
        let Self::Presentation(PresentationReply::Open(open)) = self else {
            crate::error::bail!("expected an opened presentation")
        };
        Ok(*open)
    }

    /// Take the incremental transcript delivery.
    pub fn into_sync(self) -> Result<PresentationSync<BufferPatch>> {
        let Self::Presentation(PresentationReply::Sync(sync)) = self else {
            crate::error::bail!("expected a synchronized presentation")
        };
        Ok(*sync)
    }

    /// Take a plan review delivery, including open and patch responses.
    pub fn into_review(self) -> Result<ReviewDelivery> {
        let Self::Review(review) = self else {
            crate::error::bail!("expected a plan review response")
        };
        Ok(review)
    }
}

/// One document operation against the admitted owner, including its presentation state.
pub struct SessionDocument<'runtime> {
    runtime: &'runtime HarnessHost,
    _activity: RwLockReadGuard<'runtime, ()>,
    _registry: Arc<SessionRegistry>,
    controller: Arc<SessionControl>,
    session_id: String,
}

impl HarnessHost {
    /// Resolve the exact controller and block shutdown until the document operation finishes.
    pub async fn document(&self, session_id: Option<String>) -> Result<SessionDocument<'_>> {
        let activity = self.admit().await?;
        let registry = self.registry().await?;
        let session_id = session_id.context("an explicit session_id is required")?;
        let controller = registry.owner(&session_id).await?;
        Ok(SessionDocument {
            runtime: self,
            _activity: activity,
            _registry: registry,
            controller,
            session_id,
        })
    }
}

impl SessionDocument<'_> {
    /// Capture only the saved source addressed by this document action.
    pub async fn saved_diff(
        self,
        input: forge_buffer::input::DocumentInput,
    ) -> Result<forge_diff::saved_source::SavedDiffSource> {
        let controller = self.controller;
        let action = controller
            .presentation
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Poisoned("session presentation lock poisoned")
            })?
            .action(input)?;
        match action {
            crate::session::presentation::projection::TranscriptAction::Diff {
                text,
                checkpoint,
                ..
            } => {
                let data_root = controller.data_root.clone();
                tokio::task::spawn_blocking(move || {
                    crate::session::presentation::saved_diff::capture(
                        &data_root,
                        checkpoint.as_ref(),
                        text,
                    )
                })
                .await
                .context("saved diff source worker failed")
            }
            crate::session::presentation::projection::TranscriptAction::CheckpointDiff {
                source,
            } => {
                crate::session::presentation::saved_diff::capture_indexed(
                    &controller.data_root,
                    source,
                    &self.runtime.repositories.reads,
                    &self.runtime.diff,
                )
                .await
            }
            crate::session::presentation::projection::TranscriptAction::ProviderChanges {
                source,
            } => {
                crate::session::presentation::saved_diff::capture_reported(
                    &controller.data_root,
                    source,
                    &self.runtime.repositories.reads,
                )
                .await
            }
            crate::session::presentation::projection::TranscriptAction::IndexedPlanPatch {
                source,
            } => {
                crate::session::presentation::saved_diff::capture_plan_patch(
                    &controller.data_root,
                    source,
                    &self.runtime.repositories.reads,
                )
                .await
            }
            _ => crate::error::bail!("transcript target is not a saved diff"),
        }
    }

    /// Apply a diff operation before considering any other document action.
    pub async fn update_diff(&self, request: &PresentationRequest) -> Result<Option<DiffUpdate>> {
        crate::session::presentation::session::diff_view::update(
            self.controller.presentation.clone(),
            request,
            self.controller.data_root.clone(),
            self.runtime.diff.clone(),
            self.runtime.syntax.clone(),
            self.runtime.repositories.clone(),
        )
        .await
    }

    /// Name the captured opening or the current conversation using the Utility provider.
    pub async fn generate_session_name(
        self,
        mut generation: TextGenerationConfig,
        opening_exchange_id: Option<String>,
    ) -> Result<String> {
        let data_root = self.controller.data_root.clone();
        let session_id = self.session_id;
        let outline = tokio::task::spawn_blocking(move || {
            let store = crate::history::HistoryReader::current(&data_root)?;
            match opening_exchange_id {
                Some(id) => store.opening_name_outline(&session_id, &id),
                None => store.session_name_outline(&session_id),
            }
        })
        .await
        .context("read the session naming outline")??;
        let workspace = self
            .controller
            .provider
            .catalog
            .read()
            .await
            .workspace
            .clone();
        generation.provider = self
            ._registry
            .runtime
            .configured_provider_launch(generation.provider);
        self.runtime
            .generation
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
    pub async fn generate_recap(self, model: String) -> Result<String> {
        let history = {
            let store = crate::history::HistoryReader::current(&self.controller.data_root)?;
            crate::session::provider::text_generation::indexed_recap(&store, &self.session_id)?
        };
        let workspace = self
            .controller
            .provider
            .catalog
            .read()
            .await
            .workspace
            .clone();
        let provider = self.controller.provider_handle().descriptor().kind.clone();
        let launch = self._registry.runtime.provider_launch(provider.as_str())?;
        let generation = TextGenerationConfig {
            provider: self._registry.runtime.configured_provider_launch(launch),
            model,
            reasoning_effort: None,
            service_tier: Default::default(),
            auto_compaction: Default::default(),
            data_root: self.controller.data_root.clone(),
        };
        self.runtime
            .generation
            .recap(&generation, &workspace, &history)
            .await
    }

    /// Ask the owning provider to terminate only the addressed terminal.
    pub async fn terminate_terminal(self, id: String) -> Result<()> {
        let request = self.controller.provider.catalog.read().await.clone();
        tokio::time::timeout(
            Duration::from_secs(8),
            self.controller.provider_handle().terminal_terminate(
                request,
                &crate::session::provider::terminal::TerminalId::new(id)?,
            ),
        )
        .await
        .context("background terminal termination timed out")??;
        Ok(())
    }

    /// Read current terminal status when the binding supports background terminals.
    pub async fn terminals(self) -> Result<Option<BackgroundTerminalStatus>> {
        if !self
            .controller
            .provider_handle()
            .descriptor()
            .capability
            .background_terminals
        {
            return Ok(None);
        }
        Ok(Some(self.controller.background_terminals().await?))
    }

    /// Update the owner-held transcript or plan review document.
    pub async fn render(self, request: PresentationRequest) -> Result<DocumentReply> {
        let controller = self.controller;
        match &request {
            crate::session::presentation::session::PresentationRequest::Highlight { document } => {
                let job = controller
                    .presentation
                    .lock()
                    .map_err(|_| {
                        crate::error::HarnessError::Poisoned("session presentation lock poisoned")
                    })?
                    .capture_syntax(document)?;
                if let Some(job) = job {
                    let workspace =
                        PathBuf::from(&controller.provider.catalog.read().await.workspace);
                    let highlighted = job
                        .analyze(
                            &self.runtime.syntax,
                            Some(&workspace),
                            self.runtime.markdown_math.as_deref(),
                            crate::session::presentation::linked_diff::Reader {
                                root: &controller.data_root,
                                workspace: &workspace,
                                repositories: &self.runtime.repositories,
                                engine: &self.runtime.diff,
                            },
                        )
                        .await?;
                    controller
                        .presentation
                        .lock()
                        .map_err(|_| {
                            crate::error::HarnessError::Poisoned(
                                "session presentation lock poisoned",
                            )
                        })?
                        .apply_syntax(document, &job, highlighted)?;
                }
                return Ok(DocumentReply::Empty {});
            }
            crate::session::presentation::session::PresentationRequest::PlanOpen {
                expanded_files,
                document,
                view,
                plan_id,
                digest,
                revision,
                width,
                saved_source_digest,
                focused_annotation,
            } => {
                let admission = controller.plan_review.admit(document.clone())?;
                let mut source = if let Some(revision) = revision {
                    let source = controller
                        .observer
                        .capture_plan_revision(plan_id, *revision)?;
                    ensure!(
                        forge_plan::digest_serialized(&source.document)? == *digest,
                        "plan revision changed before opening"
                    );
                    source
                } else {
                    controller.observer.capture_plan_review(plan_id, digest)?
                };
                admission.check()?;
                if let Some(expected) = saved_source_digest {
                    ensure!(
                        expected == &source.saved_digest,
                        "saved plan source changed before recovering annotations"
                    );
                }
                if let Some(design) = &source.document.design {
                    source.files = Some(source.analysis.clone().run(|| {
                        crate::session::planning::review_files::ReviewFiles::new(
                            design,
                            &source.rendered,
                            expanded_files,
                        )
                    })?);
                }
                analyze_plan_source(&mut source, &self.runtime.syntax, || Ok(admission.check()?))
                    .await?;
                admission.check()?;
                controller.plan_review.reuse_symbols(&mut source)?;
                let document = crate::session::planning::review_document::ReadOnlyPlanReview::new(
                    document.clone(),
                    view.clone(),
                    source,
                    width.clone(),
                    focused_annotation.clone(),
                )?;
                return Ok(DocumentReply::Review(
                    controller.plan_review.insert(document, admission)?,
                ));
            }
            crate::session::presentation::session::PresentationRequest::PlanBody {
                document,
                saved_source_digest,
                file,
            } => {
                return Ok(DocumentReply::Review(
                    controller
                        .plan_review
                        .load_body(document, saved_source_digest, file, &self.runtime.syntax)
                        .await?,
                ));
            }
            crate::session::presentation::session::PresentationRequest::PlanAction {
                input,
                selected_blocks,
            } => {
                if matches!(
                    input.action.as_str(),
                    "walkthrough_next" | "walkthrough_previous"
                ) {
                    return Ok(DocumentReply::Walkthrough(Box::new(
                        controller
                            .plan_review
                            .walkthrough(input, &self.runtime.syntax)
                            .await?,
                    )));
                }
                if matches!(input.action.as_str(), "jump_entity" | "open") {
                    controller
                        .plan_review
                        .prepare_declaration_jump(input)
                        .await?;
                }
                let result = controller
                    .plan_review
                    .action(input.clone(), selected_blocks.as_deref())?;
                return Ok(DocumentReply::Review(result));
            }
            crate::session::presentation::session::PresentationRequest::PlanDefinition {
                input,
                source,
                target,
            } => {
                return Ok(DocumentReply::Review(
                    controller.plan_review.definition(input, source, target)?,
                ));
            }
            crate::session::presentation::session::PresentationRequest::PlanSaveAnnotations {
                document,
                saved_source_digest,
                annotation,
            } => {
                controller.plan_review.save_annotations(
                    document,
                    saved_source_digest,
                    annotation.clone(),
                )?;
                return Ok(DocumentReply::Saved { saved: true });
            }
            crate::session::presentation::session::PresentationRequest::PlanView {
                document,
                view,
                width,
            } => {
                return Ok(DocumentReply::Review(controller.plan_review.view(
                    document,
                    view.clone(),
                    width.clone(),
                )?));
            }
            crate::session::presentation::session::PresentationRequest::PlanClose { document } => {
                controller.plan_review.close(document).await?;
                return Ok(DocumentReply::Empty {});
            }
            _ => {}
        }
        if let crate::session::presentation::session::PresentationRequest::ToolExport { document } =
            request
        {
            let path = controller
                .presentation
                .lock()
                .map_err(|_| {
                    crate::error::HarnessError::Poisoned("session presentation lock poisoned")
                })?
                .export_tool(&document)?;
            return Ok(DocumentReply::Export { path });
        }
        let indexed = if matches!(&request, PresentationRequest::Open { .. }) {
            Some(crate::history::HistoryReader::current(
                &controller.data_root,
            )?)
        } else {
            None
        };
        let mut presentation = controller.presentation.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("session presentation lock poisoned")
        })?;
        if matches!(
            &request,
            PresentationRequest::Open { .. }
                | PresentationRequest::Sync { .. }
                | PresentationRequest::HistoryBefore { .. }
        ) {
            controller.project_input(&mut presentation)?;
        }
        if let Some(store) = &indexed
            && let PresentationRequest::Open {
                document,
                view,
                width,
            } = request
        {
            let mut opened = presentation.open_with_history(store, document, view, width)?;
            if opened.syntax_pending {
                self.runtime.schedule_syntax(&controller, &mut presentation);
                opened.syntax_pending = false;
            }
            return Ok(DocumentReply::Presentation(PresentationReply::Open(
                Box::new(opened),
            )));
        }
        let mut result = presentation.dispatch(request)?;
        if let PresentationReply::Sync(sync) = &mut result
            && sync.syntax_pending
        {
            self.runtime.schedule_syntax(&controller, &mut presentation);
            sync.syntax_pending = false;
        }
        Ok(DocumentReply::Presentation(result))
    }
}
