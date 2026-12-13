//! Retain the addressed session and admission while a document request is active.

use super::*;

#[derive(serde::Serialize)]
struct PreviewCount {
    count: usize,
}

#[derive(serde::Serialize)]
struct SavedDocument {
    saved: bool,
}

#[derive(serde::Serialize)]
struct ToolExport {
    path: PathBuf,
}

use crate::buffer::session::PresentationRequest;
use crate::provider::{TextGeneration, terminal_status::BackgroundTerminalStatus};

/// One document operation against the admitted owner, including its presentation state.
pub struct SessionDocument<'runtime> {
    runtime: &'runtime SessionRuntime,
    _activity: RwLockReadGuard<'runtime, ()>,
    registry: Arc<SessionControllerRegistry>,
    controller: Arc<SessionController>,
    session_id: String,
}

impl SessionRuntime {
    /// Resolve the exact controller and block shutdown until the document operation finishes.
    pub async fn document(&self, session_id: Option<String>) -> Result<SessionDocument<'_>> {
        let activity = self.admit().await?;
        let registry = self.registry().await?;
        let session_id = session_id.context("an explicit session_id is required")?;
        let controller = registry.owner(&session_id).await?;
        Ok(SessionDocument {
            runtime: self,
            _activity: activity,
            registry,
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
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
            .action(input)?;
        match action {
            crate::buffer::projection::TranscriptAction::Diff {
                text, checkpoint, ..
            } => {
                let data_root = controller.data_root.clone();
                tokio::task::spawn_blocking(move || {
                    crate::buffer::saved_diff::capture(&data_root, checkpoint.as_ref(), text)
                })
                .await
                .context("saved diff source worker failed")
            }
            crate::buffer::projection::TranscriptAction::CheckpointDiff { source } => {
                crate::buffer::saved_diff::capture_indexed(
                    &controller.data_root,
                    source,
                    &self.runtime.repositories.reads,
                    &self.runtime.diff,
                )
                .await
            }
            crate::buffer::projection::TranscriptAction::ProviderChanges { source } => {
                crate::buffer::saved_diff::capture_reported(
                    &controller.data_root,
                    source,
                    &self.runtime.repositories.reads,
                )
                .await
            }
            crate::buffer::projection::TranscriptAction::IndexedPlanPatch { source } => {
                crate::buffer::saved_diff::capture_plan_patch(
                    &controller.data_root,
                    source,
                    &self.runtime.repositories.reads,
                )
                .await
            }
            _ => anyhow::bail!("transcript target is not a saved diff"),
        }
    }

    /// Apply a diff operation before considering any other document action.
    pub async fn update_diff(&self, request: &PresentationRequest) -> Result<Option<Value>> {
        crate::buffer::session::diff_view::update(
            self.controller.presentation.clone(),
            request,
            self.controller.data_root.clone(),
            self.runtime.diff.clone(),
            self.runtime.syntax.clone(),
            self.runtime.repositories.clone(),
        )
        .await
    }

    /// Generate a name or recap from indexed history with the requested model.
    pub async fn generate(self, purpose: TextGeneration, model: String) -> Result<String> {
        let history = {
            let store = crate::storage::HistoryReader::current(&self.controller.data_root)?;
            crate::provider::text_generation::indexed_history(purpose, &store, &self.session_id)?
        };
        let request = self.controller.catalog_request.read().await.clone();
        let text = self
            .controller
            .provider_handle()
            .generate_text(
                request,
                purpose,
                forge_provider_api::ModelSelection {
                    model: Some(model),
                    ..Default::default()
                },
                &history,
            )
            .await?;
        purpose.validate(&text)
    }

    /// Ask the owning provider to terminate only the addressed terminal.
    pub async fn terminate_terminal(self, id: String) -> Result<()> {
        let request = self.controller.catalog_request.read().await.clone();
        tokio::time::timeout(
            Duration::from_secs(8),
            self.controller
                .provider_handle()
                .terminal_terminate(request, &crate::provider::terminal::TerminalId::new(id)?),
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
    pub async fn render(self, request: PresentationRequest) -> Result<Value> {
        let controller = self.controller;
        let session_id = self.session_id;
        let registry = self.registry;
        match &request {
            crate::buffer::session::PresentationRequest::Highlight { document } => {
                let job = controller
                    .presentation
                    .lock()
                    .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
                    .capture_syntax(document)?;
                if let Some(job) = job {
                    let workspace =
                        PathBuf::from(&controller.catalog_request.read().await.workspace);
                    let highlighted = job
                        .analyze(
                            &self.runtime.syntax,
                            Some(&workspace),
                            self.runtime.markdown_math.as_deref(),
                        )
                        .await?;
                    controller
                        .presentation
                        .lock()
                        .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
                        .apply_syntax(document, &job, highlighted)?;
                }
                return Ok(serde_json::to_value(Empty {})?);
            }
            crate::buffer::session::PresentationRequest::PlanOpen {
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
                let capture_started = Instant::now();
                let admission = controller.plan_review.admit(document.clone())?;
                let mut source = if let Some(revision) = revision {
                    let source = controller
                        .observer
                        .capture_plan_revision(plan_id, *revision)?;
                    ensure!(
                        crate::plan::digest(&serde_json::to_vec(&source.document)?) == *digest,
                        "plan revision changed before opening"
                    );
                    source
                } else {
                    controller.observer.capture_plan_review(plan_id, digest)?
                };
                if source.document.design.is_some() {
                    let trace = registry.runtime.trace();
                    if trace.is_enabled() {
                        let trace = crate::plan::review_source::ReviewTrace {
                            store: crate::plan::diagnostics(trace),
                            session_id: session_id.clone(),
                        };
                        source.trace = Some(trace);
                    }
                }
                if let Some(trace) = &source.trace {
                    trace.record(
                        "plan.review.capture",
                        capture_started.elapsed(),
                        source
                            .document
                            .design
                            .as_ref()
                            .map_or(0, |design| design.proposed_source.len()),
                    );
                }
                admission.check()?;
                if let Some(expected) = saved_source_digest {
                    ensure!(
                        expected == &source.saved_digest,
                        "saved plan source changed before recovering annotations"
                    );
                }
                if let Some(design) = &source.document.design {
                    source.files = Some(source.analysis.clone().run(|| {
                        crate::plan::review_files::ReviewFiles::new(
                            design,
                            &source.rendered,
                            expanded_files,
                        )
                    })?);
                }
                let syntax_started = Instant::now();
                analyze_plan_source(
                    &mut source,
                    &self.runtime.syntax,
                    || Ok(admission.check()?),
                    None,
                )
                .await?;
                if let Some(trace) = &source.trace {
                    trace.record(
                        "plan.review.syntax",
                        syntax_started.elapsed(),
                        source.syntax.declaration.len(),
                    );
                }
                admission.check()?;
                controller.plan_review.reuse_symbols(&mut source)?;
                let document = crate::plan::review_document::ReadOnlyPlanReview::new(
                    document.clone(),
                    view.clone(),
                    source,
                    width.clone(),
                    focused_annotation.clone(),
                )?;
                return controller.plan_review.insert(document, admission);
            }
            crate::buffer::session::PresentationRequest::PlanBody {
                document,
                saved_source_digest,
                file,
            } => {
                return controller
                    .plan_review
                    .load_body(document, saved_source_digest, file, &self.runtime.syntax)
                    .await;
            }
            crate::buffer::session::PresentationRequest::PlanAction {
                input,
                selected_blocks,
            } => {
                if matches!(
                    input.action.as_str(),
                    "walkthrough_next" | "walkthrough_previous"
                ) {
                    return Ok(serde_json::to_value(
                        controller
                            .plan_review
                            .walkthrough(input, &self.runtime.syntax)
                            .await?,
                    )?);
                }
                let preview_trace = (input.action == "rename_entity").then(|| {
                    crate::plan::edit_trace::PlanEditTrace::new(
                        crate::plan::diagnostics(registry.runtime.trace()),
                        &session_id,
                        "plan.rename.preview",
                        crate::plan::edit_trace::EditSelection {
                            operation_id: Some(format!(
                                "preview:{}:{}",
                                input.document.0, input.sequence.0
                            )),
                            document: Some(input.document.0.clone()),
                            revision: Some(input.revision.0),
                            plan_id: None,
                        },
                    )
                });
                let preview = preview_trace
                    .as_ref()
                    .map(|trace| trace.stage("preview.total"));
                let trace = if matches!(input.action.as_str(), "jump_entity" | "open") {
                    crate::declaration::trace::new(registry.runtime.trace(), &session_id, input)
                } else {
                    None
                };
                let total = trace.as_ref().map(|trace| trace.stage("total", None));
                if matches!(input.action.as_str(), "jump_entity" | "open") {
                    controller
                        .plan_review
                        .prepare_declaration_jump(input, trace.as_ref())
                        .await?;
                }
                let stage = trace.as_ref().map(|trace| trace.stage("action", None));
                let result = controller
                    .plan_review
                    .action(input.clone(), selected_blocks.as_deref())?;
                if let Some(stage) = preview {
                    stage.complete(serde_json::to_value(PreviewCount {
                        count: result
                            .get("rename")
                            .and_then(|rename| rename.get("preview"))
                            .and_then(Value::as_array)
                            .map_or(0, Vec::len),
                    })?);
                }
                if let Some(stage) = stage {
                    stage.complete(serde_json::to_value(Empty {})?);
                }
                let result = serde_json::to_value(result)?;
                if let Some(stage) = total {
                    stage.complete(serde_json::to_value(Empty {})?);
                }
                return Ok(result);
            }
            crate::buffer::session::PresentationRequest::PlanDefinition {
                input,
                source,
                target,
            } => {
                return controller.plan_review.definition(input, source, target);
            }
            crate::buffer::session::PresentationRequest::PlanSaveAnnotations {
                document,
                saved_source_digest,
                annotation,
            } => {
                controller.plan_review.save_annotations(
                    document,
                    saved_source_digest,
                    annotation.clone(),
                )?;
                return Ok(serde_json::to_value(SavedDocument { saved: true })?);
            }
            crate::buffer::session::PresentationRequest::PlanView {
                document,
                view,
                width,
            } => {
                return controller
                    .plan_review
                    .view(document, view.clone(), width.clone());
            }
            crate::buffer::session::PresentationRequest::PlanClose { document } => {
                controller.plan_review.close(document).await?;
                return Ok(serde_json::to_value(Empty {})?);
            }
            _ => {}
        }
        if let crate::buffer::session::PresentationRequest::ToolExport { document } = request {
            let path = controller
                .presentation
                .lock()
                .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
                .export_tool(&document, controller.trace.clone(), &session_id)?;
            return Ok(serde_json::to_value(ToolExport { path })?);
        }
        use crate::buffer::session::PresentationRequest;
        let indexed = if matches!(&request, PresentationRequest::Open { .. }) {
            Some(crate::storage::HistoryReader::current(
                &controller.data_root,
            )?)
        } else {
            None
        };
        let mut presentation = controller
            .presentation
            .lock()
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?;
        if matches!(
            &request,
            PresentationRequest::Open { .. } | PresentationRequest::Sync { .. }
        ) {
            // Read under the document lock so overlapping syncs cannot apply an older queue.
            let admitted = controller.exchange_owner.admitted_prompts()?;
            let input = controller.coordinator.submissions.snapshot()?;
            let route = controller.automatic_prompt_status_route()?;
            let steering = controller
                .parent_input
                .capture()
                .filter(crate::provider::SteeringTarget::is_open);
            let exchange = steering
                .as_ref()
                .and_then(|target| target.exchange())
                .cloned();
            presentation.replace_pending_input(admitted, &input, route, exchange)?;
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
            return Ok(serde_json::to_value(opened)?);
        }
        let synchronize = matches!(&request, PresentationRequest::Sync { .. });
        let mut result = presentation.dispatch(request)?;
        if synchronize {
            controller
                .publications
                .flush_document(&mut presentation, true)?;
            if result["syntax_pending"] == true {
                self.runtime.schedule_syntax(&controller, &mut presentation);
                result["syntax_pending"] = Value::Bool(false);
            }
        }
        Ok(result)
    }
}
