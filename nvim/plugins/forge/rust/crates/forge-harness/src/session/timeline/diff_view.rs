use super::*;
use forge_transcript::action::{DiffSource, TranscriptAction};

use forge_transcript::nodes::{NodeAction, NodeRequest};
use forge_buffer::identity::FoldId;
use forge_diff::engine::DiffEngine;
use forge_diff_view::{
    saved_diff::{
        SavedDiffView, SavedDiffTarget, SavedExpansionState, SavedPatchPresentation,
    },
    view::{
        DiffViewAction, DiffViewOptions, DiffViewRequest,
        expansion::OpenIntent,
        model::NodeRef,
    },
};
use forge_syntax::{
    syntax::SourceAnalysis,
    workers::{AnalysisPool, WorkBudget, WorkPriority},
};
use std::{
    path::PathBuf,
    sync::{Arc, Mutex},
};

use forge_transcript::Transcript;
use forge_transcript::diff_view::{
    self, DiffGapRequest, RenderedDiff, diff_nesting, in_edit_group, node_root, release_indexed_root,
};
use forge_transcript::render::workspace::{PLAN_EDITS_SUFFIX, authoring_edit_label};

/// Reply to a diff-specific document input or node request.
#[derive(serde::Serialize)]
#[serde(untagged)]
pub enum DiffUpdate {
    Empty {},
    Changed {
        diff_view: forge_diff_view::view::DiffViewOptions,
    },
}

struct DiffWork {
    id: TargetId,
    width: WidthProfile,
    nesting: usize,
    source: DiffSource,
    model: Option<Arc<SavedDiffView>>,
    previous_model: Option<Arc<SavedDiffView>>,
    folded: Option<SavedExpansionState>,
    target: Option<SavedDiffTarget>,
    edit_session: Option<String>,
}

enum Transition {
    Control(DiffViewRequest),
    Gap(Box<DiffGapRequest>),
    Node(Box<NodeRequest>, TargetId, Option<String>),
    Refresh,
}

impl Transition {
    fn options_if_current(&self, open: &Transcript) -> Result<Option<DiffViewOptions>> {
        match self {
            Self::Control(request) => {
                Ok((open.diff.view.requested() == *request).then_some(request.options))
            }
            Self::Node(request, _, _) => {
                let requested = open.diff.expansion.current(
                    &FoldId(request.node.clone()),
                    intent(request),
                ) && open.sections.admit(
                    &request.view,
                    request.sequence,
                    &request.node,
                    request.generation,
                )?;
                Ok(requested.then(|| open.diff.view.committed()))
            }
            Self::Gap(gap) => {
                gap.validate(open)?;
                Ok(Some(open.diff.view.committed()))
            }
            Self::Refresh => Ok(Some(open.diff.view.committed())),
        }
    }

    fn superseded(&self, open: &Transcript) -> DiffUpdate {
        match self {
            Self::Control(_) => DiffUpdate::Changed { diff_view: open.diff.view.committed() },
            _ => DiffUpdate::Empty {},
        }
    }

    fn finish(&self, open: &mut Transcript) -> Result<DiffUpdate> {
        let extending = matches!(
            self, Self::Node(request, _, _) if matches!(request.action, NodeAction::LoadMore)
        );
        if !extending {
            open.update_sections()?;
        }
        match self {
            Self::Control(request) => {
                ensure!(
                    open.diff.view.commit(*request),
                    "timeline diff control was superseded"
                );
            }
            Self::Node(request, root, path) => {
                diff_view::expand_node(open, request, root, path.as_deref())?;
            }
            Self::Gap(_) | Self::Refresh => {}
        }
        Ok(DiffUpdate::Changed { diff_view: open.diff.view.committed() })
    }
}

/// Render comparisons outside the timeline lock and publish only current work.
/// Non-diff node requests remain owned by the ordinary timeline expansion lifecycle.
pub(crate) async fn update(
    timeline: Arc<Mutex<SessionTimeline>>,
    request: &ViewRequest,
    data_root: PathBuf,
    diff: Arc<DiffEngine>,
    syntax: Arc<SourceAnalysis>,
    repositories: Arc<forge_git::store::RepositoryStore>,
) -> Result<Option<DiffUpdate>> {
    let (document, transition, operation) = {
        let mut timeline = SessionTimeline::lock(&timeline)?;
        let operation = Arc::clone(&timeline.document_lifetime);
        match request {
            ViewRequest::DiffInput { input } if input.action.starts_with("source_gap:") => {
                let open = timeline.validate_input(input)?;
                let block = open
                    .sections
                    .document
                    .document
                    .block(&input.block)
                    .context("timeline gap is no longer visible")?;
                let expansion = forge_diff_view::view::action::gap_request(input, block)?;
                if expansion.id.starts_with("excerpt:") {
                    let gap = block
                        .metadata
                        .gaps
                        .iter()
                        .find(|gap| gap.row == input.position.row && gap.id == expansion.id)
                        .context("published excerpt gap disappeared")?
                        .clone();
                    open.expand_excerpt(&input.block, &gap, &expansion)?;
                    return Ok(Some(DiffUpdate::Empty {}));
                }
                let root =
                    node_root(open, &input.block.0).context("timeline gap owner disappeared")?;
                let gap = DiffGapRequest {
                    generation: open
                        .sections
                        .nodes
                        .generation(&root.0)
                        .context("timeline diff retired")?,
                    root,
                    block: input.block.clone(),
                    row: input.position.row,
                    expansion,
                };
                gap.validate(open)?;
                (
                    input.document.clone(),
                    Transition::Gap(Box::new(gap)),
                    operation,
                )
            }
            ViewRequest::DiffInput { input } => {
                let open = timeline.validate_input(input)?;
                let action = match input.action.as_str() {
                    "toggle_visibility" => DiffViewAction::ToggleVisibility,
                    "toggle_presentation" => DiffViewAction::TogglePresentation,
                    "toggle_context" => DiffViewAction::ToggleContext,
                    _ => crate::error::bail!("unsupported timeline diff control"),
                };
                let request = open.diff.view.request(action).map_err(|failure| {
                    crate::error::HarnessError::Rejected(format!(
                        "timeline diff control failed: {failure:?}"
                    ))
                })?;
                (
                    input.document.clone(),
                    Transition::Control(request),
                    operation,
                )
            }
            ViewRequest::Node { request } => {
                timeline.flush_document()?;
                let open = Transcript::document_mut(&mut timeline.open, &request.document)?;
                let Some(root) = node_root(open, &request.node) else {
                    return Ok(None);
                };
                if !open.sections.admit(
                    &request.view,
                    request.sequence,
                    &request.node,
                    request.generation,
                )? {
                    return Ok(Some(DiffUpdate::Empty {}));
                }
                request.width.validate()?;
                if request.node == root.0
                    && matches!(request.action, NodeAction::SetExpansion { expanded: false })
                    && open
                        .sections
                        .entry_for_node(&root.0)
                        .is_some_and(|entry_id| {
                            open.history
                                .as_ref()
                                .is_some_and(|history| history.contains(entry_id))
                        })
                {
                    open.diff.expansion.retire(&NodeRef {
                        id: FoldId(request.node.clone()),
                        generation: request.generation,
                    });
                    release_indexed_root(open, request, &root)?;
                    return Ok(Some(DiffUpdate::Changed {
                        diff_view: open.diff.view.committed(),
                    }));
                }
                let node = open
                    .sections
                    .nodes
                    .state(&request.node)
                    .context("diff node retired")?;
                open.diff.expansion.admit(node, intent(request));
                if !open.diff.expansion.current(&node.id, intent(request)) {
                    return Ok(Some(DiffUpdate::Empty {}));
                }
                (
                    request.document.clone(),
                    Transition::Node(
                        Box::new(request.clone()),
                        root,
                        open.action
                            .get(&TargetId(request.node.clone()))
                            .and_then(|action| match action {
                                TranscriptAction::File { path, .. } => Some(path.clone()),
                                _ => None,
                            }),
                    ),
                    operation,
                )
            }
            ViewRequest::Sync { document, .. }
            | ViewRequest::SuggestionRefresh { document, .. }
            | ViewRequest::Snapshot { document }
            | ViewRequest::Highlight { document }
            | ViewRequest::Open { document, .. }
            | ViewRequest::OpenView { document, .. }
            | ViewRequest::Resize { document, .. } => {
                let Some(open) = timeline
                    .open
                    .as_ref()
                    .filter(|open| open.id() == document)
                else {
                    return Ok(None);
                };
                if !open.diff.needs_refresh(&open.action) {
                    return Ok(None);
                }
                (
                    document.clone(),
                    Transition::Refresh,
                    operation,
                )
            }
            _ => return Ok(None),
        }
    };
    let refreshing = matches!(&transition, Transition::Refresh);
    let (sender, receiver) = tokio::sync::oneshot::channel();
    tokio::spawn(async move {
        let _operation = operation.lock().await;
        let result = async {
            let (options, source) = {
                let mut timeline = timeline.lock().map_err(|_| {
                    crate::error::HarnessError::Poisoned("session timeline lock poisoned")
                })?;
                ensure_document(&timeline, &operation)?;
                let session_id = timeline.records.session_id.clone();
                let open = Transcript::document_mut(&mut timeline.open, &document)?;
                let Some(options) = transition.options_if_current(open)? else {
                    return Ok(transition.superseded(open));
                };
                let source =
                    open.action
                        .iter()
                        .filter_map(|(id, action)| {
                            let source = action.diff_source()?;
                            let previous = open.diff.retained(id);
                            let retained = previous.filter(|retained| retained.source() == source);
                            let selected = match &transition {
                                Transition::Control(_) => {
                                    retained.is_some()
                                        || open.sections.expansion(&id.0) == Some(true)
                                }
                                Transition::Gap(gap) => &gap.root == id,
                                Transition::Node(_, root, _) => root == id,
                                Transition::Refresh => previous.is_some() && retained.is_none(),
                            };
                            selected.then(|| DiffWork {
                                id: id.clone(),
                                width: open.width().clone(),
                                nesting: diff_nesting(open, id),
                                source: source.clone(),
                                model: retained.map(|retained| Arc::clone(retained.model())),
                                folded: open.diff.folded(id).cloned(),
                                previous_model: previous
                                    .filter(|_| retained.is_none())
                                    .map(|previous| Arc::clone(previous.model())),
                                target: match (&transition, retained) {
                                    (Transition::Gap(gap), Some(retained)) => {
                                        retained.target(&TargetId(gap.block.0.clone())).cloned()
                                    }
                                    (Transition::Node(request, _, _), Some(retained)) => retained
                                        .target(&TargetId(request.node.clone()))
                                        .cloned(),
                                    _ => None,
                                },
                                edit_session: (id.0.ends_with(PLAN_EDITS_SUFFIX)
                                    || in_edit_group(open, id))
                                    .then(|| session_id.clone()),
                            })
                        })
                        .collect::<Vec<_>>();
                (options, source)
            };
            let mut prepared = Vec::new();
            for work in source {
                prepared.push(
                    render_diff(
                        work,
                        &transition,
                        options,
                        &data_root,
                        &diff,
                        &syntax,
                        &repositories.reads,
                    )
                    .await?,
                );
            }
            loop {
                let refit = {
                    let mut timeline = timeline.lock().map_err(|_| {
                        crate::error::HarnessError::Poisoned("session timeline lock poisoned")
                    })?;
                    ensure_document(&timeline, &operation)?;
                    let open = Transcript::document_mut(&mut timeline.open, &document)?;
                    if transition.options_if_current(open)?.is_none() {
                        return Ok(transition.superseded(open));
                    }
                    let Some(refit) = diff_view::install(open, prepared)? else {
                        return transition.finish(open);
                    };
                    refit
                };
                prepared = worker(syntax.pool(), 0, move || Ok(refit.render()?)).await?;
            }
        }
        .await;
        if let Ok(mut timeline) = timeline.lock()
            && Arc::ptr_eq(&operation, &timeline.document_lifetime)
            && let Some(open) = timeline
                .open
                .as_mut()
                .filter(|open| open.id() == &document)
        {
            match transition {
                Transition::Control(request) if result.is_err() => {
                    open.diff.view.fail(request);
                }
                Transition::Node(request, _, _) => {
                    open.diff.expansion.settle(
                        &NodeRef {
                            id: FoldId(request.node.clone()),
                            generation: request.generation,
                        },
                        intent(&request).sequence,
                    );
                }
                _ => {}
            }
        }
        let _ = sender.send(result);
    });
    let result = receiver
        .await
        .context("timeline diff worker ended")??;
    Ok((!refreshing).then_some(result))
}

async fn render_diff(
    work: DiffWork,
    transition: &Transition,
    options: DiffViewOptions,
    data_root: &std::path::Path,
    diff: &Arc<DiffEngine>,
    syntax: &Arc<SourceAnalysis>,
    reads: &forge_git::read_pool::BlockingReadPool,
) -> Result<RenderedDiff> {
    let DiffWork {
        id,
        width,
        nesting,
        source,
        model,
        previous_model,
        folded,
        target,
        edit_session,
    } = work;
    let restoring = previous_model.is_some();
    // Read and analyze the selected source without holding the timeline lock.
    let model = match model {
        Some(model) => model,
        None => {
            let prepare_model = move |saved| {
                let mut model = SavedDiffView::new_with_file_labels(
                    saved,
                    SavedPatchPresentation::Hunks,
                    |path| {
                        edit_session
                            .as_deref()
                            .and_then(|session_id| authoring_edit_label(path, session_id))
                    },
                )
                .map_err(crate::error::HarnessError::from)?;
                model.collapse_files();
                if let Some(previous) = previous_model {
                    model.inherit_expansion(&previous);
                } else if let Some(state) = folded {
                    model.restore_expansion(state);
                }
                Ok(Arc::new(model))
            };
            let saved = super::saved_diff::load(source.clone(), data_root, reads, diff).await?;
            worker(syntax.pool(), saved.text.len(), move || {
                prepare_model(saved)
            })
            .await?
        }
    };
    let gap = match transition {
        Transition::Gap(gap) => Some((
            target
                .as_ref()
                .context("timeline gap file disappeared")?
                .file
                .clone(),
            gap.expansion.clone(),
        )),
        _ => None,
    };
    let (target, expanded) = match transition {
        Transition::Node(request, _, path) => {
            let target = target.or_else(|| {
                path.as_deref()
                    .and_then(|path| model.key_for_path(path))
                    .map(|key| SavedDiffTarget {
                        file: key.to_owned(),
                        declaration: None,
                    })
            });
            (
                target,
                !matches!(request.action, NodeAction::SetExpansion { expanded: false }),
            )
        }
        Transition::Control(_) | Transition::Gap(_) | Transition::Refresh => (None, false),
    };
    let restore_files = if restoring {
        model
            .expanded_files()
            .map(str::to_owned)
            .collect::<HashSet<_>>()
    } else {
        HashSet::new()
    };
    let requested = target
        .as_ref()
        .filter(|target| expanded && !restore_files.contains(&target.file))
        .map(|target| &target.file);
    let mut analysis = Vec::new();
    for key in restore_files.iter().chain(requested) {
        if let Some(prepared) = model
            .analyze_file(key, diff, syntax, WorkPriority::Visible)
            .await?
        {
            analysis.push(prepared);
        }
    }

    // Apply the request to an independent model before publishing its rendered rows.
    let mut model = worker(syntax.pool(), 0, move || {
        let mut model = Arc::unwrap_or_clone(model);
        for analysis in analysis {
            model.install(analysis)?;
        }
        let limits = forge_diff_view::view::page_limits();
        if model.options() != options {
            model = model.into_reconfigured(options, limits)?;
        }
        for key in restore_files {
            model.demand(&key, limits)?;
        }
        if let Some(target) = target {
            model.section(&target, expanded, limits)?;
        }
        if let Some((file, request)) = gap {
            model.expand_gap(&file, &request)?;
        }
        Ok(model)
    })
    .await?;
    model.highlight_demanded_hunks(syntax).await;
    worker(syntax.pool(), 0, move || {
        Ok(RenderedDiff::render(id, source, model, width, nesting)?)
    })
    .await
}

fn intent(request: &NodeRequest) -> OpenIntent {
    OpenIntent {
        generation: request.generation,
        sequence: forge_buffer::identity::InputSequence(request.sequence),
        open: !matches!(request.action, NodeAction::SetExpansion { expanded: false }),
    }
}

fn ensure_document(
    timeline: &SessionTimeline,
    lifetime: &Arc<tokio::sync::Mutex<()>>,
) -> Result<()> {
    ensure!(
        Arc::ptr_eq(lifetime, &timeline.document_lifetime),
        "timeline document replaced"
    );
    Ok(())
}


async fn worker<Value: Send + 'static>(
    pool: Arc<AnalysisPool>,
    bytes: usize,
    operation: impl FnOnce() -> Result<Value> + Send + 'static,
) -> Result<Value> {
    let permit = pool.reserve(WorkPriority::Visible, WorkBudget::new(bytes, None))?;
    let ticket = permit.ticket();
    let (sender, receiver) = tokio::sync::oneshot::channel();
    permit.submit(move |_| {
        let _ = sender.send(operation());
    });
    let result = receiver.await.context("timeline diff worker ended");
    ticket.completed().await;
    result?
}
