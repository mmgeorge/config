use super::*;
use crate::buffer::{
    nodes::{NodeAction, NodeRequest},
    projection::SavedCheckpoint,
};
use forge_buffer::{
    block::{BlockAnchor, BufferBlock, ContentLayout, TextPosition},
    identity::{BlockId, FoldId},
    node::{NodeDisplay, NodeKind, NodeState},
};
use forge_diff::{
    engine::DiffEngine,
    saved_projection::{SavedDiffProjection, SavedDiffTarget, SavedPatchPresentation},
    syntax::SourceAnalysis,
    view::{
        DiffCapabilities, DiffViewAction, DiffViewOptions, DiffViewRequest, DiffViewState,
        DiffVisibility,
        controller::{ExpansionState, OpenIntent},
        model::NodeRef,
    },
    workers::{AnalysisPool, WorkBudget, WorkPriority},
};
use std::{
    collections::BTreeMap,
    path::PathBuf,
    sync::{Arc, Mutex},
};

/// Content column of a block that carries no layout: the reserved marker column alone.
const UNNESTED_INDENT: usize = 2;

pub(super) struct TimelineDiffStore {
    pub view: DiffViewState,
    pub(super) root: BTreeMap<TargetId, RetainedDiff>,
    expansion: ExpansionState,
    operation: Arc<tokio::sync::Mutex<()>>,
}

fn intent(request: &NodeRequest) -> OpenIntent {
    OpenIntent {
        generation: request.generation,
        sequence: forge_buffer::identity::InputSequence(request.sequence),
        open: !matches!(request.action, NodeAction::SetExpansion { expanded: false }),
    }
}

enum CapturedDiff {
    Patch {
        text: Arc<String>,
        checkpoint: Option<SavedCheckpoint>,
    },
    Indexed(crate::storage::IndexedCheckpointDiff),
    ProviderChanges(crate::storage::IndexedFileChanges),
    PlanPatch(crate::storage::IndexedPlanPatch),
}

pub(super) struct RetainedDiff {
    source: Arc<CapturedDiff>,
    model: Arc<SavedDiffProjection>,
    target: BTreeMap<TargetId, SavedDiffTarget>,
}

struct DiffWork {
    id: TargetId,
    source: Arc<CapturedDiff>,
    model: Option<Arc<SavedDiffProjection>>,
    previous_model: Option<Arc<SavedDiffProjection>>,
    target: Option<SavedDiffTarget>,
    edit_session: Option<String>,
}

struct PreparedDiff {
    id: TargetId,
    retained: RetainedDiff,
    block: Vec<BufferBlock>,
}

enum Transition {
    Control(DiffViewRequest),
    Node(Box<NodeRequest>, TargetId, Option<String>),
    Refresh,
}

impl Default for TimelineDiffStore {
    fn default() -> Self {
        Self {
            view: DiffViewState::new(DiffCapabilities::Source, DiffVisibility::All),
            root: BTreeMap::new(),
            expansion: ExpansionState::default(),
            operation: Arc::default(),
        }
    }
}

impl CapturedDiff {
    fn matches(&self, action: &TranscriptAction) -> bool {
        match (self, action) {
            (
                Self::Patch { text, checkpoint },
                TranscriptAction::Diff {
                    text: current,
                    checkpoint: saved,
                    ..
                },
            ) => text.as_ref() == current && checkpoint == saved,
            (Self::Indexed(source), TranscriptAction::CheckpointDiff { source: current }) => {
                source == current
            }
            (
                Self::ProviderChanges(source),
                TranscriptAction::ProviderChanges { source: current },
            ) => source == current,
            (Self::PlanPatch(source), TranscriptAction::IndexedPlanPatch { source: current }) => {
                source == current
            }
            _ => false,
        }
    }

    fn from_action(action: &TranscriptAction) -> Option<Self> {
        match action {
            TranscriptAction::Diff {
                text, checkpoint, ..
            } => Some(Self::Patch {
                text: Arc::new(text.clone()),
                checkpoint: checkpoint.clone(),
            }),
            TranscriptAction::CheckpointDiff { source } => Some(Self::Indexed(source.clone())),
            TranscriptAction::ProviderChanges { source } => {
                Some(Self::ProviderChanges(source.clone()))
            }
            TranscriptAction::IndexedPlanPatch { source } => Some(Self::PlanPatch(source.clone())),
            _ => None,
        }
    }

    fn action(&self) -> TranscriptAction {
        match self {
            Self::Patch { text, checkpoint } => TranscriptAction::Diff {
                text: text.as_ref().clone(),
                checkpoint: checkpoint.clone(),
                syntax: false,
            },
            Self::Indexed(source) => TranscriptAction::CheckpointDiff {
                source: source.clone(),
            },
            Self::ProviderChanges(source) => TranscriptAction::ProviderChanges {
                source: source.clone(),
            },
            Self::PlanPatch(source) => TranscriptAction::IndexedPlanPatch {
                source: source.clone(),
            },
        }
    }
}

impl TimelineDiffStore {
    /// Restore already rendered branches into a newly projected timeline entry.
    pub(super) fn overlay(
        &self,
        transcript: &super::super::document::TranscriptDocument,
        entry: &mut ProjectedEntry,
    ) -> Result<()> {
        for id in entry.action.keys() {
            let Some(retained) = self.root.get(id) else {
                continue;
            };
            let Some(nesting) = entry
                .entry
                .block
                .iter()
                .find(|block| {
                    block.id.0 == id.0 && block.metadata.fold.iter().any(|fold| fold.id.0 == id.0)
                })
                .map(diff_indent)
            else {
                continue;
            };
            let block = match retained_branch(transcript, id, nesting)? {
                Some(block) => block,
                None => {
                    let frame = retained.model.render(&format!("{}:shared", id.0))?;
                    let mut block = frame.block;
                    native_nodes(&mut block, id, &frame.target);
                    nest_branch(id, block, nesting)?
                }
            };
            replace_tree(&mut entry.entry.block, id, block)?;
        }
        Ok(())
    }

    pub(super) fn action(&self, target: &TargetId) -> Option<TranscriptAction> {
        let retained = self
            .root
            .iter()
            .find(|(id, retained)| *id == target || retained.target.contains_key(target))?
            .1;
        Some(retained.source.action())
    }
}

/// Prepare captured timeline sources outside the presentation lock and publish only current work.
/// Non-diff node requests remain owned by the ordinary timeline expansion lifecycle.
pub(crate) async fn update(
    presentation: Arc<Mutex<SessionPresentation>>,
    request: &PresentationRequest,
    data_root: PathBuf,
    diff: Arc<DiffEngine>,
    syntax: Arc<SourceAnalysis>,
    repositories: Arc<forge_git::store::RepositoryStore>,
) -> Result<Option<serde_json::Value>> {
    let (document, transition, operation) = {
        let mut presentation = presentation
            .lock()
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?;
        match request {
            PresentationRequest::DiffInput { input } => {
                let open = presentation.validate_input(input)?;
                let action = match input.action.as_str() {
                    "toggle_visibility" => DiffViewAction::ToggleVisibility,
                    "toggle_presentation" => DiffViewAction::TogglePresentation,
                    _ => anyhow::bail!("unsupported timeline diff control"),
                };
                let request = open.diff.view.request(action).map_err(|failure| {
                    anyhow::anyhow!("timeline diff control failed: {failure:?}")
                })?;
                (
                    input.document.clone(),
                    Transition::Control(request),
                    open.diff.operation.clone(),
                )
            }
            PresentationRequest::Node { request } => {
                presentation.flush_document()?;
                let open =
                    OpenPresentation::document_mut(&mut presentation.open, &request.document)?;
                let Some(root) = node_root(open, &request.node) else {
                    return Ok(None);
                };
                if !open.sections.admit(
                    &request.view,
                    request.sequence,
                    &request.node,
                    request.generation,
                )? {
                    return Ok(Some(serde_json::json!({})));
                }
                request.width.validate()?;
                if request.node == root.0
                    && matches!(request.action, NodeAction::SetExpansion { expanded: false })
                    && open.sections.entry_owner(&root.0).is_some_and(|owner| {
                        open.history
                            .as_ref()
                            .is_some_and(|history| history.entries.contains(owner))
                    })
                {
                    open.diff.expansion.retire(&NodeRef { id: FoldId(request.node.clone()), generation: request.generation });
                    release_indexed_root(open, request, &root)?;
                    return Ok(Some(
                        serde_json::json!({"diff_view":open.diff.view.committed()}),
                    ));
                }
                let node = open.sections.nodes.state(&request.node).context("diff node retired")?;
                open.diff.expansion.request(node, intent(request));
                if !open.diff.expansion.current(&node.id, intent(request)) {
                    return Ok(Some(serde_json::json!({})));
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
                    open.diff.operation.clone(),
                )
            }
            PresentationRequest::Sync { document, .. }
            | PresentationRequest::Snapshot { document }
            | PresentationRequest::Highlight { document }
            | PresentationRequest::Open { document, .. }
            | PresentationRequest::OpenView { document, .. }
            | PresentationRequest::Resize { document, .. } => {
                let Some(open) = presentation
                    .open
                    .as_ref()
                    .filter(|open| &open.transcript_id == document)
                else {
                    return Ok(None);
                };
                if !open.diff.root.iter().any(|(id, retained)| {
                    open.action
                        .get(id)
                        .is_some_and(|action| !retained.source.matches(action))
                }) {
                    return Ok(None);
                }
                (
                    document.clone(),
                    Transition::Refresh,
                    open.diff.operation.clone(),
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
                let mut presentation = presentation
                    .lock()
                    .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?;
                let session_id = presentation.session_id.clone();
                let open = OpenPresentation::document_mut(&mut presentation.open, &document)?;
                let options = match &transition {
                    Transition::Control(request) => {
                        if open.diff.view.requested() != *request {
                            return Ok(serde_json::json!({"diff_view":open.diff.view.committed()}));
                        }
                        request.options
                    }
                    Transition::Node(request, _, _) => {
                        if !open.diff.expansion.current(&FoldId(request.node.clone()), intent(request)) {
                            return Ok(serde_json::json!({}));
                        }
                        ensure!(
                            open.sections.nodes.generation(&request.node)
                                == Some(request.generation),
                            "timeline diff node was retired"
                        );
                        open.diff.view.committed()
                    }
                    Transition::Refresh => open.diff.view.committed(),
                };
                let source = open
                    .action
                    .iter()
                    .filter_map(|(id, action)| {
                        if !is_diff(action) {
                            return None;
                        }
                        let previous = open.diff.root.get(id);
                        let retained = previous.filter(|retained| retained.source.matches(action));
                        let selected = match &transition {
                            Transition::Control(_) => {
                                retained.is_some() || open.sections.expansion(&id.0) == Some(true)
                            }
                            Transition::Node(_, root, _) => root == id,
                            Transition::Refresh => previous.is_some() && retained.is_none(),
                        };
                        selected.then(|| DiffWork {
                            id: id.clone(),
                            source: retained.map_or_else(
                                || {
                                    Arc::new(
                                        CapturedDiff::from_action(action)
                                            .expect("selected diff action"),
                                    )
                                },
                                |retained| Arc::clone(&retained.source),
                            ),
                            model: retained.map(|retained| Arc::clone(&retained.model)),
                            previous_model: previous
                                .filter(|_| retained.is_none())
                                .map(|previous| Arc::clone(&previous.model)),
                            target: match (&transition, retained) {
                                (Transition::Node(request, _, _), Some(retained)) => retained
                                    .target
                                    .get(&TargetId(request.node.clone()))
                                    .cloned(),
                                _ => None,
                            },
                            edit_session: in_edit_group(open, id).then(|| session_id.clone()),
                        })
                    })
                    .collect::<Vec<_>>();
                (options, source)
            };
            let mut prepared = Vec::new();
            for work in source {
                prepared.push(
                    prepare_diff(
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
            let mut presentation = presentation
                .lock()
                .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?;
            let open = OpenPresentation::document_mut(&mut presentation.open, &document)?;
            if let Transition::Control(request) = &transition
                && open.diff.view.requested() != *request
            {
                return Ok(serde_json::json!({"diff_view":open.diff.view.committed()}));
            }
            if let Transition::Node(request, _, _) = &transition
                && (!open.diff.expansion.current(&FoldId(request.node.clone()), intent(request))
                    || !open.sections.admit(
                    &request.view,
                    request.sequence,
                    &request.node,
                    request.generation,
                )?)
            {
                return Ok(serde_json::json!({}));
            }
            for PreparedDiff {
                id,
                retained,
                block: _,
            } in &prepared
            {
                ensure!(
                    open.action
                        .get(id)
                        .is_some_and(|action| retained.source.matches(action)),
                    "timeline captured comparison changed during preparation"
                );
            }
            let mut edits = Vec::new();
            let mut retained_roots = Vec::new();
            for PreparedDiff {
                id,
                retained,
                block,
            } in prepared
            {
                let heading = BlockId(id.0.clone());
                if let Some(heading_block) = open.transcript.document.block(&heading)
                    && let Some(fold) = heading_block
                        .metadata
                        .fold
                        .iter()
                        .find(|fold| fold.id.0 == id.0)
                {
                    edits.push(super::super::document::DiffSubtreeEdit {
                        block: nest_branch(&id, block, diff_indent(heading_block))?,
                        heading,
                        previous_end: fold.end.block.clone(),
                    });
                }
                retained_roots.push((id, retained));
            }
            let changed = open.transcript.replace_diff_subtrees(edits)?;
            if let Err(failure) = open
                .sections
                .replace_diff_branches(&mut open.transcript, changed)
            {
                let diagnostic = format!("loaded section projection: {failure:#}");
                open.failure = Some(diagnostic.clone());
                return Err(super::super::TranscriptProjectionFailure::new(diagnostic).into());
            }
            open.diff.root.extend(retained_roots);
            let extending = matches!(
                &transition,
                Transition::Node(request, _, _) if matches!(request.action, NodeAction::LoadMore)
            );
            if !extending {
                retain_patches(open, Vec::new())?;
            }
            match &transition {
                Transition::Control(request) => {
                    ensure!(
                        open.diff.view.commit(*request),
                        "timeline diff control was superseded"
                    );
                }
                Transition::Node(request, root, path) => {
                    let translated = if open
                        .transcript
                        .document
                        .block(&BlockId(request.node.clone()))
                        .is_some()
                    {
                        None
                    } else if let Some(path) = path {
                        let retained = open
                            .diff
                            .root
                            .get(root)
                            .context("timeline diff disappeared")?;
                        let key = retained
                            .model
                            .key_for_path(path)
                            .context("captured file identity is ambiguous")?;
                        retained
                            .target
                            .iter()
                            .find(|(target, value)| {
                                value.file == key
                                    && open
                                        .transcript
                                        .document
                                        .block(&BlockId(target.0.clone()))
                                        .is_some_and(|block| {
                                            block
                                                .metadata
                                                .node
                                                .as_ref()
                                                .is_some_and(|node| node.kind == NodeKind::File)
                                        })
                            })
                            .map(|(target, _)| target.0.clone())
                    } else {
                        None
                    };
                    let node = translated.as_deref().unwrap_or(&request.node);
                    let (expanded, more) = match request.action {
                        NodeAction::SetExpansion { expanded } => (expanded, false),
                        NodeAction::LoadMore => (true, true),
                        NodeAction::RetryLoading => (true, false),
                    };
                    open.sections.set(
                        &mut open.transcript,
                        crate::buffer::sections::SectionRequest {
                            view: request.view.clone(),
                            sequence: request.sequence,
                            id: node,
                            expanded,
                            more,
                            page: Some((request.rows, request.width.clone())),
                        },
                    )?;
                    retain_patches(open, Vec::new())?;
                }
                Transition::Refresh => {}
            }
            Ok(serde_json::json!({"diff_view":open.diff.view.committed()}))
        }
        .await;
        if let Ok(mut presentation) = presentation.lock()
            && let Some(open) = presentation
                .open
                .as_mut()
                .filter(|open| open.transcript_id == document)
        {
            match transition {
                Transition::Control(request) if result.is_err() => { open.diff.view.fail(request); }
                Transition::Node(request, _, _) => {
                    open.diff.expansion.settle(&NodeRef { id: FoldId(request.node.clone()), generation: request.generation }, intent(&request).sequence);
                }
                _ => {}
            }
        }
        let _ = sender.send(result);
    });
    let result = receiver
        .await
        .context("timeline diff preparation task ended")??;
    Ok((!refreshing).then_some(result))
}

async fn prepare_diff(
    work: DiffWork,
    transition: &Transition,
    options: DiffViewOptions,
    data_root: &std::path::Path,
    diff: &Arc<DiffEngine>,
    syntax: &Arc<SourceAnalysis>,
    reads: &forge_git::read_pool::BlockingReadPool,
) -> Result<PreparedDiff> {
    let DiffWork {
        id,
        source,
        model,
        previous_model,
        target,
        edit_session,
    } = work;
    let restoring = previous_model.is_some();
    // Read and analyze the selected source without holding the presentation lock.
    let model = match model {
        Some(model) => model,
        None => {
            let prepare_model = move |saved| {
                let mut model = SavedDiffProjection::new_with_file_labels(
                    saved,
                    SavedPatchPresentation::Hunks,
                    |path| {
                        edit_session.as_deref().and_then(|session_id| {
                            crate::plan::authoring_edit_label(path, session_id)
                        })
                    },
                )
                .map_err(anyhow::Error::msg)?;
                model.collapse_files();
                if let Some(previous) = previous_model {
                    model.inherit_expansion(&previous);
                }
                Ok(Arc::new(model))
            };
            match source.as_ref() {
                CapturedDiff::Patch { text, checkpoint } => {
                    let text = Arc::clone(text);
                    let checkpoint = checkpoint.clone();
                    let data_root = data_root.to_owned();
                    worker(diff.analysis_pool(), text.len(), move || {
                        let saved = crate::buffer::saved_diff::capture(
                            &data_root,
                            checkpoint.as_ref(),
                            text,
                        );
                        prepare_model(saved)
                    })
                    .await?
                }
                CapturedDiff::Indexed(checkpoint) => {
                    let saved = crate::buffer::saved_diff::capture_indexed(
                        data_root,
                        checkpoint.clone(),
                        reads,
                        diff,
                    )
                    .await?;
                    worker(diff.analysis_pool(), saved.text.len(), move || {
                        prepare_model(saved)
                    })
                    .await?
                }
                CapturedDiff::ProviderChanges(source) => {
                    let saved = crate::buffer::saved_diff::capture_reported(
                        data_root,
                        source.clone(),
                        reads,
                    )
                    .await?;
                    worker(diff.analysis_pool(), saved.text.len(), move || {
                        prepare_model(saved)
                    })
                    .await?
                }
                CapturedDiff::PlanPatch(source) => {
                    let saved = crate::buffer::saved_diff::capture_plan_patch(
                        data_root,
                        source.clone(),
                        reads,
                    )
                    .await?;
                    worker(diff.analysis_pool(), saved.text.len(), move || {
                        prepare_model(saved)
                    })
                    .await?
                }
            }
        }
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
        Transition::Control(_) | Transition::Refresh => (None, false),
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
            .await
            .map_err(|failure| anyhow::anyhow!("timeline source analysis failed: {failure:?}"))?
        {
            analysis.push(prepared);
        }
    }

    // Apply the request to an independent model before publishing its rendered rows.
    let mut model = worker(diff.analysis_pool(), 0, move || {
        let mut model = Arc::unwrap_or_clone(model);
        for analysis in analysis {
            model.install(&analysis.key, analysis.projection, analysis.diagnostic)?;
        }
        let limits = forge_diff::view::page_limits();
        if model.options() != options {
            model = model.into_reconfigured(options, limits)?;
        }
        for key in restore_files {
            model.demand(&key, limits)?;
        }
        if let Some(target) = target {
            model.section(&target, expanded, limits)?;
        }
        Ok(model)
    })
    .await?;
    model.highlight_demanded_hunks(syntax).await;
    worker(diff.analysis_pool(), 0, move || {
        let frame = model.render(&format!("{}:shared", id.0))?;
        let mut block = frame.block;
        native_nodes(&mut block, &id, &frame.target);
        Ok(PreparedDiff {
            id,
            retained: RetainedDiff {
                source,
                model: Arc::new(model),
                target: frame.target,
            },
            block,
        })
    })
    .await
}

fn in_edit_group(open: &OpenPresentation, target: &TargetId) -> bool {
    let document = &open.transcript.document;
    document
        .block(&BlockId(target.0.clone()))
        .and_then(|block| block.metadata.node.as_ref())
        .and_then(|node| node.parent.as_ref())
        .and_then(|parent| open.sections.nodes.anchor(&parent.0))
        .and_then(|anchor| document.block(anchor))
        .and_then(|block| block.metadata.node.as_ref())
        .is_some_and(|node| node.kind == NodeKind::Changes)
}

fn node_root(open: &OpenPresentation, node: &str) -> Option<TargetId> {
    if let Some((id, _)) = open
        .diff
        .root
        .iter()
        .find(|(_, retained)| retained.target.contains_key(&TargetId(node.into())))
    {
        return Some(id.clone());
    }
    let id = TargetId(node.into());
    if open.action.get(&id).is_some_and(is_diff) {
        return Some(id);
    }
    let position = open
        .transcript
        .document
        .block_index(&BlockId(node.into()))?;
    open.action
        .iter()
        .filter_map(|(id, action)| {
            if !is_diff(action) {
                return None;
            }
            let start = open
                .transcript
                .document
                .block_index(&BlockId(id.0.clone()))?;
            let heading = open.transcript.document.block(&BlockId(id.0.clone()))?;
            let end = heading
                .metadata
                .fold
                .iter()
                .find(|fold| fold.id.0 == id.0)
                .and_then(|fold| open.transcript.document.block_index(&fold.end.block))?;
            (start <= position && position <= end).then_some((start, id.clone()))
        })
        .max_by_key(|(start, _)| *start)
        .map(|(_, id)| id)
}

fn is_diff(action: &TranscriptAction) -> bool {
    matches!(
        action,
        TranscriptAction::Diff { .. }
            | TranscriptAction::CheckpointDiff { .. }
            | TranscriptAction::ProviderChanges { .. }
            | TranscriptAction::IndexedPlanPatch { .. }
    )
}

fn release_indexed_root(
    open: &mut OpenPresentation,
    request: &NodeRequest,
    root: &TargetId,
) -> Result<()> {
    ensure!(
        (1..=8192).contains(&request.rows),
        "section row budget exceeds layout limits"
    );
    if open.diff.root.contains_key(root) {
        let heading = BlockId(root.0.clone());
        let previous = open
            .transcript
            .document
            .block(&heading)
            .context("indexed diff heading is missing")?;
        let fold = previous
            .metadata
            .fold
            .iter()
            .find(|fold| fold.id.0 == root.0)
            .context("indexed diff heading has no fold")?;
        let changes = open.transcript.replace_diff_subtrees(vec![
            super::super::document::DiffSubtreeEdit {
                block: nest_branch(root, Vec::new(), diff_indent(previous))?,
                heading,
                previous_end: fold.end.block.clone(),
            },
        ])?;
        open.sections
            .replace_diff_branches(&mut open.transcript, changes)?;
        open.diff.root.remove(root);
    }
    open.sections.set(
        &mut open.transcript,
        crate::buffer::sections::SectionRequest {
            view: request.view.clone(),
            sequence: request.sequence,
            id: &request.node,
            expanded: false,
            more: false,
            page: Some((request.rows, request.width.clone())),
        },
    )?;
    retain_patches(open, Vec::new())
}

pub(super) fn captured_file_action(
    open: &OpenPresentation,
    block: &BlockId,
) -> Option<TranscriptAction> {
    let root = node_root(open, &block.0)?;
    open.action.get(&root).cloned()
}

fn native_nodes(
    block: &mut Vec<BufferBlock>,
    root: &TargetId,
    target: &BTreeMap<TargetId, SavedDiffTarget>,
) {
    // Native sections own continuation markers and compare the final materialized source row.
    block.retain(|block| !block.id.0.ends_with(":more"));
    let position = block
        .iter()
        .enumerate()
        .map(|(index, block)| (block.id.clone(), index))
        .collect::<HashMap<_, _>>();
    let mut parent = Vec::<(usize, FoldId)>::new();
    for (index, block) in block.iter_mut().enumerate() {
        while parent.last().is_some_and(|(end, _)| *end <= index) {
            parent.pop();
        }
        let section = block.metadata.section.first().cloned();
        let descriptor = section
            .as_ref()
            .map(|section| (section.id.clone(), section.open, section.more))
            .or_else(|| {
                block
                    .metadata
                    .fold
                    .first()
                    .map(|fold| (fold.id.clone(), !fold.closed, false))
            });
        if let Some((id, expanded, more)) = descriptor {
            let kind = match target.get(&TargetId(id.0.clone())) {
                Some(target) if target.declaration.is_some() => NodeKind::Group,
                Some(_) => NodeKind::File,
                None => NodeKind::Hunk,
            };
            let mut node = NodeState::new(
                id.clone(),
                kind,
                if expanded {
                    NodeDisplay::Full
                } else {
                    NodeDisplay::Heading
                },
            );
            node.parent = Some(
                parent
                    .last()
                    .map_or_else(|| FoldId(root.0.clone()), |(_, id)| id.clone()),
            );
            node.more = more;
            block.metadata.node = Some(node);
            if let Some(end) = block
                .metadata
                .fold
                .first()
                .and_then(|fold| position.get(&fold.end.block))
            {
                parent.push((*end, id));
            }
        }
        block.metadata.section.clear();
    }
}

fn retained_branch(
    transcript: &super::super::document::TranscriptDocument,
    id: &TargetId,
    nesting: usize,
) -> Result<Option<Vec<BufferBlock>>> {
    let heading = BlockId(id.0.clone());
    let Some(block) = transcript
        .document
        .block(&heading)
        .filter(|block| diff_indent(block) == nesting)
    else {
        return Ok(None);
    };
    let boundary = BlockId(format!("{}:shared:boundary", id.0));
    if !block
        .metadata
        .fold
        .iter()
        .any(|fold| fold.id.0 == id.0 && fold.end.block == boundary)
    {
        return Ok(None);
    }
    let start = transcript
        .document
        .block_index(&heading)
        .context("retained diff heading disappeared")?;
    let end = transcript
        .document
        .block_index(&boundary)
        .context("retained diff boundary disappeared")?;
    ensure!(end > start, "retained diff boundary precedes its heading");
    Ok(Some(
        transcript
            .document
            .blocks(transcript.document.revision(), start + 1..end + 1)?
            .cloned()
            .collect(),
    ))
}

fn diff_indent(heading: &BufferBlock) -> usize {
    heading
        .metadata
        .layout
        .as_ref()
        .map_or(UNNESTED_INDENT, |layout| layout.indent)
}

fn nest_branch(
    id: &TargetId,
    mut block: Vec<BufferBlock>,
    nesting: usize,
) -> Result<Vec<BufferBlock>> {
    // Inline diff rows inherit the transcript heading's node depth.
    for block in &mut block {
        block
            .metadata
            .layout
            .get_or_insert(ContentLayout {
                indent: UNNESTED_INDENT,
                marker: None,
                source_indent: 0,
            })
            .indent += nesting;
        super::super::layout::materialize_diff(block)?;
    }
    block.push(BufferBlock {
        id: BlockId(format!("{}:shared:boundary", id.0)),
        text: Default::default(),
        metadata: Default::default(),
    });
    Ok(block)
}

fn replace_tree(
    block: &mut Vec<BufferBlock>,
    id: &TargetId,
    replacement: Vec<BufferBlock>,
) -> Result<()> {
    let Some(start) = block.iter().position(|block| block.id.0 == id.0) else {
        return Ok(());
    };
    let Some(fold) = block[start]
        .metadata
        .fold
        .iter()
        .find(|fold| fold.id.0 == id.0)
    else {
        return Ok(());
    };
    let end = block
        .iter()
        .position(|block| block.id == fold.end.block)
        .context("timeline diff boundary disappeared")?;
    ensure!(end >= start, "timeline diff boundary precedes its heading");
    let removed = block[start + 1..=end]
        .iter()
        .map(|block| block.id.clone())
        .collect::<HashSet<_>>();
    let anchor = BlockAnchor {
        block: replacement
            .last()
            .context("timeline diff replacement has no boundary")?
            .id
            .clone(),
        position: TextPosition { row: 0, column: 0 },
    };
    let replacement_end = start + replacement.len();
    block.splice(start + 1..=end, replacement);
    for (index, block) in block.iter_mut().enumerate() {
        if index > start && index <= replacement_end {
            continue;
        }
        for fold in &mut block.metadata.fold {
            if (index == start && fold.id.0 == id.0) || removed.contains(&fold.end.block) {
                fold.end = anchor.clone();
            }
        }
    }
    Ok(())
}

async fn worker<Value: Send + 'static>(
    pool: Arc<AnalysisPool>,
    bytes: usize,
    operation: impl FnOnce() -> Result<Value> + Send + 'static,
) -> Result<Value> {
    let permit = pool
        .reserve(WorkPriority::Visible, WorkBudget::new(bytes, None))
        .map_err(|failure| anyhow::anyhow!("timeline projection admission failed: {failure:?}"))?;
    let ticket = permit.ticket();
    let (sender, receiver) = tokio::sync::oneshot::channel();
    permit.submit(move |_| {
        let _ = sender.send(operation());
    });
    let result = receiver.await.context("timeline projection worker ended");
    ticket.completed().await;
    result?
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_buffer::block::{
        BlockMetadata, Decoration, FoldRange, Gutter, GutterPlacement, TextChunk, TextRange,
    };
    use forge_buffer::text::BufferText;

    /// Build one block whose content column is `indent`, or unset when absent.
    fn laid_out_block(id: &str, row: &str, indent: Option<usize>) -> Result<BufferBlock> {
        Ok(BufferBlock {
            id: BlockId(id.into()),
            text: BufferText::from_rows([row])?,
            metadata: BlockMetadata {
                layout: indent.map(|indent| ContentLayout {
                    indent,
                    marker: None,
                    source_indent: 0,
                }),
                ..Default::default()
            },
        })
    }

    /// Saved diff rows carry no transcript nesting, so the splice places them one level under
    /// the heading they replace the body of, wherever that heading sits.
    #[test]
    fn replacement_rows_nest_under_their_heading() -> Result<()> {
        let mut heading = laid_out_block("changes", "▸ Changed 1 file +1 -0", Some(4))?;
        heading.metadata.fold.push(FoldRange {
            collapsed_suffix: None,
            heading_start: None,
            id: FoldId("changes".into()),
            start: TextPosition { row: 0, column: 0 },
            end: BlockAnchor {
                block: BlockId("changes:body".into()),
                position: TextPosition { row: 1, column: 0 },
            },
            closed: false,
            collapse_children: false,
            expand_children: false,
            heading_marker: false,
        });
        let mut block = vec![
            heading,
            laid_out_block("changes:body", "Created notes/wave.txt +1 -0", Some(6))?,
            laid_out_block("following", "● Next row", Some(2))?,
        ];
        let mut source = laid_out_block("changes:shared:file:0:source", "wave", Some(4))?;
        source.metadata.gutter.push(Gutter {
            placement: GutterPlacement::Inline,
            position: TextPosition { row: 0, column: 0 },
            chunk: vec![TextChunk {
                text: "  1 + ".into(),
                capture: "ForgeAddLineNr".into(),
            }],
            priority: 100,
        });
        source.metadata.visible_decoration.push(Decoration {
            range: TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition { row: 0, column: 4 },
            },
            capture: "ForgeInlineAddBg".into(),
            priority: 200,
        });
        let replacement = vec![
            laid_out_block(
                "changes:shared:file:0",
                "Created notes/wave.txt +1 -0",
                None,
            )?,
            source,
        ];
        let id = TargetId("changes".into());
        let replacement = nest_branch(&id, replacement, diff_indent(&block[0]))?;
        replace_tree(&mut block, &id, replacement)?;
        let indent = block
            .iter()
            .map(|block| {
                (
                    block.id.0.as_str(),
                    block.metadata.layout.as_ref().map(|layout| layout.indent),
                )
            })
            .collect::<Vec<_>>();
        assert_eq!(
            indent,
            [
                ("changes", Some(4)),
                ("changes:shared:file:0", Some(6)),
                ("changes:shared:file:0:source", Some(8)),
                ("changes:shared:boundary", None),
                ("following", Some(2)),
            ]
        );
        assert_eq!(
            block[1].text.row(0),
            Some("    Created notes/wave.txt +1 -0")
        );
        let source = &block[2];
        assert_eq!(source.text.row(0), Some("            wave"));
        assert_eq!(source.metadata.gutter[0].position.column, 6);
        assert_eq!(
            source.metadata.gutter[0].placement,
            GutterPlacement::Overlay
        );
        let emphasis = &source.metadata.visible_decoration[0].range;
        assert_eq!((emphasis.start.column, emphasis.end.column), (12, 16));
        Ok(())
    }

    #[test]
    fn grouped_diff_replacements_keep_siblings_and_rebase_the_enclosing_fold() -> Result<()> {
        use super::super::super::document::{DiffSubtreeEdit, TranscriptDocument, TranscriptEntry};

        fn folded(id: &str, end: &str) -> Result<BufferBlock> {
            let mut block = laid_out_block(id, id, Some(2))?;
            block.metadata.fold.push(FoldRange {
                collapsed_suffix: None,
                heading_start: None,
                id: FoldId(id.into()),
                start: TextPosition { row: 0, column: 0 },
                end: BlockAnchor {
                    block: BlockId(end.into()),
                    position: TextPosition { row: 1, column: 0 },
                },
                closed: false,
                collapse_children: false,
                expand_children: false,
                heading_marker: false,
            });
            Ok(block)
        }

        let mut sibling = laid_out_block("sibling", "untouched", Some(4))?;
        sibling.metadata.transcript_exchange = Some("sibling metadata stays allocated".into());
        let mut source = TranscriptDocument::initialize(
            DocumentId("diff-source".into()),
            "session".into(),
            1,
            vec![TranscriptEntry {
                id: "owner".into(),
                block: vec![
                    folded("outer", "right:old")?,
                    folded("left", "left:old")?,
                    laid_out_block("left:old", "old left", Some(4))?,
                    sibling,
                    folded("right", "right:old")?,
                    laid_out_block("right:old", "old right", Some(4))?,
                ],
            }],
        )?;
        let mut loaded = super::super::super::sections::SectionProjection::new(
            &mut source,
            DocumentId("diff-loaded".into()),
        )?;
        let sibling_id = BlockId("sibling".into());
        let sibling_at = |document: &TranscriptDocument| {
            document
                .document
                .block(&sibling_id)
                .unwrap()
                .metadata
                .transcript_exchange
                .as_ref()
                .unwrap()
                .as_ptr()
        };
        let source_sibling = sibling_at(&source);
        let loaded_sibling = sibling_at(&loaded.document);
        let revision = source.document.revision();
        let edit = |heading: &str| -> Result<DiffSubtreeEdit> {
            Ok(DiffSubtreeEdit {
                heading: BlockId(heading.to_owned()),
                previous_end: BlockId(format!("{heading}:old")),
                block: nest_branch(
                    &TargetId(heading.to_owned()),
                    vec![laid_out_block(
                        &format!("{heading}:new"),
                        "new row",
                        Some(2),
                    )?],
                    2,
                )?,
            })
        };

        let changed = source.replace_diff_subtrees(vec![edit("right")?, edit("left")?])?;
        assert_eq!(source.document.revision().0, revision.0 + 1);
        assert_eq!(changed.len(), 2);
        loaded.replace_diff_branches(&mut source, changed)?;
        loaded.refresh(&mut source)?;

        assert_eq!(sibling_at(&source), source_sibling);
        assert_eq!(sibling_at(&loaded.document), loaded_sibling);
        for document in [&source, &loaded.document] {
            let outer = document.document.block(&BlockId("outer".into())).unwrap();
            assert_eq!(outer.metadata.fold[0].end.block.0, "right:shared:boundary");
            assert_eq!(
                document.block_owner(&BlockId("left:new".into())),
                Some("owner")
            );
            assert!(
                document
                    .document
                    .block(&BlockId("right:old".into()))
                    .is_none()
            );
        }
        Ok(())
    }
}
