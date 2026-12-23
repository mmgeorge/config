use super::*;

#[derive(serde::Serialize)]
#[serde(untagged)]
pub enum DiffUpdate {
    Empty {},
    Changed {
        diff_view: forge_diff_view::view::DiffViewOptions,
    },
}

use crate::session::presentation::{
    nodes::{NodeAction, NodeRequest},
    projection::SavedCheckpoint,
};
use forge_buffer::{
    block::{BufferBlock, DiffGap, GapExpansion},
    identity::{BlockId, FoldId},
    node::NodeKind,
};
use forge_diff::{DiffVisibility, engine::DiffEngine};
use forge_diff_view::{
    saved_projection::{
        SavedDiffProjection, SavedDiffTarget, SavedExpansionState, SavedPatchPresentation,
    },
    view::{
        DiffCapabilities, DiffViewAction, DiffViewOptions, DiffViewRequest, DiffViewState,
        controller::{ExpansionState, OpenIntent},
        model::NodeRef,
    },
};
use forge_syntax::{
    syntax::SourceAnalysis,
    workers::{AnalysisPool, WorkBudget, WorkPriority},
};
use std::{
    collections::BTreeMap,
    path::PathBuf,
    sync::{Arc, Mutex},
};

use forge_timeline::diff_view::{
    diff_indent, native_nodes, nest_branch, replace_tree, retained_branch,
};
pub(super) struct TimelineDiffStore {
    pub view: DiffViewState,
    pub(super) root: BTreeMap<TargetId, RetainedDiff>,
    folded: BTreeMap<TargetId, SavedExpansionState>,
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
    Indexed(crate::history::IndexedCheckpointDiff),
    ProviderChanges(crate::history::IndexedFileChanges),
    PlanPatch(crate::history::IndexedPlanPatch),
}

pub(super) struct RetainedDiff {
    source: Arc<CapturedDiff>,
    model: Arc<SavedDiffProjection>,
    target: BTreeMap<TargetId, SavedDiffTarget>,
}

struct DiffWork {
    id: TargetId,
    width: WidthProfile,
    nesting: usize,
    source: Arc<CapturedDiff>,
    model: Option<Arc<SavedDiffProjection>>,
    previous_model: Option<Arc<SavedDiffProjection>>,
    folded: Option<SavedExpansionState>,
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
    Gap(Box<TimelineGap>),
    Node(Box<NodeRequest>, TargetId, Option<String>),
    Refresh,
}

struct TimelineGap {
    root: TargetId,
    generation: u64,
    block: BlockId,
    row: usize,
    expansion: GapExpansion,
}

impl TimelineGap {
    /// Reject a folded or replaced interval both before preparation and at publication.
    fn validate(&self, open: &OpenSession) -> Result<()> {
        let retained = open
            .diff
            .root
            .get(&self.root)
            .context("timeline diff retired")?;
        ensure!(
            open.view.sections.nodes.generation(&self.root.0) == Some(self.generation)
                && open
                    .action
                    .get(&self.root)
                    .is_some_and(|action| retained.source.matches(action))
                && retained
                    .target
                    .contains_key(&TargetId(self.block.0.clone())),
            "timeline comparison changed"
        );
        let block = open
            .view
            .sections
            .document
            .document
            .block(&self.block)
            .context("timeline gap is no longer visible")?;
        ensure!(
            block.metadata.gaps.iter().any(|gap| {
                gap.row == self.row
                    && gap.id == self.expansion.id
                    && gap.remaining == self.expansion.remaining
            }),
            "timeline gap changed"
        );
        Ok(())
    }
}

impl Default for TimelineDiffStore {
    fn default() -> Self {
        Self {
            view: DiffViewState::new(DiffCapabilities::Source, DiffVisibility::All),
            root: BTreeMap::new(),
            folded: BTreeMap::new(),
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
    /// Retire a comparison together with its folded display choices.
    pub(super) fn retire(&mut self, target: &TargetId) {
        self.root.remove(target);
        self.folded.remove(target);
    }

    /// Restore already rendered branches into a newly projected timeline entry.
    pub(super) fn overlay<'target>(
        &self,
        open: &OpenSession,
        blocks: &mut Vec<BufferBlock>,
        targets: impl IntoIterator<Item = &'target TargetId>,
    ) -> Result<()> {
        let transcript = &open.view.transcript;
        let width = transcript.views.profile().unwrap_or(&open.view.last_width);
        for id in targets {
            let Some(retained) = self.root.get(id) else {
                continue;
            };
            let Some(nesting) = blocks
                .iter()
                .find(|block| {
                    block.id.0 == id.0 && block.metadata.fold.iter().any(|fold| fold.id.0 == id.0)
                })
                .map(diff_indent)
            else {
                continue;
            };
            let block = if width == &open.view.last_width
                && let Some(block) = retained_branch(transcript, id, nesting)?
            {
                block
            } else {
                let frame = retained.model.render_fitted(
                    &format!("{}:shared", id.0),
                    forge_buffer::width::LayoutWidth::from(width).inset(nesting),
                )?;
                let mut block = frame.block;
                native_nodes(&mut block, id, &frame.target);
                nest_branch(id, block, nesting)?
            };
            replace_tree(blocks, id, block)?;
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
) -> Result<Option<DiffUpdate>> {
    let (document, transition, operation) = {
        let mut presentation = presentation.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("session presentation lock poisoned")
        })?;
        match request {
            PresentationRequest::DiffInput { input } if input.action.starts_with("source_gap:") => {
                let open = presentation.validate_input(input)?;
                let block = open
                    .view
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
                    return expand_excerpt(open, &input.block, &gap, &expansion)
                        .map(|()| Some(DiffUpdate::Empty {}));
                }
                let root =
                    node_root(open, &input.block.0).context("timeline gap owner disappeared")?;
                let gap = TimelineGap {
                    generation: open
                        .view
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
                    open.diff.operation.clone(),
                )
            }
            PresentationRequest::DiffInput { input } => {
                let open = presentation.validate_input(input)?;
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
                    open.diff.operation.clone(),
                )
            }
            PresentationRequest::Node { request } => {
                presentation.flush_document()?;
                let open = OpenSession::document_mut(&mut presentation.open, &request.document)?;
                let Some(root) = node_root(open, &request.node) else {
                    return Ok(None);
                };
                if !open.view.sections.admit(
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
                        .view
                        .sections
                        .entry_owner(&root.0)
                        .is_some_and(|owner| {
                            open.history
                                .as_ref()
                                .is_some_and(|history| history.entries.contains(owner))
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
                    .view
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
                    open.diff.operation.clone(),
                )
            }
            PresentationRequest::Sync { document, .. }
            | PresentationRequest::SuggestionRefresh { document, .. }
            | PresentationRequest::Snapshot { document }
            | PresentationRequest::Highlight { document }
            | PresentationRequest::Open { document, .. }
            | PresentationRequest::OpenView { document, .. }
            | PresentationRequest::Resize { document, .. } => {
                let Some(open) = presentation
                    .open
                    .as_ref()
                    .filter(|open| &open.view.transcript_id == document)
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
                let mut presentation = presentation.lock().map_err(|_| {
                    crate::error::HarnessError::Poisoned("session presentation lock poisoned")
                })?;
                let session_id = presentation.session_id.clone();
                let open = OpenSession::document_mut(&mut presentation.open, &document)?;
                let options = match &transition {
                    Transition::Control(request) => {
                        if open.diff.view.requested() != *request {
                            return Ok(DiffUpdate::Changed {
                                diff_view: open.diff.view.committed(),
                            });
                        }
                        request.options
                    }
                    Transition::Node(request, _, _) => {
                        if !open
                            .diff
                            .expansion
                            .current(&FoldId(request.node.clone()), intent(request))
                        {
                            return Ok(DiffUpdate::Empty {});
                        }
                        ensure!(
                            open.view.sections.nodes.generation(&request.node)
                                == Some(request.generation),
                            "timeline diff node was retired"
                        );
                        open.diff.view.committed()
                    }
                    Transition::Gap(gap) => {
                        ensure!(
                            Arc::ptr_eq(&operation, &open.diff.operation),
                            "timeline document replaced"
                        );
                        gap.validate(open)?;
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
                                retained.is_some()
                                    || open.view.sections.expansion(&id.0) == Some(true)
                            }
                            Transition::Gap(gap) => &gap.root == id,
                            Transition::Node(_, root, _) => root == id,
                            Transition::Refresh => previous.is_some() && retained.is_none(),
                        };
                        selected.then(|| DiffWork {
                            id: id.clone(),
                            width: open
                                .view
                                .transcript
                                .views
                                .profile()
                                .unwrap_or(&open.view.last_width)
                                .clone(),
                            nesting: open
                                .view
                                .transcript
                                .document
                                .block(&BlockId(id.0.clone()))
                                .map_or(2, diff_indent),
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
                            folded: open.diff.folded.get(id).cloned(),
                            previous_model: previous
                                .filter(|_| retained.is_none())
                                .map(|previous| Arc::clone(&previous.model)),
                            target: match (&transition, retained) {
                                (Transition::Gap(gap), Some(retained)) => {
                                    retained.target.get(&TargetId(gap.block.0.clone())).cloned()
                                }
                                (Transition::Node(request, _, _), Some(retained)) => retained
                                    .target
                                    .get(&TargetId(request.node.clone()))
                                    .cloned(),
                                _ => None,
                            },
                            edit_session: (id
                                .0
                                .ends_with(super::super::projection::workspace::PLAN_EDITS_SUFFIX)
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
            let mut presentation = presentation.lock().map_err(|_| {
                crate::error::HarnessError::Poisoned("session presentation lock poisoned")
            })?;
            let open = OpenSession::document_mut(&mut presentation.open, &document)?;
            if let Transition::Gap(gap) = &transition {
                ensure!(
                    Arc::ptr_eq(&operation, &open.diff.operation),
                    "timeline document replaced"
                );
                gap.validate(open)?;
            }
            if let Transition::Control(request) = &transition
                && open.diff.view.requested() != *request
            {
                return Ok(DiffUpdate::Changed {
                    diff_view: open.diff.view.committed(),
                });
            }
            if let Transition::Node(request, _, _) = &transition
                && (!open
                    .diff
                    .expansion
                    .current(&FoldId(request.node.clone()), intent(request))
                    || !open.view.sections.admit(
                        &request.view,
                        request.sequence,
                        &request.node,
                        request.generation,
                    )?)
            {
                return Ok(DiffUpdate::Empty {});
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
                if let Some(heading_block) = open.view.transcript.document.block(&heading)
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
            let changed = open.view.transcript.replace_diff_subtrees(edits)?;
            if let Err(failure) = open
                .view
                .sections
                .replace_diff_branches(&mut open.view.transcript, changed)
            {
                let diagnostic = format!("loaded section projection: {failure:#}");
                open.view.failure = Some(diagnostic.clone());
                return Err(super::super::TranscriptProjectionFailure::new(diagnostic).into());
            }
            for (id, retained) in retained_roots {
                open.diff.folded.remove(&id);
                open.diff.root.insert(id, retained);
            }
            let extending = matches!(
                &transition,
                Transition::Node(request, _, _) if matches!(request.action, NodeAction::LoadMore)
            );
            if !extending {
                open.view.apply_projection()?;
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
                        .view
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
                                        .view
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
                    open.view.sections.set(
                        &mut open.view.transcript,
                        crate::session::presentation::sections::SectionRequest {
                            view: request.view.clone(),
                            sequence: request.sequence,
                            id: node,
                            expanded,
                            more,
                            page: Some((request.rows, request.width.clone())),
                        },
                    )?;
                    open.view.apply_projection()?;
                }
                Transition::Gap(_) | Transition::Refresh => {}
            }
            Ok(DiffUpdate::Changed {
                diff_view: open.diff.view.committed(),
            })
        }
        .await;
        if let Ok(mut presentation) = presentation.lock()
            && let Some(open) = presentation
                .open
                .as_mut()
                .filter(|open| open.view.transcript_id == document)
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
                            crate::session::planning::authoring_edit_label(path, session_id)
                        })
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
            match source.as_ref() {
                CapturedDiff::Patch { text, checkpoint } => {
                    let text = Arc::clone(text);
                    let checkpoint = checkpoint.clone();
                    let data_root = data_root.to_owned();
                    worker(syntax.pool(), text.len(), move || {
                        let saved = crate::session::presentation::saved_diff::capture(
                            &data_root,
                            checkpoint.as_ref(),
                            text,
                        );
                        prepare_model(saved)
                    })
                    .await?
                }
                CapturedDiff::Indexed(checkpoint) => {
                    let saved = crate::session::presentation::saved_diff::capture_indexed(
                        data_root,
                        checkpoint.clone(),
                        reads,
                        diff,
                    )
                    .await?;
                    worker(syntax.pool(), saved.text.len(), move || {
                        prepare_model(saved)
                    })
                    .await?
                }
                CapturedDiff::ProviderChanges(source) => {
                    let saved = crate::session::presentation::saved_diff::capture_reported(
                        data_root,
                        source.clone(),
                        reads,
                    )
                    .await?;
                    worker(syntax.pool(), saved.text.len(), move || {
                        prepare_model(saved)
                    })
                    .await?
                }
                CapturedDiff::PlanPatch(source) => {
                    let saved = crate::session::presentation::saved_diff::capture_plan_patch(
                        data_root,
                        source.clone(),
                        reads,
                    )
                    .await?;
                    worker(syntax.pool(), saved.text.len(), move || {
                        prepare_model(saved)
                    })
                    .await?
                }
            }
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
            model.install(&analysis.key, analysis.projection, analysis.diagnostic)?;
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
        let frame = model.render_fitted(
            &format!("{}:shared", id.0),
            forge_buffer::width::LayoutWidth::from(&width).inset(nesting),
        )?;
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

fn expand_excerpt(
    open: &mut OpenSession,
    block: &BlockId,
    gap: &DiffGap,
    expansion: &GapExpansion,
) -> Result<()> {
    let prior = open
        .excerpts
        .expand_source_gap(block, gap, expansion)?
        .context("source excerpt is no longer retained")?;
    if let Err(error) = replace_excerpt(open, block) {
        open.excerpts.restore_source_gap(block, &gap.id, prior);
        return Err(error);
    }
    open.view.apply_projection()?;
    Ok(())
}

fn replace_excerpt(open: &mut OpenSession, block: &BlockId) -> Result<()> {
    let target = TargetId(format!("{}:markdown-syntax", block.0));
    let source = open.syntax.get(&target).context("missing excerpt source")?;
    let message = source
        .message
        .as_deref()
        .context("missing excerpt message")?;
    let transcript = &open.view.transcript;
    let previous = transcript
        .document
        .block(block)
        .context("missing excerpt block")?;
    let width = transcript.views.profile().unwrap_or(&open.view.last_width);
    let mut rendered = super::super::projection::reproject_message(
        previous,
        message,
        Some(source.role),
        source.indent,
        width,
        &open.excerpts,
    )?;
    streaming::set_origin(&mut rendered, source.origin);
    install_indexed_body(open, rendered, None)
}

fn in_edit_group(open: &OpenSession, target: &TargetId) -> bool {
    let document = &open.view.transcript.document;
    document
        .block(&BlockId(target.0.clone()))
        .and_then(|block| block.metadata.node.as_ref())
        .and_then(|node| node.parent.as_ref())
        .and_then(|parent| open.view.sections.nodes.anchor(&parent.0))
        .and_then(|anchor| document.block(anchor))
        .and_then(|block| block.metadata.node.as_ref())
        .is_some_and(|node| node.kind == NodeKind::Changes)
}

fn node_root(open: &OpenSession, node: &str) -> Option<TargetId> {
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
        .view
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
                .view
                .transcript
                .document
                .block_index(&BlockId(id.0.clone()))?;
            let heading = open
                .view
                .transcript
                .document
                .block(&BlockId(id.0.clone()))?;
            let end = heading
                .metadata
                .fold
                .iter()
                .find(|fold| fold.id.0 == id.0)
                .and_then(|fold| open.view.transcript.document.block_index(&fold.end.block))?;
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
    open: &mut OpenSession,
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
            .view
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
        let changes = open.view.transcript.replace_diff_subtrees(vec![
            super::super::document::DiffSubtreeEdit {
                block: nest_branch(root, Vec::new(), diff_indent(previous))?,
                heading,
                previous_end: fold.end.block.clone(),
            },
        ])?;
        open.view
            .sections
            .replace_diff_branches(&mut open.view.transcript, changes)?;
        if let Some(retained) = open.diff.root.remove(root) {
            open.diff
                .folded
                .insert(root.clone(), retained.model.expansion_state());
        }
    }
    open.view.sections.set(
        &mut open.view.transcript,
        crate::session::presentation::sections::SectionRequest {
            view: request.view.clone(),
            sequence: request.sequence,
            id: &request.node,
            expanded: false,
            more: false,
            page: Some((request.rows, request.width.clone())),
        },
    )?;
    open.view
        .apply_projection()
        .map_err(crate::HarnessError::from)
}

pub(super) fn captured_file_action(
    open: &OpenSession,
    block: &BlockId,
) -> Option<TranscriptAction> {
    let root = node_root(open, &block.0)?;
    open.action.get(&root).cloned()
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
    let result = receiver.await.context("timeline projection worker ended");
    ticket.completed().await;
    result?
}
