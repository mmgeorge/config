use std::{collections::HashMap, sync::Arc, time::Instant};

use crate::error::{Context, Result, ensure};
use forge_buffer::{
    block::{GapExpansion, TargetRange, TextPosition, TextRange},
    document::BufferDocument,
    identity::{BlockId, DocumentId, DocumentRevision, TargetId},
};
use forge_diff::{RawHunkId, cache::AnalysisHandle};
use forge_diff_view::{
    source_diff::{SourceDiffElement, SourceDiffView},
    view::{DiffPresentation, DiffViewAction, DiffViewOptions, DiffViewRequest},
};
use forge_syntax::{
    source::{SourceCoordinate, SourceSide},
    syntax::HighlightedSource,
    workers::{WorkBudget, WorkPriority},
};

use crate::{
    FileBodyUpdate, BodyState, StatusInput, StatusService, StatusUpdate,
    document::{BlockSource, DisplayGroupTarget, FileTarget, HunkTarget, StatusDocument},
    selection::{SelectionVersion, remember},
};

fn question_fingerprint(bytes: [u8; 32]) -> String {
    use std::fmt::Write as _;
    let mut fingerprint = String::with_capacity(64);
    for byte in bytes {
        write!(fingerprint, "{byte:02x}").expect("writing to a string cannot fail");
    }
    fingerprint
}

struct SourcePageInput {
    target: TargetId,
    generation: u64,
    base: Option<DocumentRevision>,
    analysis: AnalysisHandle,
    old: Option<HighlightedSource>,
    new: Option<HighlightedSource>,
    source_view: Option<SourceDiffView>,
    body: BufferDocument,
    raw_target: Arc<HashMap<RawHunkId, TargetId>>,
    group_target: HashMap<Vec<RawHunkId>, DisplayGroupTarget>,
    hunks_closed: bool,
}

struct SourcePage {
    target: TargetId,
    generation: u64,
    base: Option<DocumentRevision>,
    source_view: SourceDiffView,
    body: BufferDocument,
    update: FileBodyUpdate,
    hunk: HashMap<TargetId, HunkTarget>,
    raw_target: Arc<HashMap<RawHunkId, TargetId>>,
    group: HashMap<usize, DisplayGroupTarget>,
    source: HashMap<BlockId, BlockSource>,
    changed_row: HashMap<BlockId, forge_diff_view::layout::EditTarget>,
    row_group: HashMap<BlockId, TargetId>,
    retained: usize,
    append: bool,
}

struct DocumentDiffRequest {
    id: DocumentId,
    document: Arc<tokio::sync::Mutex<StatusDocument>>,
    request: DiffViewRequest,
}

pub(crate) enum SourceViewChange {
    Options(DiffViewOptions),
    Restore {
        options: DiffViewOptions,
        rows: usize,
    },
    Demand,
    Gap(GapExpansion),
    Extraction(usize),
    Replacement(usize),
    Declaration {
        identity: String,
        expanded: bool,
    },
}

impl StatusService {
    /// Commit linked inline comparisons with their owning status view in one native transaction.
    pub async fn change_diff_views(
        &self,
        input: StatusInput,
        related: Vec<DocumentId>,
    ) -> Result<Vec<StatusUpdate>> {
        let parent = self.get(&input.document)?;
        let mut selected = Vec::new();
        for id in related {
            if id != input.document && !selected.iter().any(|(previous, _)| previous == &id) {
                selected.push((id.clone(), self.get(&id)?));
            }
        }
        let repository = parent.lock().await.repository.identity.worktree.clone();
        for (_, document_handle) in &selected {
            let related = document_handle.lock().await;
            ensure!(
                related.repository.identity.worktree == repository,
                "linked diff belongs to another worktree"
            );
            ensure!(
                related.comparison.is_some(),
                "linked diff is not a read-only comparison"
            );
        }
        let request = {
            let mut document = parent.lock().await;
            crate::selection::resolve_position(&document, &input)?;
            let view = &mut document.diff_view;
            let request = match input.action.as_str() {
                "toggle_tree_sitter_diff" => {
                    let mut options = view.requested().options;
                    options.tree_sitter_diff = !options.tree_sitter_diff;
                    view.request_options(options)
                }
                "toggle_rename_references" => {
                    let mut options = view.requested().options;
                    options.hide_rename_references = !options.hide_rename_references;
                    view.request_options(options)
                }
                command => view.request(
                    DiffViewAction::from_command(command).context("unknown diff control")?,
                ),
            }
            .map_err(|error| crate::StatusError::external("apply diff controls", error))?;
            document.input.insert(input.view.clone(), input.sequence);
            request
        };
        let mut requests = vec![DocumentDiffRequest {
            id: input.document.clone(),
            document: parent,
            request,
        }];
        for (id, related) in selected {
            let result = {
                let mut document = related.lock().await;
                if document.repository.identity.worktree != repository {
                    Err(crate::error::rejected!(
                        "linked diff belongs to another worktree"
                    ))
                } else {
                    document
                        .diff_view
                        .request_options(request.options)
                        .map_err(|error| {
                            crate::StatusError::external("apply linked diff controls", error)
                        })
                }
            };
            match result {
                Ok(request) => requests.push(DocumentDiffRequest {
                    id,
                    document: related,
                    request,
                }),
                Err(error) => {
                    for entry in requests {
                        entry.document.lock().await.diff_view.fail(entry.request);
                    }
                    return Err(error);
                }
            }
        }
        requests.sort_by(|left, right| left.id.0.cmp(&right.id.0));
        let service = self.clone();
        let (sender, receiver) = tokio::sync::oneshot::channel();
        tokio::spawn(async move {
            let started = Instant::now();
            let result = async {
                loop {
                    let mut revision = Vec::with_capacity(requests.len());
                    let mut prepared = Vec::with_capacity(requests.len());
                    for entry in &requests {
                        let (current, work) = {
                            let document = entry.document.lock().await;
                            document._admission.check()?;
                            if document.diff_view.requested() != entry.request {
                                return Ok(Vec::new());
                            }
                            let work = document
                                .file
                                .iter()
                                .filter(|(_, file)| file.source_state.analysis().is_some())
                                .map(|(target, file)| {
                                    SourcePageInput::capture(&document, target.clone(), file)
                                })
                                .collect::<Result<Vec<_>>>()?;
                            (document.revision, work)
                        };
                        revision.push(current);
                        let mut source = Vec::with_capacity(work.len());
                        for work in work {
                            source.push(
                                service
                                    .prepare_source_view(
                                        &entry.id,
                                        work,
                                        SourceViewChange::Options(entry.request.options),
                                    )
                                    .await?,
                            );
                        }
                        prepared.push(source);
                    }
                    let mut document = Vec::with_capacity(requests.len());
                    for entry in &requests {
                        document.push(entry.document.lock().await);
                    }
                    for (index, current) in document.iter().enumerate() {
                        current._admission.check()?;
                        if current.diff_view.requested() != requests[index].request {
                            return Ok(Vec::new());
                        }
                    }
                    if document.iter().enumerate().any(|(index, current)| {
                        current.revision != revision[index]
                            || prepared[index]
                                .iter()
                                .any(|source| !source.current(current))
                    }) {
                        continue;
                    }
                    let next = document
                        .iter()
                        .map(|document| document.revision.next())
                        .collect::<Result<Vec<_>, _>>()?;
                    let mut update = Vec::with_capacity(document.len());
                    for (index, (current, source)) in document.iter_mut().zip(prepared).enumerate()
                    {
                        let before = current.diff_view.committed();
                        let version = SelectionVersion::capture(current);
                        let body = source
                            .into_iter()
                            .map(|source| source.adopt(current))
                            .collect();
                        assert!(
                            current.diff_view.commit(requests[index].request),
                            "validated diff request"
                        );
                        // Body adoption leaves the inventory and its semantic file rows intact.
                        let mut delta = current.empty_delta();
                        delta.next = next[index];
                        let options = current.diff_view.committed();
                        delta.diff_view = (before != options).then_some(options);
                        current.revision = next[index];
                        remember(current, version);
                        update.push(StatusUpdate {
                            origin: None,
                            document: current.id.clone(),
                            published_at: Instant::now(),
                            delta,
                            body,
                            operation_id: 0,
                            phase: "diff",
                            diagnostic: Vec::new(),
                            elapsed_us: started.elapsed().as_micros(),
                            resync: false,
                        });
                    }
                    return Ok(update);
                }
            }
            .await;
            if result.is_err() {
                for entry in &requests {
                    entry.document.lock().await.diff_view.fail(entry.request);
                }
            }
            let _ = sender.send(result);
        });
        receiver.await.context("status diff control task ended")?
    }

    /// Expand a control in the addressed body without resolving a Git action.
    pub async fn expand_gap(&self, input: StatusInput, gap: GapExpansion) -> Result<FileBodyUpdate> {
        let crate::StatusLocation::Body {
            file,
            block,
            position,
            ..
        } = &input.location
        else {
            crate::error::bail!("expected a source gap in a file body");
        };
        let document_handle = self.get(&input.document)?;
        let work = {
            let mut document = document_handle.lock().await;
            ensure!(
                input.action == "expand_gap"
                    && crate::selection::resolve_position(&document, &input)?.is_none(),
                "expected a source gap without a Git target"
            );
            let target = crate::protocol::file_target(*file);
            let file = document
                .file
                .get(&target)
                .context("source file disappeared")?;
            let row = file
                .body
                .as_ref()
                .and_then(|body| body.block(block))
                .context("source gap disappeared")?;
            ensure!(
                row.metadata.gaps.iter().any(|control| {
                    control.row == position.row
                        && control.id == gap.id
                        && control.remaining == gap.remaining
                }),
                "source gap changed"
            );
            let work = SourcePageInput::capture(&document, target, file)?;
            ensure!(work.source_view.is_some(), "source diff for this gap expired");
            document.input.insert(input.view, input.sequence);
            work
        };
        let prepared = self
            .prepare_source_view(&input.document, work, SourceViewChange::Gap(gap))
            .await?;
        let mut document = document_handle.lock().await;
        document._admission.check()?;
        ensure!(
            document.revision == input.revision && prepared.current(&document),
            "source gap expansion was superseded"
        );
        Ok(prepared.adopt(&mut document))
    }

    /// Resolve expansion from the captured native declaration target.
    pub async fn source_section(&self, input: StatusInput) -> Result<FileBodyUpdate> {
        if matches!(
            input.action.as_str(),
            "toggle_extraction" | "toggle_replacement"
        ) {
            let crate::StatusLocation::Body { file, block, .. } = &input.location else {
                crate::error::bail!("expected a source row in a file body");
            };
            let document_handle = self.get(&input.document)?;
            let (work, change) = {
                let mut document = document_handle.lock().await;
                crate::selection::resolve_position(&document, &input)?
                    .context("source row target is missing")?;
                let target = crate::protocol::file_target(*file);
                let file = document
                    .file
                    .get(&target)
                    .context("source file disappeared")?;
                let row = file
                    .body
                    .as_ref()
                    .and_then(|body| body.block(block))
                    .context("source row disappeared")?;
                let line = row
                    .metadata
                    .source_anchor
                    .as_ref()
                    .and_then(|anchor| anchor.after.as_ref())
                    .context("missing new source line")?
                    .start;
                let change = if input.action == "toggle_replacement" {
                    ensure!(
                        row.metadata.replacement_target.as_ref() == Some(block),
                        "expected a combined row"
                    );
                    SourceViewChange::Replacement(line)
                } else {
                    ensure!(
                        row.metadata.extraction_target.is_some(),
                        "expected an extracted call"
                    );
                    SourceViewChange::Extraction(line)
                };
                let work = SourcePageInput::capture(&document, target, file)?;
                document.input.insert(input.view, input.sequence);
                (work, change)
            };
            let prepared = self
                .prepare_source_view(&input.document, work, change)
                .await?;
            let mut document = document_handle.lock().await;
            document._admission.check()?;
            ensure!(
                document.revision == input.revision && prepared.current(&document),
                "source row toggle was superseded"
            );
            return Ok(prepared.adopt(&mut document));
        }
        let expanded = match input.action.as_str() {
            "source_expand" => true,
            "source_collapse" => false,
            _ => crate::error::bail!("unknown source section action"),
        };
        let document_handle = self.get(&input.document)?;
        let (target, identity) = {
            let mut document = document_handle.lock().await;
            let target = crate::selection::resolve_position(&document, &input)?
                .context("source section target is missing")?;
            let target = document
                .hunk
                .get(&target)
                .context("source section expired")?;
            let identity = target
                .declaration
                .clone()
                .context("target is not a semantic declaration")?;
            let target = target.file.clone();
            document.input.insert(input.view.clone(), input.sequence);
            (target, identity)
        };
        self.demand_source_view(
            &input.document,
            &target,
            SourceViewChange::Declaration { identity, expanded },
        )
        .await
    }

    pub(crate) async fn render_source_file(
        &self,
        document: &mut StatusDocument,
        target: &TargetId,
        file: &mut FileTarget,
        rows: usize,
    ) -> Result<FileBodyUpdate> {
        ensure!(
            file.body.is_none(),
            "source restoration requires a reset body"
        );
        let work = SourcePageInput::capture(document, target.clone(), file)?;
        let prepared = self
            .prepare_source_view(
                &document.id,
                work,
                SourceViewChange::Restore {
                    options: document.diff_view.committed(),
                    rows,
                },
            )
            .await?;
        Ok(prepared.adopt_file(document, file))
    }

    pub(crate) async fn demand_source_view(
        &self,
        document_id: &DocumentId,
        target: &TargetId,
        change: SourceViewChange,
    ) -> Result<FileBodyUpdate> {
        let document_handle = self.get(document_id)?;
        let (revision, options, work) = {
            let document = document_handle.lock().await;
            let file = document
                .file
                .get(target)
                .context("source file disappeared")?;
            (
                document.revision,
                document.diff_view.committed(),
                SourcePageInput::capture(&document, target.clone(), file)?,
            )
        };
        if work
            .source_view
            .as_ref()
            .is_none_or(|source_view| source_view.options() != options)
        {
            let prepared = self
                .prepare_source_view(document_id, work, SourceViewChange::Options(options))
                .await?;
            let mut document = document_handle.lock().await;
            ensure!(
                document.revision == revision && prepared.current(&document),
                "source demand was superseded"
            );
            return Ok(prepared.adopt(&mut document));
        }
        let prepared = self.prepare_source_view(document_id, work, change).await?;
        let mut document = document_handle.lock().await;
        document._admission.check()?;
        ensure!(
            document.revision == revision && prepared.current(&document),
            "source demand was superseded"
        );
        Ok(prepared.adopt(&mut document))
    }

    async fn prepare_source_view(
        &self,
        document: &DocumentId,
        work: SourcePageInput,
        change: SourceViewChange,
    ) -> Result<SourcePage> {
        let document = document.clone();
        let retained =
            work.analysis.retained_source_bytes() + work.analysis.retained_result_bytes();
        let permit = self
            .syntax
            .pool()
            .reserve(WorkPriority::Visible, WorkBudget::new(retained, None))
            .map_err(|error| {
                crate::StatusError::external("admit Status source presentation", error)
            })?;
        let ticket = permit.ticket();
        let (sender, receiver) = tokio::sync::oneshot::channel();
        permit.submit(move |_| {
            let _ = sender.send(work.prepare(document, change));
        });
        let result = receiver
            .await
            .context("status source presentation worker ended");
        ticket.completed().await;
        result?
    }
}

impl SourcePageInput {
    fn capture(document: &StatusDocument, target: TargetId, file: &FileTarget) -> Result<Self> {
        let analysis = file
            .source_state
            .analysis()
            .cloned()
            .context("source analysis is not acquired")?;
        let source_view = file
            .source_view
            .as_ref()
            .filter(|source_view| {
                source_view.analysis().source().old().identity()
                    == analysis.source().old().identity()
                    && source_view.analysis().source().new_side().identity()
                        == analysis.source().new_side().identity()
            })
            .cloned();
        let group_target = file
            .group
            .values()
            .filter_map(|group| {
                let action = document.hunk.get(&group.target)?;
                action
                    .declaration
                    .is_none()
                    .then(|| (action.raw.clone(), group.clone()))
            })
            .collect();
        Ok(Self {
            raw_target: Arc::clone(&file.hunk),
            group_target,
            hunks_closed: document.local_path.is_some()
                && file.section == crate::StatusSection::Staged,
            target,
            generation: file.generation,
            base: file.body.as_ref().map(BufferDocument::revision),
            analysis,
            old: file.old_syntax.clone(),
            new: file.new_syntax.clone(),
            source_view,
            body: match &file.body {
                Some(body) => body.clone(),
                None => BufferDocument::new(
                    DocumentId(format!("body:{}:{}", file.id, file.generation)),
                    Vec::new(),
                )?,
            },
        })
    }

    fn prepare(self, document: DocumentId, change: SourceViewChange) -> Result<SourcePage> {
        let limits = forge_diff_view::view::page_limits();

        let mut start = 0;
        let (mut source_view, restored_rows) = match (self.source_view, change) {
            (None, SourceViewChange::Options(options)) => {
                let mut source_view = SourceDiffView::for_options(
                    self.analysis,
                    self.old,
                    self.new,
                    Default::default(),
                    options,
                    true,
                )?;
                if !source_view.materialized() {
                    source_view.demand(limits)?;
                }
                (source_view, 0)
            }
            (None, SourceViewChange::Restore { options, rows }) => {
                let mut source_view = SourceDiffView::for_options(
                    self.analysis,
                    self.old,
                    self.new,
                    Default::default(),
                    options,
                    true,
                )?;
                if !source_view.materialized() {
                    source_view.demand(limits)?;
                }
                (source_view, rows)
            }
            (existing, change) => {
                let mut source_view = existing
                    .unwrap_or_else(|| {
                        SourceDiffView::new(
                            self.analysis,
                            self.old,
                            self.new,
                            Default::default(),
                        )
                    })
                    .with_inline_replacements();
                let restored_rows = match &change {
                    SourceViewChange::Restore { rows, .. } => *rows,
                    SourceViewChange::Options(options)
                        if options.tree_sitter_diff != source_view.options().tree_sitter_diff
                            || options.hide_rename_references
                                != source_view.options().hide_rename_references =>
                    {
                        source_view.retained_source_rows()
                    }
                    _ => 0,
                };
                match change {
                    SourceViewChange::Options(options)
                    | SourceViewChange::Restore { options, .. } => {
                        source_view = source_view.into_reconfigured(options)?;
                        if !source_view.materialized() {
                            source_view.demand(limits)?;
                        }
                    }
                    SourceViewChange::Demand => {
                        let page = source_view.prepare(limits)?;
                        if self.body.block_count() > 0 {
                            start = page.start;
                        }
                    }
                    SourceViewChange::Declaration { identity, expanded } => {
                        source_view.declaration(&identity, expanded, limits)?
                    }
                    SourceViewChange::Gap(gap) => source_view.expand_gap(&gap)?,
                    SourceViewChange::Extraction(line) => source_view.toggle_extraction(line)?,
                    SourceViewChange::Replacement(line) => source_view.toggle_replacement(line)?,
                }
                (source_view, restored_rows)
            }
        };
        while source_view.options().presentation == DiffPresentation::Full
            && source_view.retained_source_rows() < restored_rows
            && source_view.more()
        {
            source_view.demand(limits)?;
        }
        let file = self
            .target
            .0
            .strip_prefix("file:")
            .context("invalid source file target")?
            .parse::<u64>()?;
        let mut hunk = HashMap::new();
        let mut raw_target = self.raw_target;
        let mut visible_groups = HashMap::new();
        let analysis = source_view.analysis();
        let mut fingerprints = HashMap::new();
        let mut occurrences = HashMap::new();
        for hunk in analysis.hunks() {
            *occurrences.entry(hunk.change_fingerprint).or_insert(0) += 1;
            fingerprints.insert(hunk.id, hunk);
        }
        let mut source = HashMap::new();
        let mut changed_row = HashMap::new();
        let mut row_group = HashMap::new();
        let mut group = Vec::new();
        let mut group_action = None;
        let mut declaration = HashMap::new();
        let prefix = format!("status:{file}");
        let mut group_index = if start == 0 {
            0
        } else {
            self.group_target.len()
        };
        let (overlap, mut blocks) = source_view.render_from(&prefix, start, |element, block| {
            let group_heading = matches!(&element, SourceDiffElement::Hunk(_));
            let raw_identity = match &element {
                SourceDiffElement::Row(row) => row.raw_id,
                _ => None,
            };
            if let SourceDiffElement::Row(row) = &element
                && let Some(hunk) = raw_identity.and_then(|id| fingerprints.get(&id))
                && occurrences.get(&hunk.change_fingerprint) == Some(&1)
            {
                let (old, new) = (&hunk.old_lines, &hunk.new_lines);
                let position = row
                    .new_coordinate()
                    .filter(|coordinate| new.contains(&coordinate.line))
                    .map(|coordinate| ("new", coordinate.line - new.start))
                    .or_else(|| {
                        row.old_coordinate()
                            .filter(|coordinate| old.contains(&coordinate.line))
                            .map(|coordinate| ("old", coordinate.line - old.start))
                    });
                if let Some((side, offset)) = position {
                    let fingerprint = question_fingerprint(hunk.change_fingerprint);
                    block.metadata.diff_question_anchor =
                        Some(format!("{fingerprint}:{side}:{offset}"));
                }
            }
            let scope = block
                .metadata
                .content_node
                .as_ref()
                .and_then(|node| declaration.get(node))
                .cloned();
            let mut removals = Vec::new();
            let (raw, scope, coordinate) = match element {
                SourceDiffElement::Hunk(display) => {
                    if start > 0
                        && visible_groups.is_empty()
                        && self.group_target.contains_key(&display.raw_ids)
                    {
                        group_index = group_index.saturating_sub(1);
                    }
                    if scope.is_none() {
                        block.id = match self.group_target.get(&display.raw_ids) {
                            Some(previous) => previous.header.clone(),
                            // A preserved group can move to another ordinal. Namespace new
                            // headers by the body version so they cannot reuse its old ID.
                            None => BlockId(format!(
                                "{}:generation:{}:revision:{}",
                                block.id.0,
                                self.generation,
                                self.body.revision().0
                            )),
                        };
                    }
                    group = display.raw_ids.clone();
                    let coordinate = if display.new_lines.is_empty() {
                        SourceCoordinate {
                            side: SourceSide::Old,
                            line: display.old_lines.start,
                            byte_column: 0,
                        }
                    } else {
                        SourceCoordinate {
                            side: SourceSide::New,
                            line: display.new_lines.start,
                            byte_column: 0,
                        }
                    };
                    (group.clone(), scope, Some(coordinate))
                }
                SourceDiffElement::Row(row) => {
                    if row.is_gap() {
                        // Only a passive omission can stand in for the display heading.
                        if block.metadata.gaps.is_empty()
                            && let Some(heading) = &group_action
                        {
                            row_group.insert(block.id.clone(), TargetId::clone(heading));
                        }
                        return Ok(());
                    }
                    let coordinate = row.new_coordinate().or(row.old_coordinate());
                    if block.metadata.gutter.iter().any(|g| {
                        g.chunk
                            .iter()
                            .any(|c| c.capture == "ForgeInlineRemovedText")
                    }) {
                        let comparison = source_view.presented_comparison(row);
                        for part in comparison.inline.iter().flatten() {
                            if let Some(line) = part.old_line.or(comparison.counterpart) {
                                removals.push((
                                    part.column,
                                    SourceCoordinate {
                                        side: SourceSide::Old,
                                        line,
                                        byte_column: part.old_column,
                                    },
                                ));
                            }
                        }
                    }
                    let mut contributions = row.raw_id.map_or_else(|| group.clone(), |id| vec![id]);
                    if let Some(target) = source_view.source_edits(row) {
                        contributions.extend(target.displaced);
                        changed_row.insert(block.id.clone(), target);
                        if let Some(heading) = &group_action {
                            row_group.insert(block.id.clone(), TargetId::clone(heading));
                        }
                    }
                    (contributions, scope, coordinate)
                }
                SourceDiffElement::Declaration(signature) => {
                    if let Some(node) = &block.metadata.content_node {
                        declaration.insert(node.clone(), signature.identity.clone());
                    }
                    (
                        source_view.declaration_hunks(&signature.identity)?,
                        Some(signature.identity.clone()),
                        Some(signature.origin),
                    )
                }
            };
            if !raw.is_empty() {
                let target = if raw_identity.is_some() && raw.len() > 1 {
                    TargetId(format!("action:{}", block.id.0))
                } else if scope.is_none()
                    && let Some(identity) = raw_identity
                {
                    if let Some(target) = raw_target.get(&identity) {
                        target.clone()
                    } else {
                        let target = TargetId(format!("action:{}", block.id.0));
                        Arc::make_mut(&mut raw_target).insert(identity, target.clone());
                        target
                    }
                } else if scope.is_none() && group_heading {
                    self.group_target.get(&raw).map_or_else(
                        || TargetId(format!("action:{}", block.id.0)),
                        |group| group.target.clone(),
                    )
                } else if scope.is_none() {
                    group_action
                        .clone()
                        .unwrap_or_else(|| TargetId(format!("action:{}", block.id.0)))
                } else {
                    TargetId(format!("action:{}", block.id.0))
                };
                if group_heading {
                    group_action = Some(target.clone());
                    visible_groups.insert(
                        group_index,
                        DisplayGroupTarget {
                            header: block.id.clone(),
                            target: target.clone(),
                        },
                    );
                    group_index += 1;
                }

                hunk.insert(
                    target.clone(),
                    HunkTarget {
                        file: self.target.clone(),
                        raw,
                        declaration: scope,
                    },
                );
                block.metadata.target.push(TargetRange {
                    id: target,
                    range: TextRange {
                        start: TextPosition { row: 0, column: 0 },
                        end: TextPosition {
                            row: block.text.row_count(),
                            column: 0,
                        },
                    },
                });
            }
            source.insert(
                block.id.clone(),
                BlockSource {
                    start: coordinate,
                    removals,
                },
            );
            Ok(())
        })?;
        if start == 0
            && let Some(first) = blocks.first_mut()
        {
            use sha2::{Digest, Sha256};
            let mut digest = Sha256::new();
            for identity in [
                analysis.source().old().identity(),
                analysis.source().new_side().identity(),
            ] {
                digest.update(identity.content_hash);
            }
            first.metadata.diff_question_file = Some(format!(
                "file:{}",
                question_fingerprint(digest.finalize().into())
            ));
        }
        if self.hunks_closed && source_view.options().presentation == DiffPresentation::Full {
            for block in &mut blocks {
                for fold in &mut block.metadata.fold {
                    fold.closed = true;
                }
            }
        }
        const BLOCK_OVERHEAD: usize = 256;
        let retained = blocks
            .iter()
            .map(|block| {
                block
                    .text
                    .wire_rows()
                    .iter()
                    .map(|row| row.len() + 1)
                    .sum::<usize>()
                    + (block.metadata.target.len()
                        + block.metadata.decoration.len()
                        + block.metadata.visible_decoration.len()
                        + block.metadata.fold.len())
                        * 192
                    + block.metadata.gutter.len() * 128
                    + block
                        .metadata
                        .gaps
                        .iter()
                        .map(|gap| std::mem::size_of_val(gap) + gap.id.len())
                        .sum::<usize>()
                    + BLOCK_OVERHEAD
            })
            .sum::<usize>();
        let mut body = self.body;
        let count = body.block_count();
        let patch = if start > 0 {
            body.edit(count - overlap..count, blocks)?
        } else {
            body.splice(0..count, blocks)?
        };
        let first = self.base.is_none() || self.base == Some(DocumentRevision(0));
        let more = source_view.more();
        let update = FileBodyUpdate {
            file_record: None,
            document,
            file,
            generation: self.generation,
            snapshot: first.then(|| body.snapshot()),
            patch: if first { None } else { patch },
            state: if more {
                BodyState::Partial
            } else {
                BodyState::Ready
            },
            more,
            syntax_diagnostic: None,
        };
        Ok(SourcePage {
            target: self.target,
            generation: self.generation,
            base: self.base,
            source_view,
            body,
            update,
            hunk,
            raw_target,
            group: visible_groups,
            source,
            changed_row,
            retained: retained.saturating_sub(overlap * BLOCK_OVERHEAD) + row_group.len() * 128,
            row_group,
            append: start > 0,
        })
    }
}

impl SourcePage {
    fn current(&self, document: &StatusDocument) -> bool {
        document.file.get(&self.target).is_some_and(|file| {
            file.generation == self.generation
                && file.body.as_ref().map(BufferDocument::revision) == self.base
                && file.source_state.analysis().is_some_and(|analysis| {
                    analysis.source().old().identity()
                        == self.source_view.analysis().source().old().identity()
                        && analysis.source().new_side().identity()
                            == self.source_view.analysis().source().new_side().identity()
                })
        })
    }

    fn adopt(self, document: &mut StatusDocument) -> FileBodyUpdate {
        let target = self.target.clone();
        let mut file = document
            .file
            .remove(&target)
            .expect("validated source file");
        let update = self.adopt_file(document, &mut file);
        document.file.insert(target, file);
        update
    }

    fn adopt_file(mut self, document: &mut StatusDocument, file: &mut FileTarget) -> FileBodyUpdate {
        file.body = Some(self.body);
        file.source_view = Some(self.source_view);
        file.hunk = self.raw_target;
        if self.append {
            file.retained_bytes += self.retained;
            document.retained_bytes += self.retained;
            file.source_row.extend(self.source);
            Arc::make_mut(&mut file.changed_row).extend(self.changed_row);
            Arc::make_mut(&mut file.row_group).extend(self.row_group);
            file.group.extend(self.group);
        } else {
            document.retained_bytes =
                document.retained_bytes.saturating_sub(file.retained_bytes) + self.retained;
            file.retained_bytes = self.retained;
            file.source_row = self.source;
            file.changed_row = Arc::new(self.changed_row);
            file.row_group = Arc::new(self.row_group);
            file.group = self.group;
        }
        if let crate::document::SourceLoadState::Loaded { complete, .. } = &mut file.source_state {
            *complete = !self.update.more;
        }
        if !self.append {
            for id in file.published_targets.drain(..) {
                if document
                    .hunk
                    .get(&id)
                    .is_some_and(|hunk| hunk.file == self.target)
                {
                    document.hunk.remove(&id);
                }
            }
        }
        file.published_targets.extend(
            self.hunk
                .keys()
                .filter(|id| !document.hunk.contains_key(*id))
                .cloned(),
        );
        document.hunk.extend(self.hunk);
        if self.update.snapshot.is_some() && file.source_statistics.is_some() {
            self.update.file_record = Some(file.semantic());
        }
        self.update
    }
}
