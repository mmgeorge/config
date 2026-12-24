use std::{
    collections::{HashMap, HashSet},
    sync::Arc,
};

use crate::error::{Context, Result, ensure};
use forge_diff::{
    DiffVisibility, RawDiff, RawHunkId, SourceComparison,
    cache::AnalysisHandle,
    edit::{EditDirection, EditSelection, HunkLineSelection},
};
use forge_syntax::{
    source::SourceSide,
    syntax::HighlightedSource,
    workers::{WorkBudget, WorkPriority},
};

use crate::{
    StatusInput, StatusLocation, StatusSection, StatusSelection, StatusService,
    document::{FileTarget, StatusDocument},
    mutation::IndexPreview,
    protocol::file_target,
};
use forge_buffer::{
    block::{TargetRange, TextPosition, TextRange},
    identity::{BlockId, DocumentRevision, TargetId},
};
use forge_git::snapshot::PathSnapshot;

use forge_diff_view::layout::EditTarget;

/// Select a displayed group, raw hunk, or changed line.
pub(crate) enum SelectionUnit {
    DisplayedHunk,
    Hunk,
    Line,
}

/// Per-hunk scopes prevent a raw selection from broadening another declaration's edits.
#[derive(Clone, Default)]
pub(crate) struct ChangeSelection {
    pub whole: bool,
    pub hunk: HashMap<RawHunkId, Option<HashSet<String>>>,
    line: HashMap<RawHunkId, HunkLineSelection>,
}

impl ChangeSelection {
    pub fn include(&mut self, raw: &[RawHunkId], declaration: Option<&str>) {
        for identity in raw {
            let scope = declaration.map(|identity| HashSet::from([identity.to_owned()]));
            match self.hunk.entry(*identity) {
                std::collections::hash_map::Entry::Vacant(entry) => {
                    entry.insert(scope);
                }
                std::collections::hash_map::Entry::Occupied(mut entry) => {
                    match (entry.get_mut(), scope) {
                        (Some(selected), Some(scope)) => selected.extend(scope),
                        (_, None) => {
                            entry.insert(None);
                        }
                        (None, Some(_)) => {}
                    }
                }
            }
        }
    }

    /// Select one published changed row from its raw hunk.
    pub fn include_line(&mut self, row: &EditTarget) {
        if let (Some(id), Some((old, new))) = (row.displaced, &row.replacement) {
            for line in old.clone() {
                self.line
                    .entry(id)
                    .or_default()
                    .include(SourceSide::Old, line);
            }
            for line in new.clone() {
                self.line
                    .entry(row.hunk)
                    .or_default()
                    .include(SourceSide::New, line);
            }
            return;
        }
        let selection = self.line.entry(row.hunk).or_default();
        if let Some((old, new)) = &row.replacement {
            selection.include_replacement(old.clone(), new.clone());
        } else {
            selection.include(row.coordinate.side, row.coordinate.line);
        }
    }

    /// Resolve collapsed extractions only for staging, after validating the
    /// displayed selection. Both edits were proved exclusive to the link.
    pub fn include_extractions(&mut self, source: &SelectedSource) {
        if self.whole || source.extractions.is_empty() {
            return;
        }
        let Some(analysis) = source.analysis.as_ref() else {
            return;
        };
        for edits in &source.extractions {
            if edits.iter().any(|id| self.hunk.contains_key(id)) {
                self.include(edits, None);
            } else if edits.iter().any(|id| self.line.contains_key(id)) {
                for hunk in analysis.hunks().iter().filter(|h| edits.contains(&h.id)) {
                    let selected = self.line.entry(hunk.id).or_default();
                    for line in hunk.old_lines.clone() {
                        selected.include(SourceSide::Old, line);
                    }
                    for line in hunk.new_lines.clone() {
                        selected.include(SourceSide::New, line);
                    }
                }
            }
        }
    }

    pub fn requires_comparison(&self, visibility: DiffVisibility) -> bool {
        if self.whole {
            return visibility == DiffVisibility::Public;
        }
        self.line.is_empty()
            && (visibility == DiffVisibility::Public || self.hunk.values().any(Option::is_some))
    }

    pub fn raw_ids(&self, analysis: &RawDiff) -> Vec<RawHunkId> {
        if self.whole {
            analysis.hunks().iter().map(|hunk| hunk.id).collect()
        } else {
            self.hunk.keys().copied().collect()
        }
    }

    pub fn capture(
        &self,
        analysis: &RawDiff,
        comparison: Option<&SourceComparison>,
        visibility: DiffVisibility,
        direction: EditDirection,
    ) -> Result<Option<EditSelection>> {
        if self.whole && visibility == DiffVisibility::All {
            return Ok(None);
        }
        if !self.whole && !self.line.is_empty() {
            return Ok(Some(EditSelection::capture_lines(
                analysis, &self.line, direction,
            )?));
        }
        let raw = self.raw_ids(analysis);
        if !self.requires_comparison(visibility) {
            return Ok(Some(EditSelection::capture(analysis, &raw, direction)?));
        }
        let comparison = comparison.context("selected source classification expired")?;
        let mut result: Option<EditSelection> = None;
        for identity in raw {
            let declaration = if self.whole {
                None
            } else {
                self.hunk[&identity]
                    .as_ref()
                    .map(|scope| scope.iter().map(String::as_str).collect::<Vec<_>>())
            };
            let captured = EditSelection::capture_scoped(
                analysis,
                &[identity],
                direction,
                comparison,
                declaration.as_deref(),
                visibility,
            )?;
            result = Some(match result {
                Some(previous) => previous.combine(captured)?,
                None => captured,
            });
        }
        if result.is_none() {
            result = Some(EditSelection::capture(analysis, &[], direction)?);
        }
        Ok(result)
    }
}

#[derive(Clone)]
pub(crate) struct SelectedSource {
    extractions: Vec<Vec<RawHunkId>>,
    pub(crate) path_snapshot: PathSnapshot,
    pub(crate) section: StatusSection,
    pub(crate) analysis: Option<AnalysisHandle>,
    pub(crate) comparison: Option<Arc<SourceComparison>>,
    pub(crate) old_syntax: Option<HighlightedSource>,
    pub(crate) new_syntax: Option<HighlightedSource>,
    pub(crate) prepared: Option<forge_git::snapshot::PreparedAnalysis>,
    pub(crate) index_preview: Option<Arc<IndexPreview>>,
    pub(crate) generation: u64,
    pub(crate) body_revision: Option<DocumentRevision>,
    pub(crate) block: HashMap<BlockId, Vec<TargetRange>>,
    pub(crate) row_group: Arc<HashMap<BlockId, TargetId>>,
    /// Canonical changed rows in the captured body revision.
    pub(crate) changed_row: Arc<HashMap<BlockId, EditTarget>>,
    pub(crate) hunk: Arc<HashMap<RawHunkId, TargetId>>,
    pub(crate) group: Vec<(crate::document::DisplayGroupTarget, Vec<RawHunkId>)>,
}

impl SelectedSource {
    pub(crate) async fn prepare_comparison(
        &mut self,
        service: &StatusService,
        repository: &Arc<forge_git::repository::RepositoryState>,
        whole: bool,
    ) -> Result<()> {
        if self.comparison.is_some() {
            return Ok(());
        }
        if self.analysis.is_none() {
            match crate::source::load_body(
                service,
                repository,
                &self.path_snapshot.change,
                self.section,
                self.prepared.as_ref(),
                self.index_preview.as_deref(),
            )
            .await
            {
                Ok(crate::source::LoadedBody::Summary(_)) if whole => return Ok(()),
                Ok(crate::source::LoadedBody::Summary(_)) => {
                    crate::error::bail!("binary files have no selectable lines")
                }
                Ok(crate::source::LoadedBody::Text(analysis, old, new, diagnostic)) => {
                    if let Some(diagnostic) = diagnostic {
                        crate::error::bail!(
                            "cannot classify a collapsed Public selection: {diagnostic}"
                        );
                    }
                    self.analysis = Some(analysis);
                    self.old_syntax = old;
                    self.new_syntax = new;
                }
                Err(error) if whole && error.source_unavailable() => {
                    return Ok(());
                }
                Err(error) => return Err(error),
            }
        }
        let analysis = self.analysis.clone().context("selected analysis expired")?;
        if let Some(language) =
            crate::source::diff_language(&self.path_snapshot.change.path, analysis.source())
        {
            for (source, syntax) in [
                (analysis.source().old(), &mut self.old_syntax),
                (analysis.source().new_side(), &mut self.new_syntax),
            ] {
                if syntax.is_none() {
                    *syntax = Some(HighlightedSource::scoped(
                        service
                            .syntax
                            .parse(forge_syntax::syntax::ParseRequest {
                                source: source.clone(),
                                language,
                                priority: WorkPriority::Foreground,
                                deadline: None,
                            })
                            .await
                            .map_err(|error| {
                                crate::error::rejected!(
                                    "selected source classification failed: {error:?}"
                                )
                            })?,
                    ));
                }
            }
        }
        let old = self.old_syntax.clone();
        let new = self.new_syntax.clone();
        let permit = service
            .syntax
            .pool()
            .reserve(
                WorkPriority::Foreground,
                WorkBudget::new(
                    analysis.retained_source_bytes() + analysis.retained_result_bytes(),
                    None,
                ),
            )
            .map_err(|error| {
                crate::error::rejected!(
                    "selected source classification admission failed: {error:?}"
                )
            })?;
        let ticket = permit.ticket();
        let (sender, receiver) = tokio::sync::oneshot::channel();
        permit.submit(move |_| {
            let result =
                SourceComparison::analyze(&analysis, old.as_ref(), new.as_ref()).map(Arc::new);
            let _ = sender.send(result);
        });
        let result = receiver
            .await
            .context("selected source classification worker ended");
        ticket.completed().await;
        self.comparison = Some(result??);
        Ok(())
    }

    pub(crate) fn capture(
        file: &FileTarget,
        hunk: &HashMap<TargetId, crate::document::HunkTarget>,
    ) -> Self {
        Self {
            path_snapshot: capture_path(file),
            section: file.section,
            analysis: file.source_state.analysis().cloned(),
            comparison: file
                .source_view
                .as_ref()
                .and_then(|view| view.comparison().cloned()),
            old_syntax: file.old_syntax.clone(),
            new_syntax: file.new_syntax.clone(),
            prepared: file.prepared.clone(),
            index_preview: file.index_preview.clone(),
            generation: file.generation,
            body_revision: file.body.as_ref().map(|body| body.revision()),
            block: file
                .body
                .as_ref()
                .map(|body| {
                    body.blocks(body.revision(), 0..body.block_count())
                        .expect("current body revision and range")
                        .map(|block| (block.id.clone(), block.metadata.target.clone()))
                        .collect()
                })
                .unwrap_or_default(),
            extractions: file
                .source_view
                .iter()
                .flat_map(|view| view.collapsed_extractions().map(|link| link.edits.clone()))
                .collect(),
            changed_row: Arc::clone(&file.changed_row),
            row_group: Arc::clone(&file.row_group),
            hunk: Arc::clone(&file.hunk),
            group: file
                .group
                .values()
                .filter_map(|group| {
                    hunk.get(&group.target)
                        .map(|hunk| (group.clone(), hunk.raw.clone()))
                })
                .collect(),
        }
    }
}

/// Capture the file and body identities visible at a Status revision.
#[derive(Clone)]
pub(crate) struct SelectionVersion {
    revision: DocumentRevision,
    /// IDs introduced after a partial before-image. None denotes a complete history entry.
    pub(crate) introduced: Option<Vec<u64>>,
    history_bytes: usize,
    /// Original sources and body targets keyed by file ID.
    pub(crate) file: HashMap<u64, SelectedSource>,
    target: HashMap<TargetId, (u64, Vec<RawHunkId>, Option<String>)>,
    /// Diff visibility at the captured revision.
    pub(crate) visibility: DiffVisibility,
}

impl SelectionVersion {
    /// Preserve the original whole-file selection across unrelated inventory updates.
    pub(crate) fn rebase_file_selection(
        &self,
        document: &StatusDocument,
        input: &StatusInput,
        selection: Option<&StatusSelection>,
    ) -> Result<StatusSelection> {
        let mut selected = HashMap::new();
        if let Some(selection) = selection {
            ensure!(
                !selection.target.is_empty(),
                "invalid status selection size"
            );
            for location in &selection.target {
                self.select(location, SelectionUnit::Hunk, &mut selected)?;
            }
        } else {
            self.select(&input.location, SelectionUnit::Hunk, &mut selected)?;
        }
        let mut target = Vec::with_capacity(selected.len());
        for (id, selection) in selected {
            ensure!(
                selection.whole,
                "selected hunk requires its original revision"
            );
            let original = &self.file[&id];
            let current = document
                .file
                .get(&file_target(id))
                .context("selected file disappeared during refresh")?;
            ensure!(
                original.section == current.section
                    && original.generation == current.generation
                    && original.path_snapshot == capture_path(current),
                "selected file changed during refresh"
            );
            target.push(StatusLocation::File { id });
        }
        target.sort_by_key(|location| match location {
            StatusLocation::File { id } => *id,
            _ => unreachable!("rebased selections contain only validated files"),
        });
        ensure!(!target.is_empty(), "selected status section is empty");
        Ok(StatusSelection { target })
    }

    fn retained_bytes(&self) -> usize {
        self.file
            .values()
            .map(|file| {
                512 + file.path_snapshot.change.path.retained_bytes()
                    + file.analysis.as_ref().map_or(0, |analysis| {
                        analysis.retained_source_bytes() + analysis.retained_result_bytes()
                    })
                    + file
                        .block
                        .values()
                        .map(|target| target.len() * 192)
                        .sum::<usize>()
                    + file.hunk.len() * 128
                    + (file.changed_row.len() + file.row_group.len()) * 128
                    + file
                        .group
                        .iter()
                        .map(|(_, raw)| 128 + raw.len() * 32)
                        .sum::<usize>()
            })
            .sum::<usize>()
            + self
                .target
                .values()
                .map(|(_, raw, declaration)| {
                    128 + raw.len() * 32 + declaration.as_ref().map_or(0, String::capacity)
                })
                .sum::<usize>()
    }
    pub(crate) fn capture(document: &StatusDocument) -> Self {
        Self::capture_files(document, document.file.values())
    }

    /// Capture selections for the file targets affected by a document change.
    pub(crate) fn capture_files<'a>(
        document: &StatusDocument,
        files: impl Iterator<Item = &'a FileTarget>,
    ) -> Self {
        let mut file_map = HashMap::with_capacity(files.size_hint().0);
        let mut target = HashMap::new();
        for file in files {
            file_map.insert(file.id, SelectedSource::capture(file, &document.hunk));
            for id in &file.published_targets {
                if let Some(hunk) = document.hunk.get(id) {
                    target.insert(
                        id.clone(),
                        (file.id, hunk.raw.clone(), hunk.declaration.clone()),
                    );
                }
            }
        }
        Self {
            revision: document.revision,
            introduced: None,
            history_bytes: 0,
            visibility: document.diff_view.committed().visibility,
            file: file_map,
            target,
        }
    }

    pub(crate) fn for_input(
        document: &StatusDocument,
        input: &StatusInput,
        selection: Option<&StatusSelection>,
    ) -> Self {
        let mut ids = HashSet::new();
        for location in selection.map_or(std::slice::from_ref(&input.location), |s| {
            s.target.as_slice()
        }) {
            match location {
                StatusLocation::File { id } | StatusLocation::Body { file: id, .. } => {
                    if let Some(file) = document.file.get(&file_target(*id)) {
                        ids.extend(document.path_targets(&file.record.path));
                    }
                }
                StatusLocation::Section { section } => {
                    let paths = document
                        .section_files(*section)
                        .map(|id| &document.file[id].record.path)
                        .collect();
                    ids.extend(document.affected_targets(&paths));
                }
                _ => {}
            }
        }
        Self::capture_files(document, ids.iter().map(|id| &document.file[id]))
    }

    pub(crate) fn historical(
        document: &StatusDocument,
        revision: DocumentRevision,
    ) -> Result<Self> {
        let index = document
            .history
            .iter()
            .rposition(|v| v.revision == revision)
            .context("selected status revision expired")?;
        if document.history[index].introduced.is_none() {
            return Ok(document.history[index].clone());
        }
        let mut current = Self::capture(document);
        for version in document.history.range(index..).rev() {
            if let Some(introduced) = &version.introduced {
                ensure!(
                    version.revision.next()? == current.revision,
                    "selected status revision expired"
                );
                let mut affected: HashSet<_> = introduced.iter().copied().collect();
                affected.extend(version.file.keys().copied());
                for id in &affected {
                    current.file.remove(id);
                }
                current
                    .target
                    .retain(|_, (file, _, _)| !affected.contains(file));
                current.file.extend(version.file.clone());
                current.target.extend(version.target.clone());
                current.revision = version.revision;
                current.visibility = version.visibility;
            } else {
                current = version.clone();
            }
        }
        Ok(current)
    }

    pub(crate) fn select(
        &self,
        location: &StatusLocation,
        unit: SelectionUnit,
        selected: &mut HashMap<u64, ChangeSelection>,
    ) -> Result<()> {
        match location {
            StatusLocation::File { id } => {
                ensure!(self.file.contains_key(id), "selected file expired");
                selected.entry(*id).or_default().whole = true;
            }
            StatusLocation::Section { section } => {
                for (id, file) in &self.file {
                    if file.section == *section
                        || (*section == StatusSection::Unstaged
                            && file.section == StatusSection::Untracked)
                    {
                        selected.entry(*id).or_default().whole = true;
                    }
                }
            }
            StatusLocation::Body {
                file,
                generation,
                revision,
                block,
                position,
                target,
            } => {
                let source = self.file.get(file).context("selected hunk file expired")?;
                ensure!(
                    source.generation == *generation
                        && source
                            .body_revision
                            .is_some_and(|current| *revision <= current),
                    "selected hunk body expired"
                );
                let targets = source
                    .block
                    .get(block)
                    .context("selected hunk block expired")?;
                let actual = if matches!(unit, SelectionUnit::DisplayedHunk)
                    && targets.is_empty()
                    && target.is_none()
                    && position.row == 0
                {
                    source.row_group.get(block)
                } else {
                    targets
                        .iter()
                        .find(|target| contains(target, *position))
                        .map(|target| &target.id)
                }
                .context("selected row has no action target")?;
                ensure!(
                    target.as_ref().is_none_or(|target| target == actual),
                    "selected hunk target differs from its row"
                );
                let (target_file, raw, declaration) = self
                    .target
                    .get(actual)
                    .context("selected row is not a hunk")?;
                ensure!(*target_file == *file, "selected hunk belongs to another file");
                if source
                    .analysis
                    .as_ref()
                    .is_some_and(|analysis| analysis.source().display_only())
                {
                    ensure!(
                        matches!(unit, SelectionUnit::DisplayedHunk),
                        "LFS text changes can only be selected as a whole file"
                    );
                    selected.entry(*file).or_default().whole = true;
                    return Ok(());
                }
                match unit {
                    SelectionUnit::DisplayedHunk if source.changed_row.contains_key(block) => {
                        let heading = source
                            .row_group
                            .get(block)
                            .context("displayed hunk expired")?;
                        let (parent, group, scope) = self
                            .target
                            .get(heading)
                            .context("displayed hunk target expired")?;
                        ensure!(
                            parent == file
                                && scope == declaration
                                && raw.iter().all(|id| group.contains(id)),
                            "selected row differs from its displayed hunk"
                        );
                        selected
                            .entry(*file)
                            .or_default()
                            .include(group, scope.as_deref());
                    }
                    SelectionUnit::DisplayedHunk | SelectionUnit::Hunk => selected
                        .entry(*file)
                        .or_default()
                        .include(raw, declaration.as_deref()),
                    SelectionUnit::Line => {
                        if let Some(row) = source.changed_row.get(block) {
                            ensure!(
                                position.row == 0 && raw.contains(&row.hunk),
                                "selected line differs from its raw hunk"
                            );
                            selected.entry(*file).or_default().include_line(row);
                        }
                    }
                }
            }
            _ => crate::error::bail!("selected status row has no changes"),
        }
        Ok(())
    }
}

/// Retain a selection before-image within the history budget.
pub(crate) fn remember(document: &mut StatusDocument, mut before: SelectionVersion) {
    if document
        .history
        .back()
        .is_some_and(|previous| previous.revision == before.revision)
    {
        document.history.pop_back();
    }
    before.history_bytes = before.retained_bytes()
        + before
            .introduced
            .as_ref()
            .map_or(0, |ids| ids.capacity() * size_of::<u64>());
    document.history.push_back(before);
    let mut retained: usize = document
        .history
        .iter()
        .map(|version| version.history_bytes)
        .sum();
    while document.history.len() > 64 || retained > 16 * 1024 * 1024 {
        let Some(retired) = document.history.pop_front() else {
            break;
        };
        retained = retained.saturating_sub(retired.history_bytes);
    }
}

pub(crate) fn capture_path(file: &FileTarget) -> PathSnapshot {
    PathSnapshot {
        change: file.record.clone(),
        worktree: file.stamp.clone(),
        origin: file.origin_stamp.clone(),
        analysis: Default::default(),
        worktree_count: None,
    }
}

/// Resolve and accept an input sequence against the displayed document.
pub(crate) fn validate_input(document: &mut StatusDocument, input: &StatusInput) -> Result<TargetId> {
    let target = resolve_input(document, input)?;
    document.input.insert(input.view.clone(), input.sequence);
    Ok(target)
}

fn resolve_input(document: &StatusDocument, input: &StatusInput) -> Result<TargetId> {
    resolve_position(document, input)?.context("status input position has no target")
}

/// Resolve an unconsumed input sequence against the displayed document.
pub(crate) fn resolve_position(
    document: &StatusDocument,
    input: &StatusInput,
) -> Result<Option<TargetId>> {
    document._admission.check()?;
    input.validate()?;
    ensure!(
        input.revision == document.revision,
        "status input uses a stale revision"
    );
    ensure!(
        input.sequence.0 > 0
            && document
                .input
                .get(&input.view)
                .is_none_or(|sequence| *sequence < input.sequence),
        "status input sequence was already accepted"
    );
    resolve_location(document, &input.location)
}

/// Resolve a file, section, or body position against the current document.
pub(crate) fn resolve_location(
    document: &StatusDocument,
    location: &StatusLocation,
) -> Result<Option<TargetId>> {
    match location {
        StatusLocation::Boundary { .. } => Ok(None),
        StatusLocation::File { id } => {
            let target = file_target(*id);
            ensure!(
                document.file.contains_key(&target),
                "status file disappeared"
            );
            Ok(Some(target))
        }
        StatusLocation::Section { section } => {
            ensure!(
                document.section_files(*section).next().is_some(),
                "status section disappeared"
            );
            Ok(Some(TargetId(format!("section:{section:?}"))))
        }
        StatusLocation::Context { role } => {
            let target = TargetId(format!("status:context:{role}"));
            ensure!(
                document
                    .context
                    .as_ref()
                    .is_some_and(|context| context.action(&target).is_some()),
                "context target disappeared"
            );
            Ok(Some(target))
        }
        StatusLocation::Body {
            file,
            generation,
            revision,
            block,
            position,
            target,
        } => {
            let file = document
                .file
                .get(&file_target(*file))
                .context("status body file disappeared")?;
            ensure!(
                file.generation == *generation,
                "status body generation changed"
            );
            let body = file.body.as_ref().context("status body is not loaded")?;
            ensure!(body.revision() == *revision, "status body revision changed");
            let block = body.block(block).context("status body block disappeared")?;
            TextRange {
                start: *position,
                end: *position,
            }
            .validate(&block.text)?;
            let resolved = block.target_at(*position);
            ensure!(
                target
                    .as_ref()
                    .is_none_or(|target| Some(target) == resolved),
                "status target does not match position"
            );
            Ok(resolved.cloned())
        }
    }
}

fn contains(target: &TargetRange, position: TextPosition) -> bool {
    let position = (position.row, position.column);
    (target.range.start.row, target.range.start.column) <= position
        && position < (target.range.end.row, target.range.end.column)
}
