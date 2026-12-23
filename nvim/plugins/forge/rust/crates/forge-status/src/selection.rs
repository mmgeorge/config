use std::{
    collections::{HashMap, HashSet},
    sync::Arc,
};

use crate::error::{Context, Result};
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

use crate::{StatusSection, StatusService, document::FileTarget, mutation::ProjectedIndex};
use forge_buffer::{
    block::TargetRange,
    identity::{BlockId, DocumentRevision, TargetId},
};
use forge_git::snapshot::ObservedPath;

use forge_diff_view::layout::EditTarget;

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
    pub(crate) observed: ObservedPath,
    pub(crate) section: StatusSection,
    pub(crate) analysis: Option<AnalysisHandle>,
    pub(crate) comparison: Option<Arc<SourceComparison>>,
    pub(crate) old_syntax: Option<HighlightedSource>,
    pub(crate) new_syntax: Option<HighlightedSource>,
    pub(crate) prepared: Option<forge_git::snapshot::PreparedAnalysis>,
    pub(crate) projected: Option<Arc<ProjectedIndex>>,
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
            match service
                .load(
                    repository,
                    &self.observed.change,
                    self.section,
                    self.prepared.as_ref(),
                    self.projected.as_deref(),
                )
                .await
            {
                Ok(crate::service::LoadedBody::Summary(_)) if whole => return Ok(()),
                Ok(crate::service::LoadedBody::Summary(_)) => {
                    crate::error::bail!("binary files have no selectable lines")
                }
                Ok(crate::service::LoadedBody::Text(analysis, old, new, diagnostic)) => {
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
            crate::source::diff_language(&self.observed.change.path, analysis.source())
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
            observed: observed(file),
            section: file.section,
            analysis: file.projection.analysis().cloned(),
            comparison: file
                .source_view
                .as_ref()
                .and_then(|view| view.comparison().cloned()),
            old_syntax: file.old_syntax.clone(),
            new_syntax: file.new_syntax.clone(),
            prepared: file.prepared.clone(),
            projected: file.projected.clone(),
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

pub(crate) fn observed(file: &FileTarget) -> ObservedPath {
    ObservedPath {
        change: file.record.clone(),
        worktree: file.stamp.clone(),
        origin: file.origin_stamp.clone(),
        analysis: Default::default(),
        worktree_count: None,
    }
}
