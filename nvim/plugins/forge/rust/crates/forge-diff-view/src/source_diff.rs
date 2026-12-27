//! Retained source presentations publish headings before demand-loaded implementation rows.

use crate::cursor::DisplayGap;
use crate::layout::EditTarget;
use std::{
    collections::{BTreeMap, BTreeSet, VecDeque},
    sync::Arc,
};

use forge_buffer::{
    ContractError,
    block::{
        BlockAnchor, BlockMetadata, BufferBlock, DeferredSection, DiffGap, FoldRange, GapExpansion,
        SourceAnchor, TextChunk, TextPosition,
    },
    identity::{BlockId, FoldId},
    text::BufferText,
};
use sha2::{Digest, Sha256};

use crate::blocks::{GapExtent, gap_block, number_width};
use crate::presentation::{DiffPresenter, PresentationOptions};
use crate::source_view::{DeclarationSignature, SourceViewCursor};
use crate::view::{DiffPresentation, DiffViewOptions};
use forge_diff::DiffVisibility;
use forge_diff::Extraction;
use forge_diff::LineComparison;
use forge_diff::cache::AnalysisHandle;
use forge_diff::{
    ChunkLimits, DisplayHunk, DisplayRow, DisplaySource, DisplayState, RowCoordinates,
};
use forge_diff::{SourceComparison, SourceDeclarationNode};
use forge_syntax::source::SourceSide;
use forge_syntax::syntax::HighlightedSource;

/// Anchor a hunk to each nonempty side of its file.
fn hunk_anchor(scope: &str, group: &DisplayHunk) -> SourceAnchor {
    SourceAnchor {
        scope: scope.to_owned(),
        before: (!group.old_lines.is_empty()).then(|| group.old_lines.clone()),
        after: (!group.new_lines.is_empty()).then(|| group.new_lines.clone()),
    }
}

/// Anchor a displayed row to the original half-open line ranges.
pub fn row_anchor(scope: &str, row: &DisplayRow) -> Option<SourceAnchor> {
    if row.is_gap() {
        return None;
    }
    Some(SourceAnchor {
        scope: scope.to_owned(),
        before: row
            .old_coordinate()
            .map(|coordinate| coordinate.line..coordinate.line + 1),
        after: row
            .new_coordinate()
            .map(|coordinate| coordinate.line..coordinate.line + 1),
    })
}

/// Consumers attach their own actions to exact source rows and semantic headings.
pub enum SourceDiffElement<'source> {
    Hunk(&'source DisplayHunk),
    Row(&'source DisplayRow),
    Declaration(&'source DeclarationSignature),
}

/// One exact comparison retains analysis across independent visibility and presentation controls.
/// Full/All creates no declaration inventory. Semantic headings and bodies have separate demand.
#[derive(Clone)]
pub struct SourceDiffView {
    diff: AnalysisHandle,
    inline_replacements: bool,
    old_syntax: Option<HighlightedSource>,
    new_syntax: Option<HighlightedSource>,
    comparison: Option<Arc<SourceComparison>>,
    options: DiffViewOptions,
    selection: Option<Arc<crate::source_filter::EditSelection>>,
    presentation: Arc<PresentationOptions>,
    full: Option<SourcePage>,
    section: Arc<Vec<SourceSection>>,
    published: usize,
    fallback: Option<SourcePage>,
    expanded: Arc<BTreeSet<String>>,
    collapsed: Arc<BTreeSet<String>>,
    expansion_quota: Arc<std::collections::BTreeMap<String, usize>>,
    gaps: Arc<BTreeMap<String, GapExtent>>,
    expanded_calls: Arc<BTreeSet<usize>>,
    split_lines: Arc<BTreeMap<usize, SplitBoundaries>>,
    semantic_prepared: bool,
    alternate: Option<SourceVisibilityCache>,
}

impl SourceDiffView {
    pub fn new(
        diff: AnalysisHandle,
        old_syntax: Option<HighlightedSource>,
        new_syntax: Option<HighlightedSource>,
        presentation: PresentationOptions,
    ) -> Self {
        Self::from_parts(diff, old_syntax, new_syntax, Arc::new(presentation), true)
    }

    /// Use the row returned by the cursor. Decorations and virtual text cannot add authority.
    pub fn source_edits(&self, row: &DisplayRow) -> Option<EditTarget> {
        let hunk = row.raw_id?;
        let coordinate = row.new_coordinate().or(row.old_coordinate())?;
        let replacement = if let Some(unit) = &row.comparison.structural {
            Some((unit.old.clone(), unit.new.clone()))
        } else {
            row.comparison
                .inline
                .as_ref()
                .and(row.comparison.counterpart)
                .map(|old| (old..old + 1, coordinate.line..coordinate.line + 1))
        };
        let displaced = replacement.as_ref().and_then(|(original, _)| {
            if original.is_empty() || coordinate.side != SourceSide::New {
                return None;
            }
            let edits = self.analysis().hunks();
            let index = edits.partition_point(|edit| edit.old_lines.end <= original.start);
            let old = edits.get(index)?;
            (old.id != hunk
                && old.old_lines.start <= original.start
                && original.end <= old.old_lines.end)
                .then_some(old.id)
        });
        Some(EditTarget {
            hunk,
            displaced,
            coordinate,
            replacement,
        })
    }

    /// Construct directly for target view options without building a throwaway default cursor.
    pub fn for_options(
        diff: AnalysisHandle,
        old_syntax: Option<HighlightedSource>,
        new_syntax: Option<HighlightedSource>,
        presentation: PresentationOptions,
        options: DiffViewOptions,
        inline_replacements: bool,
    ) -> Result<Self, ContractError> {
        let mut view = Self::from_parts(
            diff,
            old_syntax,
            new_syntax,
            Arc::new(presentation),
            options == DiffViewOptions::default(),
        );
        if inline_replacements {
            view = view.with_inline_replacements();
        }
        if options != DiffViewOptions::default() {
            view.configure(options)?;
        }
        Ok(view)
    }

    fn from_parts(
        diff: AnalysisHandle,
        old_syntax: Option<HighlightedSource>,
        new_syntax: Option<HighlightedSource>,
        presentation: Arc<PresentationOptions>,
        build_default_full: bool,
    ) -> Self {
        Self {
            // Syntax context depends on which method moves survive inline matching.
            full: (build_default_full && old_syntax.is_none() && new_syntax.is_none())
                .then(|| SourcePage::new(SourceViewCursor::full(diff.clone(), None, None))),
            diff,
            inline_replacements: false,
            expanded_calls: Default::default(),
            split_lines: Default::default(),
            old_syntax,
            new_syntax,
            comparison: None,
            options: DiffViewOptions::default(),
            selection: None,
            presentation,
            section: Default::default(),
            published: 0,
            fallback: None,
            expanded: Default::default(),
            collapsed: Default::default(),
            expansion_quota: Default::default(),
            gaps: Default::default(),
            semantic_prepared: false,
            alternate: None,
        }
    }

    fn ensure_full(&mut self) -> &mut SourcePage {
        if self.full.is_none() {
            let cursor = SourceViewCursor::full(self.diff.clone(), None, None);
            self.full = Some(self.full_page(cursor));
        }
        self.full.as_mut().expect("prepared full page")
    }

    fn full_page(&self, mut cursor: SourceViewCursor) -> SourcePage {
        if self.inline_replacements
            && self.options.tree_sitter_diff
            && self.options.visibility == DiffVisibility::All
        {
            cursor =
                cursor.without_method_moves(self.old_syntax.as_ref(), self.new_syntax.as_ref());
        }
        SourcePage::new(cursor.with_context(
            [self.old_syntax.clone(), self.new_syntax.clone()],
            self.options.compact_context,
            self.selection.clone(),
        ))
    }

    /// Combine changes when actions can address both sides at once.
    pub fn with_inline_replacements(mut self) -> Self {
        self.inline_replacements = true;
        self
    }

    /// Prepare a successor without changing the current view or reacquiring source.
    /// Call on an analysis worker. The document owner validates its request before publication.
    pub fn reconfigure(&self, options: DiffViewOptions) -> Result<Self, ContractError> {
        self.clone().into_reconfigured(options)
    }

    /// Prepare a successor by consuming a candidate held by the analysis worker.
    /// If preparation fails, the candidate is discarded.
    pub fn into_reconfigured(mut self, options: DiffViewOptions) -> Result<Self, ContractError> {
        self.configure(options)?;
        Ok(self)
    }

    /// Change options on a disposable candidate. Discard it if any step fails.
    pub fn configure(&mut self, options: DiffViewOptions) -> Result<(), ContractError> {
        let phase = self.diff.profile().measure("view.visibility");
        let result = self.apply_options(options);
        phase.finish(
            if result.is_ok() {
                forge_syntax::profile::Outcome::Completed
            } else {
                forge_syntax::profile::Outcome::Failed
            },
            self.diff.hunks().len(),
            0,
        );
        result
    }

    fn apply_options(&mut self, options: DiffViewOptions) -> Result<(), ContractError> {
        if options == self.options {
            return Ok(());
        }
        // A different matcher or visibility scope can pair the same line differently.
        self.split_lines = Default::default();
        let previous_visibility = self.options.visibility;
        if options.compact_context != self.options.compact_context
            || options.tree_sitter_diff != self.options.tree_sitter_diff
            || options.hide_rename_references != self.options.hide_rename_references
            || options.filters != self.options.filters
            || options.filters.is_some() && self.options.visibility != options.visibility
        {
            self.expansion_quota = self.expansion_state().declaration;
            self.full = None;
            self.section = Default::default();
            self.published = 0;
            self.fallback = None;
            self.alternate = None;
            self.semantic_prepared = false;
        }
        if options.visibility != previous_visibility {
            let cached = self.alternate.take();
            self.alternate = Some(SourceVisibilityCache {
                full: self.full.take(),
                section: std::mem::take(&mut self.section),
                published: self.published,
                fallback: self.fallback.take(),
                semantic_prepared: self.semantic_prepared,
            });
            self.published = 0;
            self.semantic_prepared = false;
            if let Some(cached) = cached {
                self.full = cached.full;
                self.section = cached.section;
                self.published = cached.published;
                self.fallback = cached.fallback;
                self.semantic_prepared = cached.semantic_prepared;
            }
        }
        self.selection = options
            .filters
            .filter(|f| f.active() || f.imports)
            .map(|filters| {
                filters.selection(
                    &self.diff,
                    self.old_syntax.as_ref(),
                    self.new_syntax.as_ref(),
                    options,
                )
            })
            .transpose()
            .map_err(|_| ContractError("source filter comparison is inconsistent"))?
            .map(Arc::new);
        self.options = options;
        let mut prepared_semantic = false;
        let needs_comparison = options.visibility == DiffVisibility::Public
            || options.presentation == DiffPresentation::Semantic
            || options.compact_context;
        if needs_comparison {
            if self.comparison.is_none() {
                self.comparison = Some(Arc::new(
                    SourceComparison::analyze(
                        &self.diff,
                        self.old_syntax.as_ref(),
                        self.new_syntax.as_ref(),
                    )
                    .map_err(|_| ContractError("semantic analysis belongs to another source"))?,
                ));
            }
            let comparison = self.comparison.as_ref().expect("prepared comparison");
            if options.presentation == DiffPresentation::Semantic && !self.semantic_prepared {
                self.section = Arc::new(
                    comparison
                        .declaration_tree(options.visibility)
                        .into_iter()
                        .filter(|node| {
                            self.selection
                                .as_ref()
                                .is_none_or(|edits| edits.touches(comparison, node.change))
                        })
                        .map(|node| SourceSection {
                            node,
                            signature: None,
                            page: None,
                        })
                        .collect(),
                );
                self.semantic_prepared = true;
                prepared_semantic = true;
            }
        }
        if self.full.is_none() {
            let cursor = if needs_comparison {
                SourceViewCursor::new(
                    self.diff.clone(),
                    self.comparison.clone().expect("prepared comparison"),
                    None,
                    options.visibility,
                )
                .map_err(|_| ContractError("filtered source cursor is inconsistent"))?
            } else {
                SourceViewCursor::full(self.diff.clone(), None, None)
            };
            self.full = Some(self.full_page(cursor));
        }
        if options.visibility == DiffVisibility::Public
            && (previous_visibility == DiffVisibility::All || prepared_semantic)
            && !self.section.is_empty()
        {
            let page = self
                .alternate
                .iter()
                .flat_map(|cache| cache.section.iter())
                .filter_map(|section| {
                    section
                        .page
                        .as_ref()
                        .map(|page| (section.node.change, page))
                })
                .collect::<std::collections::HashMap<_, _>>();
            let comparison = self.comparison.as_ref().expect("filtered comparison");
            let mut prepared = Vec::new();
            for (index, section) in self.section.iter().enumerate() {
                if let Some(page) = page.get(&section.node.change) {
                    let mut filtered = (*page).clone();
                    filtered.cursor = filtered
                        .cursor
                        .with_visibility(options.visibility)
                        .map_err(|_| {
                            ContractError("filtered declaration cursor is inconsistent")
                        })?;
                    filtered.retain_visible(comparison, options.visibility);
                    if section.page.as_ref().is_none_or(|page| {
                        filtered.row.len() > page.row.len() || !filtered.more && page.more
                    }) {
                        prepared.push((index, filtered));
                    }
                }
            }
            if !prepared.is_empty() {
                let section = Arc::make_mut(&mut self.section);
                for (index, page) in prepared {
                    section[index].page = Some(page);
                }
            }
        }
        Ok(())
    }

    pub fn options(&self) -> DiffViewOptions {
        self.options
    }

    pub fn analysis(&self) -> &AnalysisHandle {
        &self.diff
    }

    /// Identify the file or excerpt and its exact source pair for navigation.
    /// Presentation changes share this scope. Source replacement invalidates its coordinates.
    pub fn navigation_scope(&self, prefix: &str) -> String {
        let mut hash = Sha256::new();
        hash.update(prefix.as_bytes());
        for source in [self.diff.source().old(), self.diff.source().new_side()] {
            let identity = source.identity();
            hash.update(identity.content_hash);
            hash.update(format!("{:?}", identity.representation).as_bytes());
        }
        format!("{:x}", hash.finalize())
    }

    /// Replace source analysis while retaining named expansion choices and discarding old rows.
    pub fn replace_source(
        &self,
        diff: AnalysisHandle,
        old: Option<HighlightedSource>,
        new: Option<HighlightedSource>,
    ) -> Self {
        let mut next = Self::from_parts(diff, old, new, Arc::clone(&self.presentation), true);
        if self.inline_replacements {
            next = next.with_inline_replacements();
        }
        next.restore_expansion(self.expansion_state());
        next
    }

    /// Capture expansion choices without retaining old source cursors or formatted bodies.
    pub fn expansion_state(&self) -> SourceExpansionState {
        let mut declaration = self
            .expanded
            .iter()
            .map(|identity| {
                (
                    identity.clone(),
                    self.expansion_quota.get(identity).copied().unwrap_or(0),
                )
            })
            .collect::<std::collections::BTreeMap<_, _>>();
        for section in self
            .section
            .iter()
            .chain(self.alternate.iter().flat_map(|cache| cache.section.iter()))
        {
            if let Some(signature) = &section.signature
                && let Some(quota) = declaration.get_mut(&signature.identity)
            {
                *quota = (*quota).max(section.page.as_ref().map_or(0, |page| page.row.len()));
            }
        }
        SourceExpansionState {
            collapsed: self.collapsed.clone(),
            declaration: Arc::new(declaration),
            expanded_calls: self.expanded_calls.clone(),
            split_lines: self.split_lines.clone(),
            source: (!self.gaps.is_empty()
                || !self.expanded_calls.is_empty()
                || !self.split_lines.is_empty())
            .then(|| self.navigation_scope("")),
            gaps: self.gaps.clone(),
        }
    }

    /// Restore named intent and demand each retained body quota when its signature is published.
    pub fn restore_expansion(&mut self, state: SourceExpansionState) {
        self.collapsed = state.collapsed;
        self.expanded = Arc::new(state.declaration.keys().cloned().collect());
        self.expansion_quota = state.declaration;
        self.gaps = if state
            .source
            .is_some_and(|source| source == self.navigation_scope(""))
        {
            self.expanded_calls = state.expanded_calls;
            self.split_lines = state.split_lines;
            state.gaps
        } else {
            Default::default()
        };
    }

    /// Expand only a control present in the current, unfolded comparison.
    /// Source rows, declaration quotas and page boundaries stay unchanged.
    pub fn expand_gap(&mut self, request: &GapExpansion) -> Result<(), ContractError> {
        let (gap, mut extent) = self
            .active_pages()
            .flat_map(|page| page.gaps.values().map(move |interval| (page, interval)))
            .filter(|(_, interval)| interval.old_lines().len() > 1)
            .map(|(page, interval)| self.control(page, interval))
            .find(|(gap, _)| gap.id == request.id)
            .ok_or(ContractError("diff gap is no longer visible"))?;
        extent.expand(&gap, request)?;
        Arc::make_mut(&mut self.gaps).insert(gap.id, extent);
        Ok(())
    }

    fn active_pages(&self) -> impl Iterator<Item = &SourcePage> {
        let full = self.options.presentation == DiffPresentation::Full;
        self.full
            .iter()
            .filter(move |_| full)
            .chain(
                self.section[..self.published]
                    .iter()
                    .filter_map(move |section| {
                        let signature = section.signature.as_ref()?;
                        if full || !self.expanded.contains(&signature.identity) {
                            return None;
                        }
                        section.page.as_ref()
                    }),
            )
            .chain(self.fallback.iter().filter(move |_| !full))
    }

    fn control(&self, page: &SourcePage, interval: &DisplayGap) -> (DiffGap, GapExtent) {
        let id = format!(
            "{}:{:?}:{:?}:{:?}:{:?}:{:?}",
            self.navigation_scope(if self.options.compact_context {
                "compact"
            } else {
                ""
            }),
            self.options.visibility,
            self.options.presentation,
            page.cursor.declaration(),
            interval.old_lines(),
            interval.new_lines()
        );
        let extent = self.gaps.get(&id).copied().unwrap_or_default();
        let remaining = interval.old_lines().len() - extent.up - extent.down;
        (
            DiffGap {
                row: 0,
                id,
                remaining,
                up: interval.up(),
                down: interval.down(),
            },
            extent,
        )
    }

    /// Read canonical Full groups without demanding source rows or semantic declarations.
    pub fn full_groups(&self) -> impl Iterator<Item = &DisplayHunk> {
        self.full
            .iter()
            .flat_map(|page| (0..).map_while(move |index| page.cursor.group(index)))
    }

    /// Count retained source rows in the active presentation, excluding generated hunk headings.
    pub fn retained_source_rows(&self) -> usize {
        if self.options.presentation == DiffPresentation::Full {
            return self.full.as_ref().map_or(0, |page| page.row.len());
        }
        self.section[..self.published]
            .iter()
            .map(|section| {
                let signature = section.signature.as_ref().expect("published declaration");
                signature.text.lines().count()
                    + if self.expanded.contains(&signature.identity) {
                        section.page.as_ref().map_or(0, |page| page.row.len())
                    } else {
                        0
                    }
            })
            .sum::<usize>()
            + self.fallback.as_ref().map_or(0, |page| page.row.len())
    }

    pub fn comparison(&self) -> Option<&Arc<SourceComparison>> {
        self.comparison.as_ref()
    }

    /// Resolve a published declaration to canonical edit regions without reading its body.
    pub fn declaration_hunks(
        &self,
        identity: &str,
    ) -> Result<Vec<forge_diff::RawHunkId>, ContractError> {
        let comparison = self
            .comparison
            .as_ref()
            .ok_or(ContractError("semantic comparison is missing"))?;
        let section = self.section[..self.published]
            .iter()
            .find(|section| {
                section
                    .signature
                    .as_ref()
                    .is_some_and(|signature| signature.identity == identity)
            })
            .ok_or(ContractError("semantic declaration is no longer published"))?;
        let change = &comparison.change[section.node.change];
        let mut region = Vec::new();
        for (inventory, index, old) in [
            (&comparison.before, change.before, true),
            (&comparison.after, change.after, false),
        ] {
            if let Some(index) = index {
                region.extend(forge_diff::intersecting_edits(
                    &self.diff,
                    &inventory.declaration[index].source_bytes,
                    old,
                ));
            }
        }
        region.sort_unstable();
        region.dedup();
        Ok(region
            .into_iter()
            .map(|index| self.diff.hunks()[index].id)
            .collect())
    }

    pub fn materialized(&self) -> bool {
        match self.options.presentation {
            DiffPresentation::Full => self.full.as_ref().is_some_and(|page| page.demanded),
            DiffPresentation::Semantic => self.published > 0 || self.fallback.is_some(),
        }
    }

    /// Report document continuation independently of a selected declaration's body continuation.
    pub fn more(&self) -> bool {
        if self.options.presentation == DiffPresentation::Full {
            return self.full.as_ref().is_none_or(|page| page.more);
        }
        self.published < self.section.len() || self.fallback.as_ref().is_none_or(|page| page.more)
    }

    pub fn prepare(
        &mut self,
        limits: forge_diff::ChunkLimits,
    ) -> Result<PreparedExtent, ContractError> {
        let start = self.append_start();
        self.demand(limits)?;
        Ok(PreparedExtent {
            start,
            more: self.more(),
        })
    }

    /// Advance one bounded source batch, sharing its budget with semantic signatures.
    /// An empty filtered batch can retain continuation. No total-content limit is imposed.
    pub fn demand(&mut self, mut limits: ChunkLimits) -> Result<(), ContractError> {
        if self.options.presentation == DiffPresentation::Full {
            let inline_replacements = self.inline_replacements;
            let options = self.options;
            let page = self.ensure_full();
            if inline_replacements {
                page.cursor
                    .enable_inline_replacements(options.tree_sitter_diff);
                if options.tree_sitter_diff
                    && options.hide_rename_references
                    && options.visibility == DiffVisibility::All
                {
                    page.cursor.hide_rename_references();
                }
            }
            page.demand(limits);
            return Ok(());
        }
        let comparison = self.comparison.as_ref().expect("semantic comparison");
        if self.published < self.section.len() {
            let sections = Arc::make_mut(&mut self.section);
            let mut rows = 0;
            let mut bytes = 0;
            while self.published < sections.len() {
                let section = &mut sections[self.published];
                let mut signature = DeclarationSignature::new(comparison, section.node.change)
                    .map_err(|_| ContractError("semantic declaration is missing"))?;
                if self.options.filters.is_some_and(|filters| filters.comments) {
                    let syntax = match signature.origin.side {
                        SourceSide::Old => self.old_syntax.as_ref(),
                        SourceSide::New => self.new_syntax.as_ref(),
                    };
                    if let Some(syntax) = syntax {
                        signature.omit_leading_comments(syntax);
                    }
                }
                let count = signature.text.lines().count();
                if rows > 0
                    && (rows + count > limits.rows
                        || bytes + signature.text.len() > limits.text_bytes)
                {
                    break;
                }
                rows += count;
                bytes += signature.text.len();
                if signature.initially_open && !self.collapsed.contains(&signature.identity) {
                    Arc::make_mut(&mut self.expanded).insert(signature.identity.clone());
                }
                if self.expanded.contains(&signature.identity) && section.page.is_none() {
                    let mut page = SourcePage::new(
                        SourceViewCursor::new(
                            self.diff.clone(),
                            comparison.clone(),
                            Some(section.node.change),
                            self.options.visibility,
                        )
                        .map_err(|_| ContractError("declaration source cursor is inconsistent"))?
                        .with_context(
                            [self.old_syntax.clone(), self.new_syntax.clone()],
                            signature.field_comment_changed || self.options.compact_context,
                            self.selection.clone(),
                        ),
                    );
                    if self.inline_replacements {
                        page.cursor
                            .enable_inline_replacements(self.options.tree_sitter_diff);
                    }
                    page.demand(limits);
                    let quota = self
                        .expansion_quota
                        .get(&signature.identity)
                        .copied()
                        .unwrap_or(0);
                    while page.more && page.row.len() < quota {
                        page.demand(limits);
                    }
                    section.page = Some(page);
                }
                section.signature = Some(Arc::new(signature));
                self.published += 1;
                if rows >= limits.rows || bytes >= limits.text_bytes {
                    break;
                }
            }
            if self.published < sections.len() || rows >= limits.rows || bytes >= limits.text_bytes
            {
                return Ok(());
            }
            limits.rows -= rows;
            limits.text_bytes -= bytes;
        }
        if self.fallback.is_none() {
            self.fallback = Some(SourcePage::new(
                SourceViewCursor::unclassified(
                    self.diff.clone(),
                    comparison.clone(),
                    self.options.visibility,
                )
                .map_err(|_| ContractError("unclassified source cursor is inconsistent"))?
                .with_optional_line_context(
                    self.options.compact_context,
                    [self.old_syntax.clone(), self.new_syntax.clone()],
                    self.selection.clone(),
                ),
            ));
        }
        let page = self.fallback.as_mut().expect("initialized fallback");
        if self.inline_replacements {
            page.cursor
                .enable_inline_replacements(self.options.tree_sitter_diff);
        }
        page.demand(limits);
        Ok(())
    }

    /// Set a declaration's shared expansion intent and render at most one body page when open.
    /// Reopen a declaration at its cached page, or extend an already open body by one batch.
    pub fn declaration(
        &mut self,
        identity: &str,
        expanded: bool,
        limits: ChunkLimits,
    ) -> Result<(), ContractError> {
        if self.options.presentation != DiffPresentation::Semantic {
            return Err(ContractError("semantic presentation is not active"));
        }
        let comparison = self
            .comparison
            .as_ref()
            .ok_or(ContractError("semantic presentation is not active"))?;
        let index = self.section[..self.published]
            .iter()
            .position(|section| {
                section
                    .signature
                    .as_ref()
                    .is_some_and(|signature| signature.identity == identity)
            })
            .ok_or(ContractError("semantic declaration is no longer published"))?;
        if !expanded {
            Arc::make_mut(&mut self.collapsed).insert(identity.to_owned());
            Arc::make_mut(&mut self.expanded).remove(identity);
            return Ok(());
        }
        let continuing = self.expanded.contains(identity);
        if self.section[index]
            .page
            .as_ref()
            .is_none_or(|page| page.more)
        {
            if limits.rows == 0 || limits.text_bytes == 0 || limits.decorations == 0 {
                return Err(ContractError(
                    "declaration expansion requires a nonzero page budget",
                ));
            }
            let section = &mut Arc::make_mut(&mut self.section)[index];
            if section.page.is_none() {
                section.page = Some(SourcePage::new(
                    SourceViewCursor::new(
                        self.diff.clone(),
                        comparison.clone(),
                        Some(section.node.change),
                        self.options.visibility,
                    )
                    .map_err(|_| ContractError("declaration source cursor is inconsistent"))?
                    .with_context(
                        [self.old_syntax.clone(), self.new_syntax.clone()],
                        self.options.compact_context,
                        self.selection.clone(),
                    ),
                ));
            }
            let page = section.page.as_mut().expect("initialized declaration body");
            if self.inline_replacements {
                page.cursor
                    .enable_inline_replacements(self.options.tree_sitter_diff);
            }
            while page.more {
                page.demand(limits);
            }
        }
        if !continuing {
            Arc::make_mut(&mut self.collapsed).remove(identity);
            Arc::make_mut(&mut self.expanded).insert(identity.to_owned());
        }
        Ok(())
    }

    /// Render retained rows while the consumer supplies source-specific navigation and mutations.
    /// Collapsed bodies format no source rows. Heading identities survive presentation toggles.
    pub fn render(
        &self,
        prefix: &str,
        mut decorate: impl FnMut(SourceDiffElement<'_>, &mut BufferBlock) -> Result<(), ContractError>,
    ) -> Result<Vec<BufferBlock>, ContractError> {
        if self.options.presentation == DiffPresentation::Full {
            let mut block = match self.full.as_ref() {
                Some(page) => self.render_page(prefix, page, 0, None, &mut decorate)?,
                None => Vec::new(),
            };
            if block.is_empty() && !self.more() {
                block.push(BufferBlock {
                    id: BlockId(format!("{prefix}:empty")),
                    text: BufferText::from_rows([self.empty_full_message()])?,
                    metadata: BlockMetadata::default(),
                });
            }
            return Ok(block);
        }
        let navigation_scope = self.navigation_scope(prefix);
        let presenter = DiffPresenter::new(self.presentation.as_ref().clone())
            .hide_delimiter_changes(self.options.hide_delimiter_changes);
        let mut block = Vec::new();
        let mut open = Vec::<(usize, usize, FoldId)>::new();
        let fallback = self
            .fallback
            .as_ref()
            .map(|page| self.render_page(prefix, page, 0, None, &mut decorate))
            .transpose()?
            .unwrap_or_default();
        if self.section.is_empty()
            && !fallback.is_empty()
            && self.options.visibility == DiffVisibility::Public
        {
            block.push(BufferBlock {
                id: BlockId(format!("{prefix}:unclassified")),
                text: BufferText::from_rows(["Unclassified source changes"])?,
                metadata: BlockMetadata::default(),
            });
        }
        let mut rows = vec![OutlineRows::new(fallback)];
        for (index, section) in self.section[..self.published].iter().enumerate() {
            while open.last().is_some_and(|(index, _, _)| {
                Some(self.section[*index].node.change) != section.node.parent
            }) {
                rows.pop()
                    .expect("open declaration rows")
                    .finish(&mut block, &self.diff)?;
                let closed = open.pop().expect("open declaration");
                self.close_section(&mut block, closed)?;
            }
            let signature = section.signature.as_ref().expect("published signature");
            let id = FoldId(format!(
                "{prefix}:declaration:{:x}",
                Sha256::digest(signature.identity.as_bytes())
            ));
            let mut collapsed;
            let signature = if self.expanded.contains(&signature.identity) {
                signature.as_ref()
            } else {
                collapsed = signature.as_ref().clone();
                let text = collapsed
                    .text
                    .trim_end_matches('{')
                    .trim_end()
                    .trim_end_matches('=')
                    .trim_end();
                let syntax = match collapsed.origin.side {
                    SourceSide::Old => self.old_syntax.as_ref(),
                    SourceSide::New => self.new_syntax.as_ref(),
                };
                let outline = syntax.map(|s| s.outline());
                collapsed.text = if let Some(suffix) =
                    outline.as_ref().and_then(|o| o.signature_suffix.as_deref())
                {
                    format!("{}{suffix}", text.trim_end_matches(suffix))
                } else {
                    text.to_owned()
                };
                &collapsed
            };
            let comparison = self
                .comparison
                .as_ref()
                .expect("prepared semantic comparison");
            let change = &comparison.change[section.node.change];
            let original = change.before.map(|index| {
                let declaration = &comparison.before.declaration[index];
                declaration.start_line - 1..declaration.end_line
            });
            let mut heading = presenter.declaration_signature(
                BlockId(id.0.clone()),
                signature,
                crate::presentation::SignatureContext {
                    diff: &self.diff,
                    syntax: match signature.origin.side {
                        SourceSide::Old => self.old_syntax.as_ref(),
                        SourceSide::New => self.new_syntax.as_ref(),
                    },
                    original: original.as_ref(),
                    selection: self.selection.as_deref(),
                    options: self.options,
                    inline: self.inline_replacements,
                },
            )?;
            heading.metadata.content_node = Some(id.clone());
            heading.metadata.source_anchor = Some(SourceAnchor {
                scope: navigation_scope.clone(),
                before: original,
                after: change.after.map(|index| {
                    let declaration = &comparison.after.declaration[index];
                    declaration.start_line - 1..declaration.end_line
                }),
            });
            heading.metadata.type_row =
                self.is_type_row(signature.origin.side, signature.origin.line);
            let anchor = heading
                .metadata
                .source_anchor
                .as_ref()
                .expect("declaration extent");
            let (old, new) = match (&anchor.before, &anchor.after) {
                (Some(old), Some(new)) => (old.clone(), new.clone()),
                (None, Some(new)) => {
                    let old = self.diff.opposite_line(new.start, SourceSide::New);
                    (old..old, new.clone())
                }
                (Some(old), None) => {
                    let new = self.diff.opposite_line(old.start, SourceSide::Old);
                    (old.clone(), new..new)
                }
                (None, None) => return Err(ContractError("declaration has no source extent")),
            };
            let surrounding = rows.last_mut().expect("outline scope");
            surrounding
                .take(old.start, new.start)
                .finish(&mut block, &self.diff)?;
            // A real blank source line can also supply the separator. Keep its
            // coordinates and edit identity, but don't paint the outline's padding.
            if let Some(last) = block.last_mut()
                && last.text.row_count() == 1
                && last.text.row(0).is_some_and(|text| text.trim().is_empty())
                && last.metadata.source_anchor.as_ref().is_some_and(|anchor| {
                    anchor
                        .after
                        .as_ref()
                        .is_some_and(|range| range.end == new.start)
                        || anchor
                            .before
                            .as_ref()
                            .is_some_and(|range| range.end == old.start)
                })
            {
                last.metadata.gutter.clear();
                last.metadata.visible_decoration.clear();
                last.metadata.decoration.clear();
            }
            let (source, token) = if let Some(next) = change.after {
                (
                    comparison.source.new_side(),
                    comparison.after.declaration[next].source_bytes.start,
                )
            } else {
                (
                    comparison.source.old(),
                    comparison.before.declaration[change.before.expect("old declaration")]
                        .source_bytes
                        .start,
                )
            };
            if block.last().is_some_and(|last| {
                last.id.0.ends_with(":end")
                    || last
                        .text
                        .wire_rows()
                        .last()
                        .is_some_and(|line| !line.trim().is_empty())
            }) && (block.last().is_some_and(|last| last.id.0.ends_with(":end"))
                && signature.origin.line + 1
                    < signature.new_line.or(signature.old_line).unwrap_or(0)
                || source.text()[..token]
                    .rsplit_once('\n')
                    .is_some_and(|(preceding, _)| {
                        preceding
                            .rsplit('\n')
                            .next()
                            .is_some_and(|line| line.trim().is_empty())
                    }))
            {
                block.push(BufferBlock {
                    id: BlockId(format!("{}:spacing", id.0)),
                    text: BufferText::from_rows([""])?,
                    metadata: Default::default(),
                });
            }
            let inherited = surrounding.take(old.end, new.end);
            heading.metadata.section.push(DeferredSection {
                id: id.clone(),
                revision: 0,
                open: self.expanded.contains(&signature.identity),
                more: section.page.as_ref().is_none_or(|page| page.more),
            });
            decorate(SourceDiffElement::Declaration(signature), &mut heading)?;
            let opening = block.len();
            block.push(heading);
            let mut body = OutlineRows::default();
            if self.expanded.contains(&signature.identity)
                && let Some(page) = &section.page
            {
                // When the source page starts with the declaration itself, its first
                // real diff row owns the fold. A synthetic signature would repeat it.
                let mut first = true;
                let mut source_heading = false;
                let mut rendered =
                    self.render_page(prefix, page, 0, Some(&id), &mut |element, row| {
                        if first {
                            first = false;
                            if let Some(anchor) = &row.metadata.source_anchor {
                                source_heading = anchor.before.as_ref().is_some_and(|range| {
                                    change.before.is_some() && range.start == old.start
                                }) || anchor.after.as_ref().is_some_and(|range| {
                                    change.after.is_some() && range.start == new.start
                                });
                            }
                            if source_heading {
                                row.id = BlockId(id.0.clone());
                                row.metadata
                                    .section
                                    .clone_from(&block[opening].metadata.section);
                            }
                        }
                        decorate(element, row)
                    })?;
                if source_heading {
                    block[opening] = rendered.remove(0);
                } else {
                    // A context row already printed in the multiline heading must not
                    // repeat as the first line of the expanded class or method body.
                    let start = signature.origin.line;
                    let end = start + signature.text.lines().count();
                    rendered.retain(|row| {
                        !row.metadata.source_anchor.as_ref().is_some_and(|anchor| {
                            anchor.before.is_some()
                                && anchor.after.as_ref().is_some_and(|range| {
                                    signature.origin.side == SourceSide::New
                                        && (start..end).contains(&range.start)
                                        && signature.text.lines().nth(range.start - start)
                                            == row.text.row(0)
                                })
                        })
                    });
                }
                body = OutlineRows::new(rendered);
                body.merge(inherited);
                if page.more {
                    let mut continuation = BufferBlock {
                        id: BlockId(format!("{}:more", id.0)),
                        text: BufferText::from_rows(["Additional source rows are available"])?,
                        metadata: BlockMetadata {
                            content_node: Some(id.clone()),
                            ..Default::default()
                        },
                    };
                    decorate(SourceDiffElement::Declaration(signature), &mut continuation)?;
                    body.after.push_back((usize::MAX, continuation));
                }
            }
            rows.push(body);
            open.push((index, opening, id));
        }
        while let Some(section) = open.pop() {
            rows.pop()
                .expect("open declaration rows")
                .finish(&mut block, &self.diff)?;
            self.close_section(&mut block, section)?;
        }
        rows.pop()
            .expect("file outline rows")
            .finish(&mut block, &self.diff)?;
        block = crate::outline_groups::compact(
            block,
            self.old_syntax.as_ref(),
            self.new_syntax.as_ref(),
        );
        if self.options.filters.is_some() {
            for row in &mut block {
                row.metadata.import_row = false;
            }
        }
        if block.is_empty() && !self.more() {
            block.push(BufferBlock {
                id: BlockId(format!("{prefix}:empty")),
                text: BufferText::from_rows(["No changes for the selected visibility"])?,
                metadata: BlockMetadata::default(),
            });
        }
        Ok(block)
    }

    fn empty_full_message(&self) -> &'static str {
        let hunks = self.diff.hunks();
        if hunks.is_empty() {
            return "No source changes";
        }
        if let Some(filters) = self.options.filters {
            if filters.adds && hunks.iter().all(|hunk| hunk.old_lines.is_empty()) {
                return "Additions are hidden";
            }
            if filters.deletes && hunks.iter().all(|hunk| hunk.new_lines.is_empty()) {
                return "Deletions are hidden";
            }
        }
        "No changes match the current view"
    }

    /// Get the retained prefix eligible for a direct append on the next demand.
    pub fn append_start(&self) -> usize {
        match self.options.presentation {
            DiffPresentation::Full => self.retained_source_rows(),
            DiffPresentation::Semantic => 0,
        }
    }

    /// Render the successor of an unchanged prefix. A continuing hunk supplies its
    /// existing heading to the adapter to restore group context, then drops that
    /// heading and replaces only the previous exclusive end marker.
    pub fn render_from(
        &self,
        prefix: &str,
        start: usize,
        mut decorate: impl FnMut(SourceDiffElement<'_>, &mut BufferBlock) -> Result<(), ContractError>,
    ) -> Result<(usize, Vec<BufferBlock>), ContractError> {
        if start == 0 {
            return Ok((0, self.render(prefix, decorate)?));
        }
        let page = self
            .full
            .as_ref()
            .filter(|page| {
                self.options.presentation == DiffPresentation::Full && start <= page.row.len()
            })
            .ok_or(ContractError("invalid source continuation"))?;
        let continues = page.row.get(start).is_some_and(|row| {
            page.row
                .get(start - 1)
                .is_some_and(|previous| row.group_index == previous.group_index)
        }) || page.gaps.get(&start).is_some_and(|interval| {
            interval.old_lines().len() == 1 || self.control(page, interval).1.down > 0
        });
        let mut blocks = self.render_page(prefix, page, start, None, &mut decorate)?;
        if continues {
            blocks.remove(0);
        }
        Ok((usize::from(continues), blocks))
    }

    fn is_type_row(&self, side: SourceSide, line: usize) -> bool {
        let syntax = match side {
            SourceSide::Old => &self.old_syntax,
            SourceSide::New => &self.new_syntax,
        };
        crate::source_filter::is_type_row(syntax.as_ref(), line)
    }

    fn full_structural(&self) -> bool {
        self.inline_replacements
            && self.options.presentation == DiffPresentation::Full
            && self.options.visibility == DiffVisibility::All
            && self.options.tree_sitter_diff
    }

    fn moved_comment(&self, row: &DisplayRow) -> Option<&LineComparison> {
        if !self.full_structural() || row.old_coordinate().is_some() {
            return None;
        }
        let line = row.new_coordinate()?.line;
        self.diff.moved_comment(line)
    }

    /// The displayed comparison can differ from the raw row used for staging.
    pub fn presented_comparison<'a>(&'a self, row: &'a DisplayRow) -> &'a LineComparison {
        self.comparison_override(row).unwrap_or(&row.comparison)
    }

    fn comparison_override(&self, row: &DisplayRow) -> Option<&LineComparison> {
        if let Some(line) = row.new_coordinate().map(|coordinate| coordinate.line) {
            for link in self.links() {
                if line == link.call && !self.expanded_calls.contains(&line) {
                    return Some(&link.replacement);
                }
                if let Some(moved) = link.moved.get(&line) {
                    return Some(moved);
                }
            }
        }
        self.moved_comment(row)
    }

    fn links(&self) -> &[Extraction] {
        if !self.full_structural() || self.options.disable_extractions {
            return &[];
        }
        self.diff.extractions()
    }

    pub fn toggle_extraction(&mut self, line: usize) -> Result<(), ContractError> {
        if !self.links().iter().any(|link| link.call == line) {
            return Err(ContractError("extraction expired"));
        }
        let expanded = Arc::make_mut(&mut self.expanded_calls);
        if !expanded.remove(&line) {
            expanded.insert(line);
        }
        Ok(())
    }

    pub fn collapsed_extractions(&self) -> impl Iterator<Item = &Extraction> {
        self.links()
            .iter()
            .filter(|link| !self.expanded_calls.contains(&link.call))
    }

    /// Toggle a retained combined row without advancing the source cursor.
    pub fn toggle_replacement(&mut self, line: usize) -> Result<(), ContractError> {
        let phase = self.diff.profile().measure("view.split");
        let (original, comparison) = self
            .active_pages()
            .find_map(|page| {
                page.row.from(0).find_map(|row| {
                    (row.new_coordinate()?.line == line).then_some(())?;
                    Some((row.old_coordinate().map(|c| c.line), self.replacement(row)?))
                })
            })
            .ok_or(ContractError("replacement expired"))?;
        if self.split_lines.contains_key(&line) {
            Arc::make_mut(&mut self.split_lines).remove(&line);
        } else {
            let split = SplitBoundaries {
                original,
                before: SplitBoundaries::connected(
                    self.old_syntax.as_ref(),
                    SplitBoundaries::originals(comparison),
                ),
                after: SplitBoundaries::connected(self.new_syntax.as_ref(), [line]),
            };
            Arc::make_mut(&mut self.split_lines).insert(line, split);
        }
        phase.finish(forge_syntax::profile::Outcome::Completed, 1, 0);
        Ok(())
    }

    fn replacement<'a>(&'a self, row: &'a DisplayRow) -> Option<&'a LineComparison> {
        self.paired_row(row).filter(|comparison| {
            !comparison
                .structural
                .as_ref()
                .is_some_and(|unit| unit.change == forge_diff::StructuralChange::Preserved)
        })
    }

    fn paired_row<'a>(&'a self, row: &'a DisplayRow) -> Option<&'a LineComparison> {
        use forge_diff::StructuralChange as Change;
        let line = row.new_coordinate()?.line;
        if !self.inline_replacements
            || row.raw_id.is_none()
            || self.links().iter().any(|link| link.call == line)
        {
            return None;
        }
        let comparison = self.presented_comparison(row);
        comparison.inline.as_ref()?;
        match comparison.structural.as_ref().map(|unit| unit.change) {
            Some(Change::Substitution) => Some(comparison),
            None | Some(Change::Insertion | Change::Deletion | Change::Preserved) => {
                comparison.counterpart.map(|_| comparison)
            }
            Some(Change::Added | Change::Removed) => None,
        }
    }

    fn original_row(
        &self,
        group_index: usize,
        old_line: usize,
    ) -> Result<DisplayRow, ContractError> {
        let hunks = self.diff.hunks();
        let hunk = hunks
            .get(hunks.partition_point(|h| h.old_lines.end <= old_line))
            .filter(|h| h.old_lines.contains(&old_line))
            .ok_or(ContractError("replacement original has no raw edit"))?;
        let text = self
            .old_syntax
            .as_ref()
            .and_then(|syntax| syntax.source().view(syntax.source_row(old_line)?))
            .or_else(|| {
                let source = self.diff.source().old();
                let line = source.text()[hunk.old_bytes.clone()]
                    .lines()
                    .nth(old_line - hunk.old_lines.start)?;
                source.view(line)
            })
            .ok_or(ContractError("replacement original is missing"))?;
        Ok(DisplayRow {
            group_index,
            text,
            source: DisplaySource::Diff(RowCoordinates::Removed { old_line }),
            raw_id: Some(hunk.id),
            comparison: Default::default(),
        })
    }

    fn render_page(
        &self,
        prefix: &str,
        page: &SourcePage,
        start: usize,
        owner: Option<&FoldId>,
        decorate: &mut impl FnMut(SourceDiffElement<'_>, &mut BufferBlock) -> Result<(), ContractError>,
    ) -> Result<Vec<BufferBlock>, ContractError> {
        let mut presenter = DiffPresenter::new(self.presentation.as_ref().clone())
            .hide_delimiter_changes(self.options.hide_delimiter_changes);
        let navigation_scope = self.navigation_scope(prefix);
        let mut block = Vec::new();
        let mut opening = None;
        let scope = owner.map_or(prefix, |owner| owner.0.as_str());
        let links = self.links();
        // Index only the boundaries reached from explicit split requests. Unrelated
        // rows stay shared, including nested delimiters between the two ends.
        let (mut before, mut after) = (BTreeMap::new(), BTreeMap::new());
        for (&line, split) in self.split_lines.iter() {
            let old = split
                .original
                .map_or_else(|| "none".into(), |old| old.to_string());
            let target = BlockId(format!("{prefix}:source:{old}:{line}"));
            for &row in &split.before {
                before.insert(row, target.clone());
            }
            for &row in &split.after {
                after.insert(row, target.clone());
            }
            after.insert(line, target);
        }
        let control = |row: &DisplayRow| {
            row.new_coordinate()
                .and_then(|c| after.get(&c.line))
                .or_else(|| row.old_coordinate().and_then(|c| before.get(&c.line)))
        };
        // A linked delimiter can also be part of an unpaired deletion. Suppress
        // only originals that an actual split addition will publish separately.
        let replayed: BTreeSet<_> = if self.split_lines.is_empty() {
            BTreeSet::new()
        } else {
            page.row
                .from(start)
                .filter(|row| row.new_coordinate().is_some() && control(row).is_some())
                .filter_map(|row| self.paired_row(row))
                .flat_map(SplitBoundaries::originals)
                .collect()
        };
        let mut append_side = |row: &DisplayRow,
                               gap: Option<DiffGap>,
                               split: Option<SplitPart<'_>>|
         -> Result<(), ContractError> {
            let group = page
                .cursor
                .group(row.group_index)
                .ok_or(ContractError("source display group is missing"))?;
            // A shared control lives outside both folds. Its lower context
            // starts after the next heading, even once the bar disappears.
            if gap.as_ref().is_some_and(|gap| gap.up && gap.down) {
                if let Some(previous) = opening.take() {
                    close_source_hunk(&mut block, previous);
                }
            } else if self.options.presentation == DiffPresentation::Full
                && let Some(mut heading) = presenter.begin_hunk(
                    row.group_index,
                    BlockId(format!("{scope}:group:{}", row.group_index)),
                    group,
                )?
            {
                if let Some(previous) = opening.take() {
                    close_source_hunk(&mut block, previous);
                }
                heading.metadata.content_node = owner.cloned();
                heading.metadata.source_anchor = Some(hunk_anchor(&navigation_scope, group));
                decorate(SourceDiffElement::Hunk(group), &mut heading)?;
                opening = Some(block.len());
                block.push(heading);
            }
            let mut rendered = if let Some(gap) = gap {
                let id = BlockId(format!("{scope}:gap:{}", gap.id));
                let mut bar = gap_block(id, gap, number_width(group))?;
                bar.metadata.layout = self.presentation.layout.clone();
                if self.presentation.indent > 0 {
                    bar.metadata.gutter[0].chunk.insert(
                        0,
                        TextChunk {
                            text: " ".repeat(self.presentation.indent),
                            capture: "ForgeDiffGap".into(),
                        },
                    );
                }
                bar
            } else {
                let old = row
                    .old_coordinate()
                    .map_or_else(|| "none".into(), |coordinate| coordinate.line.to_string());
                let new = row
                    .new_coordinate()
                    .map_or_else(|| "none".into(), |coordinate| coordinate.line.to_string());
                let line = row.new_coordinate().map(|c| c.line);
                let original = row
                    .old_coordinate()
                    .filter(|_| line.is_none())
                    .and_then(|c| {
                        links
                            .iter()
                            .find(|link| (link.source_start..link.original.end).contains(&c.line))
                    });
                if split.is_none()
                    && original.is_some_and(|link| !self.expanded_calls.contains(&link.call))
                {
                    return Ok(());
                }
                let call_anchor = |link: &Extraction| BlockAnchor {
                    block: BlockId(format!("{prefix}:source:none:{}", link.call)),
                    position: TextPosition {
                        row: 0,
                        column: link.replacement.spans[0].start,
                    },
                };
                let call = links.iter().find(|link| Some(link.call) == line);
                // Keep the original coordinates for navigation, selection and writes.
                let mut presentation = split
                    .is_none()
                    .then(|| self.comparison_override(row))
                    .flatten()
                    .map(|comparison| DisplayRow {
                        comparison: comparison.clone(),
                        ..row.clone()
                    });
                if self.options.compact_context && split.is_none() {
                    let display = presentation.as_ref().unwrap_or(row);
                    if let Some(line) = line
                        && forge_syntax::syntax::delimiters_only(&row.text)
                        && let Some(owner) = self
                            .new_syntax
                            .as_ref()
                            .and_then(|source| source.delimiter_owner(line))
                        && owner.end.0 == line
                        && let Some(opening) =
                            links.iter().find_map(|link| link.moved.get(&owner.start.0))
                        && let Some(old) = opening.counterpart
                        && display.comparison.counterpart.is_none()
                    {
                        let comparison = LineComparison {
                            structural: Some(forge_diff::StructuralRow {
                                old: old..old + 1,
                                new: owner.start.0..line + 1,
                                change: forge_diff::StructuralChange::Preserved,
                            }),
                            ..Default::default()
                        };
                        presentation = Some(DisplayRow {
                            comparison,
                            ..row.clone()
                        });
                    } else if let Some(comparison) = compact_reflow(display) {
                        presentation = Some(DisplayRow {
                            comparison,
                            ..row.clone()
                        });
                    }
                }
                let mut rendered = presenter.row_with_syntax(
                    match split {
                        Some(part) if line.is_some() => part.combined.clone(),
                        Some(part) => BlockId(format!("{}:original:{old}", part.combined.0)),
                        None => BlockId(format!("{prefix}:source:{old}:{new}")),
                    },
                    presentation.as_ref().unwrap_or(row),
                    group,
                    split.map(|_| row.kind().into()),
                    self.old_syntax.as_ref(),
                    self.new_syntax.as_ref(),
                )?;
                if split.is_some_and(|part| part.strike_wrapper) {
                    for mark in &mut rendered.metadata.visible_decoration {
                        if mark.capture == "ForgeInlineDeleteBg" {
                            mark.capture = "ForgeInlineRemovedText".into();
                        }
                    }
                }
                rendered.metadata.replacement_target = split
                    .map(|part| part.control.clone())
                    .or_else(|| self.replacement(row).map(|_| rendered.id.clone()));
                if let Some(link) = original {
                    rendered.metadata.extraction_target = Some(call_anchor(link));
                } else if let Some(link) = call {
                    let name = link.destination_name;
                    rendered.metadata.extraction_target = Some(BlockAnchor {
                        block: BlockId(format!("{prefix}:source:none:{}", name.line)),
                        position: TextPosition {
                            row: 0,
                            column: name.byte_column,
                        },
                    });
                }
                if let Some(link) = links.iter().find(|link| Some(link.heading) == line) {
                    // The caption is searchable buffer text, with no Git target or source line.
                    let lines = link.original.end - link.source_start;
                    let (left, _) =
                        crate::blocks::gap_padding(number_width(group), lines.to_string().len(), 1);
                    let mut label = crate::blocks::header(
                        BlockId(format!("{prefix}:extraction:{}", link.call)),
                        vec![
                            TextChunk {
                                text: "↳ ".into(),
                                capture: "ForgeDiffGapArrow".into(),
                            },
                            TextChunk {
                                text: format!(
                                    "extracted L{}–{}",
                                    link.source_start + 1,
                                    link.original.end
                                ),
                                capture: "ForgeDiffGapCount".into(),
                            },
                        ],
                        self.presentation.indent + left,
                    )?;
                    label.metadata.layout = self.presentation.layout.clone();
                    label.metadata.content_node = owner.cloned();
                    for gutter in &mut label.metadata.gutter {
                        for chunk in &mut gutter.chunk {
                            chunk.capture = "ForgeDiffGapCount".into();
                        }
                    }
                    label
                        .metadata
                        .decoration
                        .insert(0, crate::blocks::gap_background(0));
                    label.metadata.extraction_target =
                        Some(if self.expanded_calls.contains(&link.call) {
                            BlockAnchor {
                                block: BlockId(format!(
                                    "{prefix}:source:{}:none",
                                    link.source_start
                                )),
                                position: TextPosition { row: 0, column: 0 },
                            }
                        } else {
                            call_anchor(link)
                        });
                    block.push(label);
                }
                rendered.metadata.source_anchor = row_anchor(&navigation_scope, row);
                rendered
            };
            rendered.metadata.content_node = owner.cloned();
            // A replacement that also removes non-import code must stay visible.
            let old = row.old_coordinate();
            let new = row.new_coordinate();
            rendered.metadata.import_row = self.options.filters.is_none()
                && (old.is_some() || new.is_some())
                && old.is_none_or(|c| {
                    self.old_syntax
                        .as_ref()
                        .is_some_and(|s| crate::source_filter::is_import_row(s, c.line))
                })
                && new.is_none_or(|c| {
                    self.new_syntax
                        .as_ref()
                        .is_some_and(|s| crate::source_filter::is_import_row(s, c.line))
                });
            rendered.metadata.type_row = new
                .or(old)
                .is_some_and(|coordinate| self.is_type_row(coordinate.side, coordinate.line));
            decorate(SourceDiffElement::Row(row), &mut rendered)?;
            block.push(rendered);
            Ok(())
        };
        let mut append = |row: &DisplayRow, gap: Option<DiffGap>, split: Option<SplitPart<'_>>| {
            if let DisplaySource::Diff(RowCoordinates::Context { old_line, new_line }) = row.source
                && let Some(control) = control(row)
            {
                let id = BlockId(format!("{prefix}:source:{old_line}:{new_line}"));
                for coordinate in [row.old_coordinate().unwrap(), row.new_coordinate().unwrap()] {
                    let context = DisplayRow {
                        source: DisplaySource::Context(coordinate),
                        ..row.clone()
                    };
                    append_side(
                        &context,
                        None,
                        Some(SplitPart {
                            combined: &id,
                            control,
                            strike_wrapper: false,
                        }),
                    )?;
                }
                return Ok(());
            }
            append_side(row, gap, split)
        };
        for (index, row) in (start..).zip(page.row.from(start)) {
            if let Some(interval) = page.gaps.get(&index) {
                let (gap, extent) = self.control(page, interval);
                let single = interval.old_lines().len() == 1;
                for context in interval
                    .from_upper()
                    .take(extent.down + usize::from(single))
                {
                    append(&context, None, None)?;
                }
                if !single && gap.remaining > 0 {
                    let marker = DisplayRow {
                        group_index: row.group_index,
                        text: Default::default(),
                        source: DisplaySource::Gap,
                        raw_id: None,
                        comparison: Default::default(),
                    };
                    append(&marker, Some(gap), None)?;
                }
                let upward: Vec<_> = interval.from_lower().take(extent.up).collect();
                for context in upward.iter().rev() {
                    append(context, None, None)?;
                }
            }
            if let Some(new) = row.new_coordinate()
                && let Some(control) = control(row)
                && let Some(comparison) = self.paired_row(row)
            {
                let old = row
                    .old_coordinate()
                    .map_or_else(|| "none".into(), |c| c.line.to_string());
                let target = BlockId(format!("{prefix}:source:{old}:{}", new.line));
                let part = SplitPart {
                    combined: &target,
                    control,
                    strike_wrapper: false,
                };
                let strike_wrapper = !self.options.hide_delimiter_changes
                    && self
                        .old_syntax
                        .as_ref()
                        .zip(self.new_syntax.as_ref())
                        .is_some_and(|(before, after)| {
                            removed_wrapper(comparison, before, after, new.line)
                        });
                for old_line in SplitBoundaries::originals(comparison) {
                    let mut original = self.original_row(row.group_index, old_line)?;
                    original.comparison.spans = comparison
                        .inline
                        .iter()
                        .flatten()
                        .filter(|part| part.old_line.or(comparison.counterpart) == Some(old_line))
                        .map(|part| part.old_column..part.old_column + part.text.len())
                        .collect();
                    append(
                        &original,
                        None,
                        Some(SplitPart {
                            strike_wrapper,
                            ..part
                        }),
                    )?;
                }
                append(
                    &DisplayRow {
                        comparison: LineComparison {
                            spans: comparison.spans.clone(),
                            ..Default::default()
                        },
                        ..row.clone()
                    },
                    None,
                    Some(part),
                )?;
            } else if !(row.new_coordinate().is_none()
                && row
                    .old_coordinate()
                    .is_some_and(|c| replayed.contains(&c.line)))
            {
                append(row, None, None)?;
            }
        }
        if let Some(opening) = opening {
            close_source_hunk(&mut block, opening);
        }
        Ok(block)
    }

    fn close_section(
        &self,
        block: &mut Vec<BufferBlock>,
        section: (usize, usize, FoldId),
    ) -> Result<(), ContractError> {
        let (index, opening, id) = section;
        let descriptor = &self.section[index];
        let signature = descriptor.signature.as_ref().expect("published signature");
        let end = BlockId(format!("{}:end", id.0));
        block.push(BufferBlock {
            id: end.clone(),
            text: BufferText::from_rows([""])?,
            metadata: BlockMetadata {
                content_node: Some(id.clone()),
                ..Default::default()
            },
        });
        let start = TextPosition {
            row: block[opening].text.row_count() - 1,
            column: 0,
        };
        let heading_start = Some(BlockAnchor {
            block: block[opening].id.clone(),
            position: TextPosition { row: 0, column: 0 },
        });
        block[opening].metadata.fold.push(FoldRange {
            id,
            start,
            heading_start,
            end: BlockAnchor {
                block: end,
                position: TextPosition { row: 1, column: 0 },
            },
            collapsed_suffix: None,
            closed: !self.expanded.contains(&signature.identity),
            collapse_children: false,
            expand_children: false,
            heading_marker: false,
        });
        Ok(())
    }
}

/// Named expansion intent and previously rendered body rows, independent of source ownership.
#[derive(Clone, Default)]
pub struct SourceExpansionState {
    collapsed: Arc<BTreeSet<String>>,
    declaration: Arc<std::collections::BTreeMap<String, usize>>,
    source: Option<String>,
    gaps: Arc<BTreeMap<String, GapExtent>>,
    expanded_calls: Arc<BTreeSet<usize>>,
    split_lines: Arc<BTreeMap<usize, SplitBoundaries>>,
}

#[derive(Clone)]
struct SplitBoundaries {
    original: Option<usize>,
    before: BTreeSet<usize>,
    after: BTreeSet<usize>,
}

#[derive(Clone, Copy)]
struct SplitPart<'a> {
    combined: &'a BlockId,
    control: &'a BlockId,
    strike_wrapper: bool,
}

fn compact_reflow(row: &DisplayRow) -> Option<LineComparison> {
    let unit = row.comparison.structural.as_ref()?;
    if unit.old.len() != 1 || unit.new.len() <= 1 || row.new_coordinate().is_none() {
        return None;
    }
    let punctuation = |text: &str| match text.trim() {
        "{" | "}" => true,
        "," => row.text.contains(':'),
        _ => false,
    };
    if !row
        .comparison
        .spans
        .iter()
        .any(|range| punctuation(&row.text[range.clone()]))
        && !(row.comparison.spans.is_empty() && punctuation(&row.text))
    {
        return None;
    }
    let mut comparison = row.comparison.clone();
    comparison
        .spans
        .retain(|range| !punctuation(&row.text[range.clone()]));
    if comparison.spans.is_empty()
        && comparison.inline.as_ref().is_none_or(Vec::is_empty)
        && (!row.comparison.spans.is_empty() || punctuation(&row.text))
    {
        comparison.structural.as_mut()?.change = forge_diff::StructuralChange::Preserved;
        comparison.whole_line_change = false;
    }
    (comparison != row.comparison).then_some(comparison)
}

fn removed_wrapper(
    comparison: &LineComparison,
    old: &HighlightedSource,
    new: &HighlightedSource,
    new_line: usize,
) -> bool {
    let Some(parts) = comparison.inline.as_deref() else {
        return false;
    };
    if parts.len() != 2 || !comparison.spans.is_empty() {
        return false;
    }
    let position = |part: &forge_diff::InlineRemoval| {
        (part.text.len() == 1)
            .then_some((part.old_line.or(comparison.counterpart)?, part.old_column))
    };
    let (Some(a), Some(b)) = (position(&parts[0]), position(&parts[1])) else {
        return false;
    };
    if old.delimiter_partner(a.0, a.1) != Some(b) {
        return false;
    }
    let (left, right) = if let Some(unit) = &comparison.structural {
        (unit.old.clone(), unit.new.clone())
    } else {
        (a.0..b.0 + 1, new_line..new_line + 1)
    };
    // Verify the entire matched unit, not just the punctuation on its last row.
    let original = left.flat_map(|r| {
        old.source_row(r).into_iter().flat_map(move |text| {
            text.bytes()
                .enumerate()
                .filter_map(move |(col, byte)| ((r, col) != a && (r, col) != b).then_some(byte))
                .chain([b'\n'])
        })
    });
    let current = right.flat_map(|r| {
        new.source_row(r)
            .into_iter()
            .flat_map(|text| text.bytes().chain([b'\n']))
    });
    original.eq(current)
}

impl SplitBoundaries {
    fn connected(
        syntax: Option<&HighlightedSource>,
        roots: impl IntoIterator<Item = usize>,
    ) -> BTreeSet<usize> {
        let mut visited = BTreeSet::new();
        let mut pending: Vec<_> = roots.into_iter().collect();
        while let Some(row) = pending.pop() {
            if visited.insert(row)
                && let Some(syntax) = syntax
            {
                pending.extend(syntax.delimiter_partners(row));
            }
        }
        visited
    }

    fn originals(comparison: &LineComparison) -> BTreeSet<usize> {
        let mut rows: BTreeSet<_> = comparison
            .counterpart
            .into_iter()
            .chain(
                comparison
                    .inline
                    .iter()
                    .flatten()
                    .filter_map(|part| part.old_line),
            )
            .collect();
        if let Some(unit) = &comparison.structural
            && unit.new.len() == 1
        {
            rows.extend(unit.old.clone());
        }
        rows
    }
}

#[derive(Clone)]
struct SourceSection {
    node: SourceDeclarationNode,
    signature: Option<Arc<DeclarationSignature>>,
    page: Option<SourcePage>,
}

// Rows not owned by a changed declaration retain their own source anchors and action
// targets even when their position places them inside a declaration fold.
#[derive(Default)]
struct OutlineRows {
    before: VecDeque<(usize, BufferBlock)>,
    after: VecDeque<(usize, BufferBlock)>,
}

impl OutlineRows {
    fn new(rows: Vec<BufferBlock>) -> Self {
        let mut positioned = Self::default();
        let mut next = (false, usize::MAX);
        for row in rows.into_iter().rev() {
            if let Some(anchor) = &row.metadata.source_anchor {
                if let Some(range) = &anchor.after {
                    next = (false, range.start);
                } else if let Some(range) = &anchor.before {
                    next = (true, range.start);
                }
            }
            let queue = if next.0 {
                &mut positioned.before
            } else {
                &mut positioned.after
            };
            queue.push_front((next.1, row));
        }
        positioned
    }

    fn take(&mut self, old: usize, new: usize) -> Self {
        fn take(
            queue: &mut VecDeque<(usize, BufferBlock)>,
            end: usize,
        ) -> VecDeque<(usize, BufferBlock)> {
            let split = queue.partition_point(|(line, _)| *line < end);
            queue.drain(..split).collect()
        }
        Self {
            before: take(&mut self.before, old),
            after: take(&mut self.after, new),
        }
    }

    fn merge(&mut self, other: Self) {
        for (queue, more) in [
            (&mut self.before, other.before),
            (&mut self.after, other.after),
        ] {
            if !more.is_empty() {
                queue.extend(more);
                queue.make_contiguous().sort_by_key(|(line, _)| *line);
            }
        }
    }

    fn finish(
        mut self,
        blocks: &mut Vec<BufferBlock>,
        diff: &forge_diff::RawDiff,
    ) -> Result<(), ContractError> {
        while !self.before.is_empty() || !self.after.is_empty() {
            let take_old = match (self.before.front(), self.after.front()) {
                (Some((old, _)), Some((new, _))) => {
                    diff.opposite_line(*old, SourceSide::Old) <= *new
                }
                (old, _) => old.is_some(),
            };
            let row = if take_old {
                self.before.pop_front()
            } else {
                self.after.pop_front()
            }
            .expect("nonempty outline")
            .1;
            if let Some(prior) = blocks
                .last()
                .filter(|block| block.metadata.section.is_empty())
                .and_then(|block| block.metadata.source_anchor.as_ref())
                && let Some(next) = &row.metadata.source_anchor
                && [(&prior.before, &next.before), (&prior.after, &next.after)]
                    .into_iter()
                    .any(|(a, b)| {
                        a.as_ref()
                            .zip(b.as_ref())
                            .is_some_and(|(a, b)| a.end < b.start)
                    })
            {
                blocks.push(BufferBlock {
                    id: BlockId(format!("{}:omission", row.id.0)),
                    text: BufferText::from_rows(["…"])?,
                    metadata: BlockMetadata {
                        content_node: row.metadata.content_node.clone(),
                        ..Default::default()
                    },
                });
            }
            blocks.push(row);
        }
        Ok(())
    }
}

#[derive(Clone)]
struct SourcePage {
    cursor: SourceViewCursor,
    row: RetainedRows,
    /// Keyed by the lower compact row. Expanded rows never advance this cursor.
    gaps: Arc<BTreeMap<usize, DisplayGap>>,
    more: bool,
    demanded: bool,
}

#[derive(Clone)]
struct SourceVisibilityCache {
    full: Option<SourcePage>,
    section: Arc<Vec<SourceSection>>,
    published: usize,
    fallback: Option<SourcePage>,
    semantic_prepared: bool,
}

fn close_source_hunk(block: &mut Vec<BufferBlock>, opening: usize) {
    let id = FoldId(block[opening].id.0.clone());
    let boundary = BlockId(format!("{}:end", id.0));
    DiffPresenter::fold(
        &mut block[opening],
        id.clone(),
        BlockAnchor {
            block: boundary.clone(),
            position: TextPosition { row: 0, column: 0 },
        },
        Default::default(),
    );
    block.push(BufferBlock {
        id: boundary,
        text: Default::default(),
        metadata: BlockMetadata {
            content_node: Some(id),
            ..Default::default()
        },
    });
}

impl SourcePage {
    fn new(cursor: SourceViewCursor) -> Self {
        Self {
            cursor,
            row: Default::default(),
            gaps: Default::default(),
            more: true,
            demanded: false,
        }
    }
    fn demand(&mut self, limits: ChunkLimits) {
        if !self.more {
            return;
        }
        self.demanded = true;
        let chunk = self.cursor.next_rows(limits);
        self.more = chunk.state == DisplayState::More;
        self.append(chunk.rows);
    }

    fn append(&mut self, mut rows: Vec<DisplayRow>) {
        // An omission is not actionable until both neighboring rows arrive.
        // Ignore generated markers, including ones at the end of a page.
        rows.retain(|row| !row.is_gap());
        let start = self.row.len();
        let mut upper = start.checked_sub(1).and_then(|index| self.row.get(index));
        for (index, lower) in rows.iter().enumerate() {
            if let Some(previous) = upper
                && (previous.raw_id.is_none() || previous.raw_id != lower.raw_id)
                && let Some(gap) = self.cursor.gap_between(previous, lower)
            {
                Arc::make_mut(&mut self.gaps).insert(start + index, gap);
            }
            upper = Some(lower);
        }
        self.row.push(rows);
    }

    fn retain_visible(&mut self, comparison: &SourceComparison, visibility: DiffVisibility) {
        let retained = std::mem::take(&mut self.row);
        self.gaps = Default::default();
        for (_, page) in &retained.pages {
            let rows = page
                .iter()
                .filter(|row| comparison.visible_row(row, visibility));
            self.append(rows.cloned().collect());
        }
    }
}

/// Share completed page allocations between a published view and its successor.
#[derive(Clone, Default)]
struct RetainedRows {
    pages: Vec<(usize, Arc<[DisplayRow]>)>,
    count: usize,
}

impl RetainedRows {
    fn len(&self) -> usize {
        self.count
    }

    fn push(&mut self, rows: Vec<DisplayRow>) {
        if !rows.is_empty() {
            let start = self.count;
            self.count += rows.len();
            self.pages.push((start, rows.into()));
        }
    }

    fn get(&self, index: usize) -> Option<&DisplayRow> {
        self.from(index).next()
    }

    fn from(&self, index: usize) -> impl Iterator<Item = &DisplayRow> {
        let first = self
            .pages
            .partition_point(|(start, rows)| start + rows.len() <= index);
        self.pages[first..]
            .iter()
            .flat_map(move |(start, rows)| rows[index.saturating_sub(*start)..].iter())
    }
}

/// First row requiring formatting after advancing an ordinary source comparison.
pub struct PreparedExtent {
    pub start: usize,
    pub(crate) more: bool,
}
