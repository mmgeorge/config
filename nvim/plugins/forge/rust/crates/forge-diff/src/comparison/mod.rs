use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;
use forge_syntax::profile::Outcome;
use crate::{cache::AnalysisHandle, engine::{DiffEngine, EngineError}, source::{Document, Snapshot, DocumentPair, DocumentId, LoadError, PairId}};
use forge_syntax::{workers::WorkPriority, source::SourceSide};

/// Bound comparison work by changed bytes and their semantic dependents.
pub(crate) mod affected;

/// Build ordered matches and refine displaced proposals.
pub(crate) mod pipeline;

/// Exclusive claims over source ranges.
pub(crate) mod state;

/// Cache charged immutable facts by input and scope.
pub(crate) mod store;

/// Lazy request over two immutable snapshots.
#[derive(Clone)]
pub struct Comparison {
    /// Analysis services and admission.
    pub(crate) engine: Arc<DiffEngine>,
    /// Baseline sources.
    pub(crate) before: Snapshot,
    /// Revised sources.
    pub(crate) after: Snapshot,
    /// Validated one-to-one file membership.
    pub(crate) pairs: Arc<BTreeMap<PairId, DocumentPair>>,
    /// Analysis policy shared by this request.
    pub(crate) options: DiffOptions,
    /// Execution policy independent of comparison identity.
    pub(crate) retention: CachePolicy,
    /// Weak hints never extend the syntax cache's retention lifetime.
    pub(crate) roots: Arc<std::sync::Mutex<BTreeMap<PairId, crate::cache::RootHints>>>,
}

/// Control retention without changing comparison semantics.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum CachePolicy {
    /// Publish new work for later reuse.
    #[default]
    Retain,
    /// Reuse resident work without retaining a new result for this reader.
    Transient,
}

impl Comparison {
    pub fn with_cache_policy(mut self, policy: CachePolicy) -> Self {
        self.retention = policy;
        self
    }

    pub fn documents(&self) -> &BTreeMap<PairId, DocumentPair> {
        &self.pairs
    }

    /// Validate the entire request before touching any providers.
    pub async fn analyze(&self, ids: &[PairId], priority: WorkPriority) -> Result<Diff, ComparisonError> {
        let profile = self.engine.profile();
        let request = profile.measure("comparison.request");
        let result = async {
            let scope: BTreeSet<_> = ids.iter().copied().collect();
            if scope.len() != ids.len() || scope.iter().any(|id| !self.pairs.contains_key(id)) {
                return Err(LoadError::Invalid.into());
            }
            self.engine.check_open()?;
            let mut sources = Vec::with_capacity(scope.len());
            for id in scope {
                let pair = self.pairs[&id];
                let load = profile.measure("comparison.load");
                let source = match pair {
                    DocumentPair::Both(old, new) => DocumentPair::Both(self.before.load(old).await?, self.after.load(new).await?),
                    DocumentPair::Created(new) => DocumentPair::Created(self.after.load(new).await?),
                    DocumentPair::Deleted(old) => DocumentPair::Deleted(self.before.load(old).await?),
                };
                load.finish(Outcome::Completed, 1, source.old().bytes().len() + source.new_side().bytes().len());
                let languages = [
                    pair.side(SourceSide::Old).and_then(|id| self.before.documents()[id].language),
                    pair.side(SourceSide::New).and_then(|id| self.after.documents()[id].language),
                ];
                sources.push((id, pair, source, languages));
            }
            let mut result = store::acquire(self, sources, priority, &profile).await?;
            if profile.enabled() {
                for handle in Arc::make_mut(&mut result.files).values_mut() {
                    handle.observe(profile.clone());
                }
            }
            Ok::<Diff, ComparisonError>(result)
        }.await;
        request.finish(match &result {
            Ok(_) => Outcome::Completed,
            Err(ComparisonError::Analysis(EngineError::Cancelled)) => Outcome::Cancelled,
            Err(_) => Outcome::Failed,
        }, ids.len(), 0);
        result
    }
}

/// Bound the relationship search explicitly.
#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
pub enum MatchingScope {
    /// Resolve within each logical pair only.
    #[default] Document,
    /// Resolve across the requested pairs after local comparison.
    Snapshot,
}

/// Select source capabilities independently of the renderer.
#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
pub enum MatchingMode {
    /// Normalize available syntax and fill unmatched regions lexically.
    #[default] Automatic,
    /// Use text features and lexical spans only.
    Lines,
}

/// Only choices that affect correspondence belong in analysis keys.
#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
pub struct DiffOptions {
    /// Cross-file matching requires explicit opt-in.
    pub scope: MatchingScope,
    /// Select syntax-aware or lexical analysis.
    pub mode: MatchingMode,
}

/// Preserve input and computation failure boundaries.
#[derive(Debug, Clone)]
pub enum ComparisonError {
    /// Snapshot or reader rejected the request.
    Load(LoadError),
    /// Admission, worker or cancellation failure.
    Analysis(EngineError),
    /// Coordinates conflict with the immutable inputs.
    InvalidRange,
}

/// Zero-based UTF-8 source coordinate.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Location {
    /// Snapshot owning this coordinate.
    pub side: SourceSide,
    /// Key on that side.
    pub document: DocumentId,
    /// Half-open range on character boundaries.
    pub bytes: std::ops::Range<usize>,
}

/// One semantic unit in a flat parent-before-child list.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Correspondence {
    /// Original indices into the shared location table.
    pub before: std::ops::Range<usize>,
    /// Revised indices into the shared location table.
    pub after: std::ops::Range<usize>,
    /// How the pair was established.
    pub kind: MatchKind,
    /// Exclusive end of nested decisions in preorder.
    pub subtree_end: usize,
}

/// Origin of an accepted match.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MatchKind {
    /// Matched typed node.
    Structure,
    /// Unambiguous fallback pair.
    Line,
    /// Retained or substituted leaf.
    Token,
}

/// Overlapping annotations on established matches.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Relationship {
    /// Displaced source and destination.
    Move(Location, Location),
    /// Declarations and proven references.
    Rename(Location, Location, Arc<[(Location, Location)]>),
    /// Original body, new helper and call.
    Extraction(Location, Location, Location),
}

/// Complete inputs or isolated ranges supplied by an already admitted caller.
pub enum Input<'a> {
    /// Resolve exact changes without running interpretation passes.
    Exact(DocumentPair<&'a forge_syntax::source::SourceVersion>),
    /// Analyze complete captured inputs inside an existing worker.
    Documents(DocumentPair<&'a Document>, DiffOptions),
    /// Use the original source coordinates and any required ordered anchors.
    Anchored(DocumentPair<&'a forge_syntax::source::SourceVersion>, &'a [crate::LineAnchor]),
    /// Treat missing context as unknown.
    Fragment(&'a [&'a str], &'a [&'a str]),
}

/// Immutable result independent of any window or page.
#[derive(Clone, Default)]
pub struct Diff {
    pub(crate) rows: Arc<BTreeMap<PairId, Arc<state::Decisions>>>,
    /// Exact inputs and edit identities.
    pub(crate) files: Arc<BTreeMap<PairId, AnalysisHandle>>,
    /// One contiguous side-aware location table.
    pub(crate) locations: Arc<[Location]>,
    /// Accepted matches in deterministic traversal order.
    pub(crate) matches: Arc<[Correspondence]>,
    /// Local and optional scope-specific links.
    pub(crate) relationships: Arc<[Relationship]>,
    /// Ordered leaf changes and insertion anchors.
    pub(crate) spans: Arc<[Span]>,
    /// Coverage including missing sides.
    pub(crate) membership: Arc<BTreeMap<PairId, DocumentPair>>,
}

impl Diff {
    /// Keep the decisions alive for a single-file consumer after the enclosing
    /// comparison is gone. Overlay tables share the local decision allocations.
    pub(crate) fn attach(&mut self, store: Option<&crate::cache::AnalysisStore>, overlay: bool) -> Result<(), EngineError> {
        let charge = if let Some(store) = store {
            let bytes = self.result_bytes(overlay);
            Some(Arc::new(store.reserve_comparison(bytes).map_err(EngineError::Cache)?))
        } else {
            None
        };
        for (id, handle) in Arc::make_mut(&mut self.files) {
            if overlay {
                handle.retain_overlay(charge.clone());
            } else if let Some(rows) = self.rows.get(id) {
                handle.attach(rows.clone(), charge.clone());
            }
        }
        Ok(())
    }

    fn result_bytes(&self, overlay: bool) -> usize {
        use std::mem::{size_of, size_of_val};
        use crate::intraline::{LineComparison, IntralineResult, InlineRemoval};
        fn removed(lines: &[InlineRemoval]) -> usize {
            size_of_val(lines) + lines.iter().map(|item| item.text.fragment_bytes()).sum::<usize>()
        }
        fn decoration(row: &LineComparison) -> usize {
            size_of_val(row.spans.as_slice()) + row.inline.as_deref().map_or(0, removed)
        }
        let mut bytes = size_of::<Self>() + size_of_val(self.locations())
            + size_of_val(self.matches()) + size_of_val(self.spans()) + size_of_val(self.relationships())
            + self.files.len() * size_of::<(PairId, AnalysisHandle, PairId, DocumentPair, PairId, Arc<state::Decisions>)>();
        for relationship in self.relationships() {
            if let Relationship::Rename(_, _, references) = relationship {
                bytes += size_of_val(references.as_ref());
            }
        }
        if overlay { return bytes; }
        for rows in self.rows.values() {
            bytes += size_of_val(rows.reverse_rows.as_ref());
            bytes += size_of::<state::Decisions>() + size_of_val(rows.hunks.as_slice()) + size_of_val(rows.declarations.as_slice());
            for hunk in &rows.hunks {
                for lines in [&hunk.renamed, &hunk.structural].into_iter().flatten() {
                    bytes += size_of_val(lines.as_slice()) + lines.iter().map(decoration).sum::<usize>();
                }
                if let Some(run) = &hunk.replacement {
                    bytes += size_of_val(run.pairs.as_slice()) + size_of_val(run.removal.as_slice());
                    bytes += run.removal.iter().map(|line| removed(line)).sum::<usize>();
                    if let IntralineResult::Emphasis { old, new } = &run.emphasis {
                        bytes += size_of_val(old.as_slice()) + size_of_val(new.as_slice());
                        bytes += old.iter().chain(new).map(|ranges| size_of_val(ranges.as_slice())).sum::<usize>();
                    }
                }
            }
            bytes += size_of_val(rows.extractions.as_slice());
            for extraction in &rows.extractions {
                bytes += size_of_val(extraction.edits.as_slice()) + decoration(&extraction.replacement);
                bytes += extraction.moved.values().map(|row| size_of_val(row) + decoration(row)).sum::<usize>();
            }
            bytes += rows.comments.values().map(|row| size_of_val(row) + decoration(row)).sum::<usize>();
        }
        bytes
    }

    pub fn scope(&self) -> &BTreeMap<PairId, DocumentPair> {
        &self.membership
    }

    pub fn document(&self, id: PairId) -> Option<&crate::RawDiff> {
        self.files.get(&id).map(std::ops::Deref::deref)
    }

    pub fn handle(&self, id: PairId) -> Option<AnalysisHandle> {
        self.files.get(&id).cloned()
    }

    pub fn matches(&self) -> &[Correspondence] {
        &self.matches
    }

    pub fn locations(&self) -> &[Location] {
        &self.locations
    }

    /// Resolve the most specific matching owner and any independent displaced links.
    pub fn counterparts<'a>(&'a self, source: &Location) -> impl Iterator<Item = &'a Location> + use<'a> {
        let mut partners: Vec<&Location> = Vec::new();
        let mut end = 0;
        let mut parent_start = 0;
        let mut index = 0;
        while let Some(item) = self.matches.get(index) {
            let (input, output) = match source.side {
                SourceSide::Old => (&item.before, &item.after),
                SourceSide::New => (&item.after, &item.before),
            };
            if self.locations[input.clone()].iter().any(|range| range.overlaps(source)) {
                if index < end {
                    partners.truncate(parent_start);
                }
                parent_start = partners.len();
                partners.extend(&self.locations[output.clone()]);
                end = item.subtree_end;
                index += 1;
            } else {
                index = item.subtree_end;
            }
        }
        if partners.is_empty() {
            for span in self.spans.iter() {
                if let Span::Retained(a, b) = span {
                    if a.overlaps(source) {
                        partners.push(b);
                    } else if b.overlaps(source) {
                        partners.push(a);
                    }
                }
            }
        }
        // Each local location table ends in old/new row pairs sorted by the
        // old side. An overlay concatenates the tables in pair-id order and
        // shares their reverse indexes with the original comparisons.
        let mut base = 0;
        for (id, rows) in self.rows.iter() {
            let count = rows.reverse_rows.len();
            if count != 0 && self.membership[id].side(source.side) == Some(&source.document) {
                let first = rows.location_count - count * 2;
                let offsets = |index: usize| match source.side {
                    SourceSide::Old => {
                        let old = base + first + index * 2;
                        (old, old + 1)
                    }
                    SourceSide::New => {
                        let old = base + rows.reverse_rows[index];
                        (old + 1, old)
                    }
                };
                let mut low = 0;
                let mut high = count;
                while low < high {
                    let mid = low + (high - low) / 2;
                    if self.locations[offsets(mid).0].bytes.end < source.bytes.start {
                        low = mid + 1;
                    } else {
                        high = mid;
                    }
                }
                for index in low..count {
                    let (from, to) = offsets(index);
                    let range = &self.locations[from];
                    if range.bytes.start > source.bytes.end { break; }
                    let other = &self.locations[to];
                    if range.overlaps(source) && !partners.contains(&other) {
                        partners.push(other);
                    }
                }
                break;
            }
            base += rows.location_count;
        }
        let mut link = |a: &'a Location, b: &'a Location| {
            if a.overlaps(source) && !partners.contains(&b) {
                partners.push(b);
            } else if b.overlaps(source) && !partners.contains(&a) {
                partners.push(a);
            }
        };
        for relationship in self.relationships.iter() {
            match relationship {
                Relationship::Move(a, b) => link(a, b),
                Relationship::Rename(a, b, references) => {
                    link(a, b);
                    for (old, new) in references.iter() {
                        link(old, new);
                    }
                }
                Relationship::Extraction(old, helper, call) => {
                    link(old, helper);
                    link(old, call);
                }
            }
        }
        partners.into_iter()
    }

    pub fn spans(&self) -> &[Span] {
        &self.spans
    }

    pub fn relationships(&self) -> &[Relationship] {
        &self.relationships
    }
}

impl Location {
    fn overlaps(&self, other: &Self) -> bool {
        self.side == other.side && self.document == other.document
            && (self.bytes == other.bytes
                || (self.bytes.start < other.bytes.end && other.bytes.start < self.bytes.end)
                || (other.bytes.is_empty() && self.bytes.contains(&other.bytes.start)))
    }
}

impl From<EngineError> for ComparisonError {
    fn from(error: EngineError) -> Self {
        Self::Analysis(error)
    }
}

impl From<LoadError> for ComparisonError {
    fn from(error: LoadError) -> Self {
        Self::Load(error)
    }
}

impl std::fmt::Display for ComparisonError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Load(error) => std::fmt::Display::fmt(error, formatter),
            Self::Analysis(error) => std::fmt::Display::fmt(error, formatter),
            Self::InvalidRange => formatter.write_str("comparison range outside document"),
        }
    }
}

impl std::error::Error for ComparisonError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Load(error) => Some(error),
            Self::Analysis(error) => Some(error),
            Self::InvalidRange => None,
        }
    }
}

/// An exact source span or insertion point within a matched region.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Span {
    /// Shared leaf content.
    Retained(Location, Location),
    /// Old text with an optional zero-width new insertion point.
    Removed(Location, Option<Location>),
    /// New source range.
    Added(Location),
}

impl Comparison {
    /// Keep the charged analysis alive for a single-file view or write.
    pub async fn analyze_one(&self, priority: WorkPriority) -> Result<AnalysisHandle, EngineError> {
        let mut keys = self.documents().keys();
        let id = *keys.next().ok_or(EngineError::WorkerFailed)?;
        if keys.next().is_some() {
            return Err(EngineError::WorkerFailed);
        }
        self.analyze(&[id], priority).await?.handle(id).ok_or(EngineError::WorkerFailed)
    }
}
