use crate::{
    cache::AnalysisHandle,
    engine::{DiffEngine, EngineError},
    source::{Document, DocumentId, DocumentPair, LoadError, PairId, Snapshot},
};
use forge_syntax::profile::{Outcome, Profile};
use forge_syntax::{source::SourceSide, workers::WorkPriority};
use std::collections::{BTreeMap, BTreeSet};
use std::sync::{Arc, LazyLock};

/// Bound comparison work by changed bytes and their semantic dependents.
pub(crate) mod affected;

/// Build ordered matches and refine displaced proposals.
pub(crate) mod pipeline;

/// Exclusive claims over source ranges.
pub mod state;

/// Cache charged immutable facts by input and scope.
pub mod store;

/// Loaded file pair or validated membership across two snapshots.
#[derive(Clone)]
pub(crate) enum ComparisonInput {
    /// Single pair with canonical coordinates.
    Pair(DocumentPair<Document>),
    /// Caller-defined coordinates and optional cross-file scope.
    Snapshots {
        before: Snapshot,
        after: Snapshot,
        pairs: Arc<BTreeMap<PairId, DocumentPair>>,
    },
}

/// Lazy request over immutable sources.
#[derive(Clone)]
pub struct Comparison {
    /// Analysis services and admission.
    engine: Arc<DiffEngine>,
    input: ComparisonInput,
    /// Analysis policy shared by this request.
    options: DiffOptions,
    /// Execution policy independent of comparison identity.
    retention: CachePolicy,
}

/// Control retention without changing comparison semantics.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum CachePolicy {
    /// Publish new work for later reuse.
    #[default]
    Retain,
    /// Reuse cached work without retaining a new result for this reader.
    Transient,
}

impl Comparison {
    pub fn with_cache_policy(mut self, policy: CachePolicy) -> Self {
        self.retention = policy;
        self
    }

    pub fn documents(&self) -> &BTreeMap<PairId, DocumentPair> {
        // Only callers inspecting a loaded pair need the snapshot membership view.
        static BOTH: LazyLock<BTreeMap<PairId, DocumentPair>> = LazyLock::new(|| {
            BTreeMap::from([(PairId(0), DocumentPair::Both(DocumentId(0), DocumentId(0)))])
        });
        static CREATED: LazyLock<BTreeMap<PairId, DocumentPair>> =
            LazyLock::new(|| BTreeMap::from([(PairId(0), DocumentPair::Created(DocumentId(0)))]));
        static DELETED: LazyLock<BTreeMap<PairId, DocumentPair>> =
            LazyLock::new(|| BTreeMap::from([(PairId(0), DocumentPair::Deleted(DocumentId(0)))]));
        match &self.input {
            ComparisonInput::Pair(DocumentPair::Both(..)) => &BOTH,
            ComparisonInput::Pair(DocumentPair::Created(_)) => &CREATED,
            ComparisonInput::Pair(DocumentPair::Deleted(_)) => &DELETED,
            ComparisonInput::Snapshots { pairs, .. } => pairs,
        }
    }

    /// Keep the charged analysis alive for a single-file view or write.
    pub async fn analyze_one(&self, priority: WorkPriority) -> Result<AnalysisHandle, EngineError> {
        let id = if let ComparisonInput::Snapshots { pairs, .. } = &self.input {
            let mut keys = pairs.keys();
            let id = *keys.next().ok_or(EngineError::WorkerFailed)?;
            if keys.next().is_some() {
                return Err(EngineError::WorkerFailed);
            }
            id
        } else {
            PairId(0)
        };
        self.analyze(&[id], priority)
            .await?
            .handle(id)
            .ok_or(EngineError::WorkerFailed)
    }

    /// Validate the entire request before reading any document.
    pub async fn analyze(
        &self,
        ids: &[PairId],
        priority: WorkPriority,
    ) -> Result<Diff, ComparisonError> {
        let profile = self.engine.profile();
        let request = profile.measure("comparison.request");
        let result = async {
            let mut result = self.acquire(ids, priority, &profile).await?;
            if profile.enabled() {
                for handle in Arc::make_mut(&mut result.files).values_mut() {
                    handle.observe(profile.clone());
                }
            }
            Ok::<Diff, ComparisonError>(result)
        }
        .await;
        request.finish(
            match &result {
                Ok(_) => Outcome::Completed,
                Err(ComparisonError::Analysis(EngineError::Cancelled)) => Outcome::Cancelled,
                Err(_) => Outcome::Failed,
            },
            ids.len(),
            0,
        );
        result
    }

    /// Capture the requested sources without starting worker admission.
    pub(crate) fn new(
        engine: &Arc<DiffEngine>,
        input: ComparisonInput,
        options: DiffOptions,
    ) -> Self {
        Self {
            engine: engine.clone(),
            input,
            options,
            retention: CachePolicy::Retain,
        }
    }

    async fn acquire(
        &self,
        ids: &[PairId],
        priority: WorkPriority,
        profile: &Profile,
    ) -> Result<Diff, ComparisonError> {
        match &self.input {
            ComparisonInput::Pair(pair) => {
                if !ids.is_empty() && ids != [PairId(0)] {
                    return Err(LoadError::Invalid.into());
                }
                self.engine.check_open()?;
                if ids.is_empty() {
                    return Ok(Diff::default());
                }
                let local = store::local(self, pair.as_ref(), priority, profile).await?;
                Ok((*local).clone())
            }
            ComparisonInput::Snapshots {
                before,
                after,
                pairs,
            } => {
                let scope: BTreeSet<_> = ids.iter().copied().collect();
                if scope.len() != ids.len() || scope.iter().any(|id| !pairs.contains_key(id)) {
                    return Err(LoadError::Invalid.into());
                }
                self.engine.check_open()?;
                let sources = scope
                    .into_iter()
                    .map(|id| {
                        let pair = pairs[&id];
                        let load = profile.measure("comparison.load");
                        let documents = match pair {
                            DocumentPair::Both(old, new) => DocumentPair::Both(
                                &before.documents()[&old],
                                &after.documents()[&new],
                            ),
                            DocumentPair::Created(new) => {
                                DocumentPair::Created(&after.documents()[&new])
                            }
                            DocumentPair::Deleted(old) => {
                                DocumentPair::Deleted(&before.documents()[&old])
                            }
                        };
                        load.finish(Outcome::Completed, 1, documents.bytes());
                        (id, pair, documents)
                    })
                    .collect();
                store::acquire(self, sources, priority, profile).await
            }
        }
    }
}

/// Bound the relationship search explicitly.
#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
pub enum MatchingScope {
    /// Resolve within each logical pair only.
    #[default]
    Document,
    /// Resolve across the requested pairs after local comparison.
    Snapshot,
}

/// Select source capabilities independently of the renderer.
#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
pub enum MatchingMode {
    /// Normalize available syntax and fill unmatched regions lexically.
    #[default]
    Automatic,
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
    /// Snapshot rejected the request.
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

/// Links between displaced source ranges.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Relationship {
    /// Displaced source and destination.
    Move(Location, Location),
    /// Names of one declaration transferred between documents.
    Rename(Location, Location),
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
    Anchored(
        DocumentPair<&'a forge_syntax::source::SourceVersion>,
        &'a [crate::LineAnchor],
    ),
    /// Treat missing context as unknown.
    Fragment(&'a [&'a str], &'a [&'a str]),
}

/// Immutable result independent of any window or page.
#[derive(Clone, Default)]
pub struct Diff {
    pub(crate) rows: Arc<BTreeMap<PairId, Arc<state::Decisions>>>,
    /// Exact inputs and edit identities.
    pub(crate) files: Arc<BTreeMap<PairId, AnalysisHandle>>,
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
    pub(crate) fn attach(&mut self, store: Option<&crate::cache::AnalysisStore>, overlay: bool) {
        // Exact-only results have no decision allocations beyond the charged raw handle.
        if self.rows.is_empty() {
            return;
        }
        let charge = store.map(|store| Arc::new(store.charge_result(self.result_bytes(overlay))));
        for (id, handle) in Arc::make_mut(&mut self.files) {
            if overlay {
                handle.retain_overlay(charge.clone());
            } else if let Some(rows) = self.rows.get(id) {
                handle.attach(rows.clone(), charge.clone());
            }
        }
    }

    fn result_bytes(&self, overlay: bool) -> usize {
        use crate::intraline::{InlineRemoval, IntralineResult, LineComparison};
        use std::mem::{size_of, size_of_val};
        fn removed(lines: &[InlineRemoval]) -> usize {
            size_of_val(lines)
                + lines
                    .iter()
                    .map(|item| item.text.fragment_bytes())
                    .sum::<usize>()
        }
        fn decoration(row: &LineComparison) -> usize {
            size_of_val(row.spans.as_slice()) + row.inline.as_deref().map_or(0, removed)
        }
        let mut bytes = size_of::<Self>()
            + size_of_val(self.spans())
            + size_of_val(self.relationships())
            + self.files.len()
                * size_of::<(
                    PairId,
                    AnalysisHandle,
                    PairId,
                    DocumentPair,
                    PairId,
                    Arc<state::Decisions>,
                )>();
        if overlay {
            return bytes;
        }
        for rows in self.rows.values() {
            bytes += size_of::<state::Decisions>()
                + size_of_val(rows.hunks.as_slice())
                + size_of_val(rows.declarations.as_slice());
            for hunk in &rows.hunks {
                for lines in [&hunk.renamed, &hunk.structural].into_iter().flatten() {
                    bytes +=
                        size_of_val(lines.as_slice()) + lines.iter().map(decoration).sum::<usize>();
                }
                if let Some(run) = &hunk.replacement {
                    bytes +=
                        size_of_val(run.pairs.as_slice()) + size_of_val(run.removal.as_slice());
                    bytes += run.removal.iter().map(|line| removed(line)).sum::<usize>();
                    if let IntralineResult::Emphasis { old, new } = &run.emphasis {
                        bytes += size_of_val(old.as_slice()) + size_of_val(new.as_slice());
                        bytes += old
                            .iter()
                            .chain(new)
                            .map(|ranges| size_of_val(ranges.as_slice()))
                            .sum::<usize>();
                    }
                }
            }
            bytes += size_of_val(rows.extractions.as_slice());
            for extraction in &rows.extractions {
                bytes +=
                    size_of_val(extraction.edits.as_slice()) + decoration(&extraction.replacement);
                bytes += extraction
                    .moved
                    .values()
                    .map(|row| size_of_val(row) + decoration(row))
                    .sum::<usize>();
            }
            bytes += rows
                .comments
                .values()
                .map(|row| size_of_val(row) + decoration(row))
                .sum::<usize>();
        }
        bytes
    }

    pub fn document(&self, id: PairId) -> Option<&crate::RawDiff> {
        self.files.get(&id).map(std::ops::Deref::deref)
    }

    pub fn handle(&self, id: PairId) -> Option<AnalysisHandle> {
        self.files.get(&id).cloned()
    }

    pub fn spans(&self) -> &[Span] {
        &self.spans
    }

    pub fn relationships(&self) -> &[Relationship] {
        &self.relationships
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

