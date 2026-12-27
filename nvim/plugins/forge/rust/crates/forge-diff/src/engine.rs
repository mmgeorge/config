//! Shared comparisons retain admission until native work exits, independently of waiting callers.

use crate::comparison::{
    CachePolicy, Comparison, ComparisonError, ComparisonInput, Diff, DiffOptions, Input,
    MatchingMode, pipeline,
    state::ComparisonContext,
    store::ComparisonKey,
};
use crate::source::{DocumentId, DocumentPair, LoadError, PairId, Snapshot};
use forge_syntax::profile::{Outcome, Profile};
use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;
use std::time::Duration;

use crate::cache::{AnalysisHandle, AnalysisStore};
use crate::raw::compute_anchored_hunks;
use forge_syntax::source::{Representation, SourceError, SourceVersion};
use forge_syntax::syntax::{LanguageCapability, ParsedSource, SyntaxError, SyntaxLanguage};
use forge_syntax::workers::{
    Admission, AnalysisPool, JobError, JobRequest, PoolError, PoolUsage, SharedJobs, WorkBudget,
    WorkPriority, WorkStop,
};

/// Select line matching or declare the syntax snapshots used to partition it.
#[derive(Clone)]
pub(crate) enum DiffMatcher {
    /// Match lines across the complete comparison.
    Lines,
    /// Partition on declarations or normalized units from the exact source pair.
    Syntax {
        /// Baseline syntax.
        old: Arc<ParsedSource>,
        /// Proposed syntax.
        new: Arc<ParsedSource>,
    },
}

impl DiffMatcher {
    fn for_source(
        source: &DocumentPair<SourceVersion>,
        old: Option<Arc<ParsedSource>>,
        new: Option<Arc<ParsedSource>>,
    ) -> Self {
        match (old, new) {
            (Some(old), Some(new))
                if old.source_identity() == source.old().identity()
                    && new.source_identity() == source.new_side().identity()
                    && old.language() == new.language()
                    && old.source_identity().representation != Representation::DisplayOnly
                    && new.source_identity().representation != Representation::DisplayOnly
                    && (old.language().has_query(LanguageCapability::Declarations)
                        || old.language().has_query(LanguageCapability::Units)) =>
            {
                Self::Syntax { old, new }
            }
            _ => Self::Lines,
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum EngineError {
    InvalidRange,
    Load(LoadError),
    Closed,
    Cancelled,
    Deadline,
    WorkerFailed,
    Pool(PoolError),
    /// A declaration cut lies outside its source or preceding boundary.
    Partition(SourceError),
}

impl std::fmt::Display for EngineError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "{self:?}")
    }
}

impl std::error::Error for EngineError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Load(error) => Some(error),
            _ => None,
        }
    }
}

#[derive(Clone, Copy, Debug)]
pub struct EngineUsage {
    pub active_jobs: usize,
    pub pool: PoolUsage,
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct EngineShutdown {
    pub unfinished_jobs: usize,
    pub unfinished_workers: usize,
}

impl From<JobError> for EngineError {
    fn from(error: JobError) -> Self {
        match error {
            JobError::Closed => Self::Closed,
            JobError::Stopped(reason) => engine_stop(reason),
            JobError::WorkerFailed => Self::WorkerFailed,
            JobError::Pool(error) => Self::Pool(error),
        }
    }
}

impl From<LoadError> for EngineError {
    fn from(error: LoadError) -> Self {
        Self::Load(error)
    }
}

impl From<ComparisonError> for EngineError {
    fn from(error: ComparisonError) -> Self {
        match error {
            ComparisonError::Analysis(error) => error,
            ComparisonError::Load(error) => Self::Load(error),
            ComparisonError::InvalidRange => Self::InvalidRange,
        }
    }
}

pub struct DiffEngine {
    syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
    cache: Arc<AnalysisStore>,
    jobs: Arc<SharedJobs<Arc<ComparisonKey>, Arc<Diff>, EngineError>>,
    pool: Arc<AnalysisPool>,
}

impl DiffEngine {
    pub fn new(
        cache: Arc<AnalysisStore>,
        syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
        pool: Arc<AnalysisPool>,
    ) -> Arc<Self> {
        Arc::new(Self {
            jobs: SharedJobs::new(Arc::clone(&pool)),
            cache,
            syntax,
            pool,
        })
    }

    /// A declaration anchor already proves identity. Only the proposed text is visible.
    pub fn paired_emphasis(old: &str, new: &str) -> Result<Vec<std::ops::Range<usize>>, crate::intraline::FallbackReason> {
        crate::intraline::proposed_emphasis(Default::default(), old, new)
    }

    pub fn prepare(
        self: &Arc<Self>,
        before: Snapshot,
        after: Snapshot,
        pairs: Vec<(PairId, DocumentPair)>,
        options: DiffOptions,
    ) -> Result<Comparison, LoadError> {
        let mut members = BTreeMap::new();
        let mut left = BTreeSet::new();
        let mut right = BTreeSet::new();
        for (id, pair) in pairs {
            use forge_syntax::source::SourceSide;
            if members.insert(id, pair).is_some()
                || pair
                    .side(SourceSide::Old)
                    .is_some_and(|old| !before.documents().contains_key(old) || !left.insert(*old))
                || pair
                    .side(SourceSide::New)
                    .is_some_and(|new| !after.documents().contains_key(new) || !right.insert(*new))
            {
                return Err(LoadError::Invalid);
            }
        }
        Ok(Comparison::new(
            self,
            ComparisonInput::Snapshots {
                before,
                after,
                pairs: Arc::new(members),
            },
            options,
        ))
    }

    /// Schedule exact edits on the shared pool without interpreting their contents.
    pub async fn exact(
        self: &Arc<Self>,
        source: DocumentPair<SourceVersion>,
        priority: WorkPriority,
    ) -> Result<AnalysisHandle, EngineError> {
        self.check_open()?;
        let profile = self.profile();
        let diff = self
            .schedule(
                ComparisonKey::exact(&source),
                priority,
                CachePolicy::Retain,
                &profile,
                move |engine, budget| exact(Some(engine), source.as_ref(), budget),
            )
            .await?;
        let mut handle = diff.handle(PairId(0)).ok_or(EngineError::WorkerFailed)?;
        if profile.enabled() {
            handle.observe(profile);
        }
        Ok(handle)
    }

    /// Inline callers already hold worker admission. Never wait on the same pool.
    pub fn analyze_inline(input: Input<'_>, budget: &WorkBudget) -> Result<Diff, ComparisonError> {
        budget.check().map_err(engine_stop)?;
        let options = DiffOptions {
            mode: MatchingMode::Lines,
            ..Default::default()
        };
        let mut result = match input {
            Input::Exact(pair) => exact(None, pair, budget)?,
            Input::Anchored(pair, anchors) => {
                let raw = compute_anchored_hunks(pair.map(Clone::clone), anchors)
                    .map_err(EngineError::Partition)?;
                let context = ComparisonContext {
                    engine: None,
                    container: None,
                    syntax: [None, None],
                    budget,
                    options,
                    pair: pair.map(|_| DocumentId(0)),
                };
                pipeline::analyze(&context, AnalysisHandle::owned(raw, None))?
            }
            Input::Documents(pair, options) => {
                use forge_syntax::source::SourceSide;
                let languages = [SourceSide::Old, SourceSide::New]
                    .map(|side| pair.side(side).and_then(|doc| doc.language));
                let source = pair.map(|document| document.source.clone());
                analyze_local(None, source, &languages, options, budget, None)?
            }
            Input::Fragment(before, after) => {
                let version = |lines: &[&str]| {
                    let mut text = lines.join("\n");
                    if !lines.is_empty() {
                        text.push('\n');
                    }
                    SourceVersion::new(text.into_bytes(), Representation::Raw)
                        .map_err(EngineError::Partition)
                };
                analyze_local(
                    None,
                    DocumentPair::Both(version(before)?, version(after)?),
                    &[None, None],
                    options,
                    budget,
                    None,
                )?
            }
        };
        result.attach(None, false);
        budget.check().map_err(engine_stop)?;
        Ok(result)
    }

    pub fn profile(&self) -> Profile {
        self.syntax.profile()
    }

    pub(crate) fn cached(&self, key: &ComparisonKey) -> Result<Option<Arc<Diff>>, EngineError> {
        self.check_open()?;
        Ok(self.cache.comparison(key))
    }

    pub(crate) fn check_open(&self) -> Result<(), EngineError> {
        if self.jobs.closed() {
            return Err(EngineError::Closed);
        }
        Ok(())
    }

    /// Reuse a cached comparison, or share one worker job with callers of the same key.
    pub(crate) async fn schedule(
        self: &Arc<Self>,
        key: ComparisonKey,
        priority: WorkPriority,
        retention: CachePolicy,
        profile: &Profile,
        compare: impl FnOnce(&Self, &WorkBudget) -> Result<Diff, EngineError> + Clone + Send + 'static,
    ) -> Result<Arc<Diff>, EngineError> {
        let key = Arc::new(key);
        let lookup = profile.measure("comparison.cache");
        let mut budget = WorkBudget::new(None);
        budget.profile = profile.child();
        let demand = JobRequest {
            priority,
            retain: retention == CachePolicy::Retain,
            budget,
        };
        let work = {
            let engine = Arc::clone(self);
            let overlay = key.is_overlay();
            move |budget: &WorkBudget| {
                budget.check().map_err(engine_stop)?;
                let mut diff = compare(&engine, budget)?;
                budget.check().map_err(engine_stop)?;
                diff.attach(Some(&engine.cache), overlay);
                Ok(Arc::new(diff))
            }
        };
        let publish = {
            let (cache, key) = (Arc::clone(&self.cache), Arc::clone(&key));
            move |diff: &Arc<Diff>, priority: WorkPriority| {
                cache.publish(key, diff.clone(), priority == WorkPriority::Speculative)
            }
        };
        let admission = self
            .jobs
            .admit(&key, &demand, || self.cache.comparison(&key), work, publish)
            .await?;
        let (disposition, waiter) = match admission {
            Admission::Ready(diff) => {
                lookup.finish(Outcome::Hit, 1, 0);
                return Ok(diff);
            }
            Admission::Started(waiter) => (Outcome::Completed, waiter),
            Admission::Joined(waiter) => (Outcome::Joined, waiter),
        };
        lookup.finish(disposition, 1, 0);
        let waiting = waiter.profile().child().measure("comparison.wait");
        let result = waiter.result().await;
        let outcome = if result.is_ok() {
            disposition
        } else {
            Outcome::Failed
        };
        waiting.finish(outcome, 1, 0);
        result
    }

    /// Analyze one source pair on its admitted worker.
    pub(crate) fn compare_local(
        &self,
        source: DocumentPair<SourceVersion>,
        languages: [Option<SyntaxLanguage>; 2],
        mode: MatchingMode,
        budget: &WorkBudget,
    ) -> Result<Diff, EngineError> {
        let options = DiffOptions {
            mode,
            ..Default::default()
        };
        analyze_local(Some(self), source, &languages, options, budget, None)
    }

    /// Closes new admission. Accepted native work remains owned until it actually exits.
    pub fn close(&self) {
        self.jobs.close();
    }

    /// Closes admission and reports native jobs and unjoined threads remaining at the deadline.
    pub async fn shutdown(&self, deadline: Duration) -> EngineShutdown {
        self.close();
        let expires = tokio::time::Instant::now() + deadline;
        // Jobs that outlive the deadline are reported below.
        let _ = tokio::time::timeout_at(expires, self.jobs.finished()).await;
        let remaining = expires.saturating_duration_since(tokio::time::Instant::now());
        let pool = self.pool.shutdown(remaining).await;
        EngineShutdown {
            unfinished_jobs: self.usage().active_jobs.max(pool.usage.admitted_jobs),
            unfinished_workers: pool.unfinished_workers,
        }
    }

    pub fn usage(&self) -> EngineUsage {
        EngineUsage {
            active_jobs: self.jobs.active(),
            pool: self.pool.usage(),
        }
    }
}

/// Analyze an embedded pair on the current worker, never waiting on its own pool.
pub fn embedded(
    parent: &ComparisonContext<'_>,
    source: DocumentPair<SourceVersion>,
    language: forge_syntax::syntax::SyntaxLanguage,
    container: forge_syntax::syntax::normalized::Text,
) -> Result<Arc<Diff>, EngineError> {
    let languages = [Some(language); 2];
    let options = DiffOptions::default();
    let key = ComparisonKey::local(&source, languages, options.mode);
    // Documentation gives unlabeled fences a default language, unlike standalone Markdown.
    let reusable = parent
        .engine
        .filter(|_| container == forge_syntax::syntax::normalized::Text::Code);
    if let Some(engine) = reusable
        && let Some(found) = engine.cached(&key)?
    {
        return Ok(found);
    }
    let mut diff = analyze_local(
        parent.engine,
        source,
        &languages,
        options,
        parent.budget,
        Some(container),
    )?;
    diff.attach(parent.engine.map(|engine| &*engine.cache), false);
    let diff = Arc::new(diff);
    if let Some(engine) = reusable {
        engine.cache.publish(Arc::new(key), diff.clone(), true);
    }
    Ok(diff)
}

fn exact(
    engine: Option<&DiffEngine>,
    source: DocumentPair<&SourceVersion>,
    budget: &WorkBudget,
) -> Result<Diff, EngineError> {
    let raw = pipeline::exact(source, DiffMatcher::Lines, budget)?;
    let charge = engine.map(|engine| engine.cache.charge_raw(&raw));
    let handle = AnalysisHandle::owned(raw, charge);
    let membership = source.map(|_| DocumentId(0));
    Ok(Diff {
        files: Arc::new(BTreeMap::from([(PairId(0), handle)])),
        membership: Arc::new(BTreeMap::from([(PairId(0), membership)])),
        ..Diff::default()
    })
}

fn analyze_local(
    engine: Option<&DiffEngine>,
    source: DocumentPair<SourceVersion>,
    languages: &[Option<SyntaxLanguage>; 2],
    options: DiffOptions,
    budget: &WorkBudget,
    container: Option<forge_syntax::syntax::normalized::Text>,
) -> Result<Diff, EngineError> {
    use forge_syntax::source::SourceSide;
    let pair = source.as_ref().map(|_| DocumentId(0));
    let mut roots = [None, None];
    if options.mode == MatchingMode::Automatic
        && source.old().identity().content_hash != source.new_side().identity().content_hash
        && !source.display_only()
    {
        for (index, side) in [SourceSide::Old, SourceSide::New].into_iter().enumerate() {
            let (Some(version), Some(language)) = (source.side(side), languages[index]) else {
                continue;
            };
            let parsed = match engine {
                Some(engine) => engine
                    .syntax
                    .parse_inline(version.clone(), language, budget),
                None => ParsedSource::standalone(version.clone(), language, budget),
            };
            roots[index] = match parsed {
                Ok(root) => Some(root),
                Err(SyntaxError::Cancelled) => return Err(EngineError::Cancelled),
                Err(SyntaxError::Deadline) => return Err(EngineError::Deadline),
                Err(SyntaxError::Closed) => return Err(EngineError::Closed),
                Err(SyntaxError::Pool(error)) => return Err(EngineError::Pool(error)),
                Err(_) => None,
            };
        }
    }
    let matcher = DiffMatcher::for_source(&source, roots[0].clone(), roots[1].clone());
    let raw = pipeline::exact(source.as_ref(), matcher, budget)?;
    let charge = engine.map(|engine| engine.cache.charge_raw(&raw));
    let mut handle = AnalysisHandle::owned(raw, charge);
    handle.remember_roots(
        roots
            .each_ref()
            .map(|root| root.as_ref().map(Arc::downgrade).unwrap_or_default()),
    );
    let context = ComparisonContext {
        engine,
        container,
        syntax: [roots[0].as_deref(), roots[1].as_deref()],
        budget,
        options,
        pair,
    };
    Ok(pipeline::analyze(&context, handle)?)
}

fn engine_stop(reason: WorkStop) -> EngineError {
    match reason {
        WorkStop::Cancelled => EngineError::Cancelled,
        WorkStop::Deadline => EngineError::Deadline,
    }
}
