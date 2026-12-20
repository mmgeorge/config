//! Shared comparisons retain admission until native work exits, independently of waiting callers.

use std::collections::{HashMap, BTreeMap, BTreeSet};
use crate::source::{DocumentPair, Document, DocumentId, PairId, Snapshot, LoadError};
use crate::comparison::{Comparison, ComparisonError, DiffOptions, MatchingMode, Diff, Input, CachePolicy,
    pipeline, state::ComparisonContext, store::{self, ComparisonKey, ComparisonStore}};
use forge_syntax::profile::{Profile, Outcome};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use tokio::sync::{Notify, watch};

use crate::cache::{
    AnalysisBytes, AnalysisHandle, AnalysisKey, AnalysisStore, CacheError,
    CacheUsage, MatcherKey,
};
use crate::raw::{RawDiff, RawHunk, compute_anchored_hunks};
use forge_syntax::source::{Representation, SourceError, SourceVersion};
use forge_syntax::syntax::{LanguageCapability, ParsedSource, SyntaxError};
use forge_syntax::workers::{
    AnalysisPool, PoolError, PoolUsage, WorkBudget, WorkPriority, WorkStop, WorkTicket,
};

pub(crate) const MAX_ANALYSIS_CONSUMERS: usize = 64;

#[derive(Clone)]
pub(crate) enum DiffRequest {
    Local(DocumentPair<SourceVersion>),
    Overlay(Arc<[Arc<Diff>]>),
}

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

    fn key(&self) -> MatcherKey {
        match self {
            Self::Lines => MatcherKey::Lines,
            Self::Syntax { old, .. } => MatcherKey::Syntax(old.language()),
        }
    }
}

#[derive(Clone, Debug)]
pub enum EngineError {
    InvalidRange,
    Load(LoadError),
    Busy,
    ConsumerLimit,
    Closed,
    Cancelled,
    Deadline,
    WorkerFailed,
    WorkerResultClosed(watch::error::RecvError),
    Pool(PoolError),
    Cache(CacheError),
    /// A declaration cut lies outside its source or preceding boundary.
    Partition(SourceError),
}

impl PartialEq for EngineError {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Load(left), Self::Load(right)) => left == right,
            (Self::Pool(left), Self::Pool(right)) => left == right,
            (Self::Cache(left), Self::Cache(right)) => left == right,
            (Self::Partition(left), Self::Partition(right)) => left == right,
            // A watch receive error has just one outcome, closure of the sender.
            _ => std::mem::discriminant(self) == std::mem::discriminant(other),
        }
    }
}

impl Eq for EngineError {}

impl std::fmt::Display for EngineError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "{self:?}")
    }
}

impl std::error::Error for EngineError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Load(error) => Some(error),
            Self::WorkerResultClosed(source) => Some(source),
            _ => None,
        }
    }
}

#[derive(Clone, Copy, Debug)]
pub struct EngineUsage {
    pub active_jobs: usize,
    pub cache: CacheUsage,
    pub pool: PoolUsage,
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct EngineShutdown {
    pub unfinished_jobs: usize,
    pub unfinished_workers: usize,
}

type ComputeDiff =
    dyn Fn(DocumentPair<SourceVersion>, DiffMatcher, &WorkBudget) -> Result<RawDiff, EngineError> + Send + Sync;

pub struct DiffEngine {
    syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
    comparisons: ComparisonStore,
    state: Mutex<EngineState>,
    completed: Notify,
    max_jobs: usize,
    pool: Arc<AnalysisPool>,
    compute: Arc<ComputeDiff>,
}

struct EngineState {
    job: HashMap<Arc<ComparisonKey>, Arc<AnalysisJob>>,
    closed: bool,
}

struct AnalysisJob {
    consumer: AtomicUsize,
    retaining: AtomicUsize,
    profile: Profile,
    result: watch::Sender<Option<Result<Arc<Diff>, EngineError>>>,
    schedule: Mutex<AnalysisSchedule>,
}

struct AnalysisSchedule {
    priority: WorkPriority,
    ticket: WorkTicket,
}

struct AnalysisInterest {
    retention: CachePolicy,
    job: Arc<AnalysisJob>,
    pool: Arc<AnalysisPool>,
}

struct AnalysisWork {
    // Drop input bytes before the completion guard releases their reservation.
    request: DiffRequest,
    completion: AnalysisCompletion,
}

struct AnalysisCompletion {
    engine: Arc<DiffEngine>,
    key: Arc<ComparisonKey>,
    job: Arc<AnalysisJob>,
    published: bool,
    budget: WorkBudget,
}

impl From<LoadError> for EngineError {
    fn from(error: LoadError) -> Self { Self::Load(error) }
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

impl DiffEngine {
    pub fn new(
        cache: Arc<AnalysisStore>, syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
        pool: Arc<AnalysisPool>, max_jobs: usize,
    ) -> Arc<Self> {
        Arc::new(Self {
            comparisons: ComparisonStore { budget: cache },
            state: Mutex::new(EngineState { job: HashMap::new(), closed: false }),
            completed: Notify::new(), max_jobs, syntax, pool, compute: Arc::new(compute_comparison),
        })
    }

    pub fn prepare(
        self: &Arc<Self>, before: Snapshot, after: Snapshot,
        pairs: Vec<(PairId, DocumentPair)>, options: DiffOptions,
    ) -> Result<Comparison, LoadError> {
        let mut members = BTreeMap::new();
        let mut left = BTreeSet::new();
        let mut right = BTreeSet::new();
        for (id, pair) in pairs {
            use forge_syntax::source::SourceSide;
            if members.insert(id, pair).is_some()
                || pair.side(SourceSide::Old).is_some_and(|old| !before.documents().contains_key(old) || !left.insert(*old))
                || pair.side(SourceSide::New).is_some_and(|new| !after.documents().contains_key(new) || !right.insert(*new))
            {
                return Err(LoadError::Invalid);
            }
        }
        Ok(Comparison {
            engine: self.clone(), before, after, pairs: Arc::new(members), options,
            retention: CachePolicy::Retain, roots: Default::default(),
        })
    }

    pub async fn compare_documents(
        self: &Arc<Self>, before: Document, after: Document, options: DiffOptions,
    ) -> Result<Diff, ComparisonError> {
        let id = DocumentId(0);
        self.prepare(Snapshot::new(vec![(id, before)], None)?, Snapshot::new(vec![(id, after)], None)?,
            vec![(PairId(0), DocumentPair::Both(id, id))], options)?
            .analyze(&[PairId(0)], WorkPriority::Visible).await
    }

    pub fn update(
        self: &Arc<Self>, previous: &Comparison, before: Snapshot, after: Snapshot,
        pairs: Vec<(PairId, DocumentPair)>,
    ) -> Result<Comparison, LoadError> {
        if !Arc::ptr_eq(self, &previous.engine) {
            return Err(LoadError::Invalid);
        }
        let next = self.prepare(before, after, pairs, previous.options)?.with_cache_policy(previous.retention);
        let previous = previous.roots.lock().expect("comparison roots poisoned");
        next.roots.lock().expect("comparison roots poisoned").extend(
            next.pairs.keys().filter_map(|id| previous.get(id).map(|roots| (*id, roots.clone()))),
        );
        Ok(next)
    }

    /// Inline callers already hold worker admission. Never wait on the same pool.
    pub fn analyze_inline(input: Input<'_>, budget: &WorkBudget) -> Result<Diff, ComparisonError> {
        budget.check().map_err(engine_stop)?;
        let options = DiffOptions { mode: MatchingMode::Lines, ..Default::default() };
        let mut result = match input {
            Input::Exact(pair) => {
                let raw = pipeline::exact(pair, DiffMatcher::Lines, budget)?;
                let membership = pair.map(|_| DocumentId(0));
                Diff {
                    files: Arc::new(BTreeMap::from([(PairId(0), AnalysisHandle::owned(raw, None))])),
                    membership: Arc::new(BTreeMap::from([(PairId(0), membership)])),
                    ..Diff::default()
                }
            }
            Input::Anchored(pair, anchors) => {
                let raw = compute_anchored_hunks(pair.map(Clone::clone), anchors).map_err(EngineError::Partition)?;
                let context = ComparisonContext { engine: None, container: None, syntax: [None, None], budget, options, pair: pair.map(|_| DocumentId(0)) };
                pipeline::analyze(&context, AnalysisHandle::owned(raw, None))?
            }
            Input::Documents(pair, options) => {
                use forge_syntax::source::SourceSide;
                let languages = [SourceSide::Old, SourceSide::New].map(|side| pair.side(side).and_then(|doc| doc.language));
                let source = match pair {
                    DocumentPair::Both(a, b) => DocumentPair::Both(a.loaded()?.clone(), b.loaded()?.clone()),
                    DocumentPair::Created(b) => DocumentPair::Created(b.loaded()?.clone()),
                    DocumentPair::Deleted(a) => DocumentPair::Deleted(a.loaded()?.clone()),
                };
                analyze_local(None, source, &languages, options, budget, None)?
            }
            Input::Fragment(before, after) => {
                let version = |lines: &[&str]| {
                    let mut text = lines.join("\n");
                    if !lines.is_empty() { text.push('\n'); }
                    SourceVersion::new(text.into_bytes(), Representation::Raw).map_err(EngineError::Partition)
                };
                analyze_local(None, DocumentPair::Both(version(before)?, version(after)?), &[None, None], options, budget, None)?
            }
        };
        result.attach(None, false)?;
        budget.check().map_err(engine_stop)?;
        Ok(result)
    }

    pub(crate) async fn refresh_root(
        &self, previous: Arc<ParsedSource>, source: &SourceVersion,
        priority: WorkPriority,
    ) -> Result<(), EngineError> {
        let request = forge_syntax::syntax::ParseRequest {
            language: previous.language(), source: source.clone(), priority, deadline: None,
        };
        match self.syntax.update(previous, request).await {
            Ok(_) | Err(SyntaxError::Language(_) | SyntaxError::Query(_)) => Ok(()),
            Err(SyntaxError::Cancelled) => Err(EngineError::Cancelled),
            Err(SyntaxError::Deadline) => Err(EngineError::Deadline),
            Err(SyntaxError::Closed) => Err(EngineError::Closed),
            Err(SyntaxError::Pool(error)) => Err(EngineError::Pool(error)),
            Err(_) => Err(EngineError::WorkerFailed),
        }
    }

    pub(crate) fn profile(&self) -> Profile {
        self.syntax.profile()
    }

    pub(crate) fn cached(&self, key: &ComparisonKey) -> Result<Option<Arc<Diff>>, EngineError> {
        self.check_open()?;
        Ok(self.comparisons.budget.comparison(key))
    }

    pub(crate) fn check_open(&self) -> Result<(), EngineError> {
        if self.state.lock().expect("diff engine state poisoned").closed {
            return Err(EngineError::Closed);
        }
        Ok(())
    }

    pub(crate) async fn schedule(
        self: &Arc<Self>, key: Arc<ComparisonKey>, request: DiffRequest,
        priority: WorkPriority, retention: CachePolicy, profile: &Profile,
    ) -> Result<Arc<Diff>, EngineError> {
        loop {
            let changed = self.pool.admission_changed();
            tokio::pin!(changed);
            changed.as_mut().enable();
            match self.compare_admitted(key.clone(), request.clone(), priority, retention, profile).await {
                Err(EngineError::Busy) if self.max_jobs > 0 => changed.await,
                Err(EngineError::Pool(PoolError::Busy)) => changed.await,
                result => return result,
            }
        }
    }

    async fn compare_admitted(
        self: &Arc<Self>, key: Arc<ComparisonKey>, request: DiffRequest,
        priority: WorkPriority, retention: CachePolicy, profile: &Profile,
    ) -> Result<Arc<Diff>, EngineError> {
        let lookup = profile.measure("comparison.cache");
        let retain = usize::from(retention == CachePolicy::Retain);
        // Admit one immutable job or join its existing consumers.
        let (interest, mut result, work) = {
            let mut state = self.state.lock().expect("diff engine state poisoned");
            if state.closed {
                return Err(EngineError::Closed);
            }
            if let Some(handle) = self.comparisons.budget.comparison(&key) {
                drop(state);
                lookup.finish(Outcome::Hit, 1, 0);
                return Ok(handle);
            }
            if let Some(job) = state.job.get(&key) {
                drop(request);
                job.consumer
                    .try_update(Ordering::AcqRel, Ordering::Acquire, |consumer| {
                        (consumer > 0 && consumer < MAX_ANALYSIS_CONSUMERS).then(|| consumer + 1)
                    })
                    .map_err(|consumer| {
                        if consumer == 0 {
                            EngineError::Busy
                        } else {
                            EngineError::ConsumerLimit
                        }
                    })?;
                job.retaining.fetch_add(retain, Ordering::AcqRel);
                (
                    AnalysisInterest {
                        retention,
                        job: Arc::clone(job),
                        pool: Arc::clone(&self.pool),
                    },
                    job.result.subscribe(),
                    None,
                )
            } else {
                if state.job.len() >= self.max_jobs {
                    return Err(EngineError::Busy);
                }
                let bytes = match &request {
                    DiffRequest::Local(source) => reservation_bytes(source).source,
                    DiffRequest::Overlay(_) => 0,
                };
                let mut budget = WorkBudget::new(bytes, None);
                budget.profile = profile.child();
                let permit = self
                    .pool
                    .reserve(priority, budget.clone())
                    .map_err(EngineError::Pool)?;
                let (sender, receiver) = watch::channel(None);
                let job = Arc::new(AnalysisJob {
                    consumer: AtomicUsize::new(1),
                    retaining: AtomicUsize::new(retain),
                    profile: budget.profile(),
                    result: sender,
                    schedule: Mutex::new(AnalysisSchedule {
                        priority,
                        ticket: permit.ticket(),
                    }),
                });
                state.job.insert(key.clone(), Arc::clone(&job));
                let work = AnalysisWork {
                    request,
                    completion: AnalysisCompletion {
                        engine: Arc::clone(self),
                        key,
                        job: Arc::clone(&job),
                        published: false,
                        budget,
                    },
                };
                (
                    AnalysisInterest {
                        retention,
                        job,
                        pool: Arc::clone(&self.pool),
                    },
                    receiver,
                    Some((permit, work)),
                )
            }
        };
        let disposition = if work.is_some() { Outcome::Completed } else { Outcome::Joined };
        lookup.finish(disposition, 1, 0);
        let waiting = interest.job.profile.child().measure("comparison.wait");
        if let Some((permit, work)) = work {
            permit.submit(move |_| work.run());
        }
        {
            // Publish scheduling demand outside the engine lock, which cancellation can reenter.
            let mut schedule = interest
                .job
                .schedule
                .lock()
                .expect("analysis schedule poisoned");
            schedule.priority = schedule.priority.min(priority);
            self.pool.promote(&schedule.ticket, schedule.priority);
        }
        loop {
            let outcome = result.borrow_and_update().clone();
            if let Some(outcome) = outcome {
                let ticket = interest
                    .job
                    .schedule
                    .lock()
                    .expect("analysis schedule poisoned")
                    .ticket
                    .clone();
                ticket.completed().await;
                waiting.finish(if outcome.is_ok() { disposition } else { Outcome::Failed }, 1, 0);
                drop(interest);
                return outcome;
            }
            result
                .changed()
                .await
                .map_err(EngineError::WorkerResultClosed)?;
        }
    }

    /// Closes new admission. Accepted native work remains owned until it actually exits.
    pub fn close(&self) {
        self.state
            .lock()
            .expect("diff engine state poisoned")
            .closed = true;
        self.pool.wake_admission();
    }

    /// Closes admission and reports native jobs and unjoined threads remaining at the deadline.
    pub async fn shutdown(&self, deadline: Duration) -> EngineShutdown {
        self.close();
        let expires = tokio::time::Instant::now() + deadline;
        loop {
            let completed = self.completed.notified();
            tokio::pin!(completed);
            completed.as_mut().enable();
            let active = self.usage().active_jobs;
            if active == 0 {
                break;
            }
            if tokio::time::timeout_at(expires, completed).await.is_err() {
                break;
            }
        }
        let remaining = expires.saturating_duration_since(tokio::time::Instant::now());
        let pool = self.pool.shutdown(remaining).await;
        EngineShutdown {
            unfinished_jobs: self.usage().active_jobs.max(pool.usage.admitted_jobs),
            unfinished_workers: pool.unfinished_workers,
        }
    }

    pub fn usage(&self) -> EngineUsage {
        let state = self.state.lock().expect("diff engine state poisoned");
        EngineUsage {
            active_jobs: state.job.len(),
            cache: self.comparisons.budget.usage(),
            pool: self.pool.usage(),
        }
    }
}

impl Drop for AnalysisInterest {
    fn drop(&mut self) {
        if self.retention == CachePolicy::Retain {
            self.job.retaining.fetch_sub(1, Ordering::AcqRel);
        }
        if self.job.consumer.fetch_sub(1, Ordering::AcqRel) == 1 {
            let ticket = self
                .job
                .schedule
                .lock()
                .expect("analysis schedule poisoned")
                .ticket
                .clone();
            self.pool.cancel(&ticket);
        }
    }
}

impl AnalysisWork {
    fn run(mut self) {
        let job = &self.completion;
        let budget = &job.budget;
        let result = match budget.check() {
            Err(reason) => Err(engine_stop(reason)),
            Ok(()) => match self.request {
                DiffRequest::Local(source) => analyze_local(
                    Some(&job.engine), source, &job.key.languages, job.key.options, budget, None,
                ),
                DiffRequest::Overlay(locals) => store::assemble(&job.key, &locals, budget),
            },
        };
        let outcome = result.and_then(|mut diff| {
            budget.check().map_err(engine_stop)?;
            let overlay = job.key.members.len() > 1 || job.key.members[0].0 != PairId(0)
                || job.key.members[0].1 != job.key.members[0].1.map(|_| DocumentId(0));
            diff.attach(Some(&job.engine.comparisons.budget), overlay)?;
            Ok(Arc::new(diff))
        });
        self.completion.publish(outcome);
    }
}

impl AnalysisCompletion {
    fn publish(&mut self, outcome: Result<Arc<Diff>, EngineError>) {
        if self.published { return; }
        self.published = true;
        let interval = self.budget.profile().measure("comparison.publish");
        let mut state = self.engine.state.lock().expect("diff engine state poisoned");
        let result = if self.job.consumer.load(Ordering::Acquire) == 0 {
            Err(EngineError::Cancelled)
        } else {
            self.budget.check().map_err(engine_stop).and(outcome)
        };
        let mut evicted = 0;
        if let Ok(diff) = &result
            && self.job.retaining.load(Ordering::Acquire) > 0
        {
            let priority = self.job.schedule.lock().expect("analysis schedule poisoned").priority;
            evicted = self.engine.comparisons.budget.publish(
                self.key.clone(), diff.clone(), priority == WorkPriority::Speculative,
            );
        }
        let status = match &result {
            Ok(_) => Outcome::Completed,
            Err(EngineError::Cancelled) => Outcome::Cancelled,
            Err(_) => Outcome::Failed,
        };
        self.job.result.send_replace(Some(result));
        state.job.remove(&self.key);
        drop(state);
        self.engine.completed.notify_waiters();
        if self.budget.profile.enabled() {
            interval.finish(status, evicted, self.engine.comparisons.budget.usage().bytes.result);
        }
    }
}

impl Drop for AnalysisCompletion {
    fn drop(&mut self) {
        let error = match self.budget.check() {
            Ok(()) => EngineError::WorkerFailed,
            Err(WorkStop::Cancelled) => EngineError::Cancelled,
            Err(WorkStop::Deadline) => EngineError::Deadline,
        };
        self.publish(Err(error));
    }
}

pub(crate) fn reservation_bytes(source: &DocumentPair<SourceVersion>) -> AnalysisBytes {
    let source_bytes = source.old().retained_bytes()
        + if source.old().shares_bytes(source.new_side()) {
            0
        } else {
            source.new_side().retained_bytes()
        };
    let lines = source.old().newline().line_count + source.new_side().newline().line_count;
    let hunk_capacity = if source.old().identity().content_hash == source.new_side().identity().content_hash
    {
        0
    } else if source.old().bytes().is_empty() || source.new_side().bytes().is_empty() {
        1
    } else {
        lines.max(4).next_power_of_two()
    };
    AnalysisBytes {
        source: source_bytes,
        result: std::mem::size_of::<RawDiff>() + hunk_capacity * std::mem::size_of::<RawHunk>(),
    }
}

fn compute_comparison(
    source: DocumentPair<SourceVersion>,
    matcher: DiffMatcher,
    budget: &WorkBudget,
) -> Result<RawDiff, EngineError> {
    pipeline::exact(source.as_ref(), matcher, budget)
}

/// Analyze an embedded pair on the current worker, never waiting on its own pool.
pub(crate) fn embedded(
    parent: &ComparisonContext<'_>,
    source: DocumentPair<SourceVersion>,
    language: forge_syntax::syntax::SyntaxLanguage,
    container: forge_syntax::syntax::normalized::Text,
) -> Result<Arc<Diff>, EngineError> {
    let languages = [Some(language); 2];
    let options = DiffOptions::default();
    let key = ComparisonKey {
        options,
        members: vec![(PairId(0), source.as_ref().map(|_| DocumentId(0)),
            Some(source.old().identity()), Some(source.new_side().identity()))],
        languages: languages.to_vec(),
    };
    // Documentation gives unlabeled fences a default language, unlike standalone Markdown.
    let reusable = parent.engine.filter(|_| container == forge_syntax::syntax::normalized::Text::Code);
    if let Some(engine) = reusable && let Some(found) = engine.cached(&key)? {
        return Ok(found);
    }
    let mut diff = analyze_local(parent.engine, source, &languages, options, parent.budget, Some(container))?;
    diff.attach(parent.engine.map(|engine| &*engine.comparisons.budget), false)?;
    let diff = Arc::new(diff);
    if let Some(engine) = reusable {
        engine.comparisons.budget.publish(Arc::new(key), diff.clone(), true);
    }
    Ok(diff)
}

fn analyze_local(
    engine: Option<&DiffEngine>, source: DocumentPair<SourceVersion>,
    languages: &[Option<forge_syntax::syntax::SyntaxLanguage>], options: DiffOptions,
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
            let (Some(version), Some(language)) = (source.side(side), languages[index]) else { continue };
            let parsed = match engine {
                Some(engine) => engine.syntax.parse_inline(version.clone(), language, budget),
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
    let key = AnalysisKey {
        source: source.as_ref().map(|side| side.identity()),
        matcher: matcher.key(),
    };
    let resident = engine.and_then(|engine| engine.comparisons.budget.get(key));
    let mut handle = if let Some(handle) = resident {
        handle
    } else {
        let raw = match engine {
            Some(engine) => (engine.compute)(source, matcher, budget)?,
            None => compute_comparison(source, matcher, budget)?,
        };
        let charge = engine.map(|engine| engine.comparisons.budget.live(AnalysisBytes {
            source: raw.retained_source_bytes(), result: raw.retained_result_bytes(),
        }, 1)).transpose().map_err(EngineError::Cache)?;
        AnalysisHandle::owned(raw, charge)
    };
    handle.remember_roots(roots.each_ref().map(|root| root.as_ref().map(Arc::downgrade).unwrap_or_default()));
    let context = ComparisonContext { engine, container, syntax: [roots[0].as_deref(), roots[1].as_deref()], budget, options, pair };
    Ok(pipeline::analyze(&context, handle)?)
}

fn engine_stop(reason: WorkStop) -> EngineError {
    match reason {
        WorkStop::Cancelled => EngineError::Cancelled,
        WorkStop::Deadline => EngineError::Deadline,
    }
}

#[cfg(test)]
mod tests {
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::mpsc;

    use super::*;
    use forge_syntax::source::SourceVersion;
    use forge_syntax::syntax::SyntaxLanguage;

    #[tokio::test]
    async fn worker_result_channel_failure_retains_its_source_type() {
        let (sender, mut receiver) = watch::channel(());
        drop(sender);
        let failure = EngineError::WorkerResultClosed(receiver.changed().await.unwrap_err());

        assert!(
            std::error::Error::source(&failure)
                .unwrap()
                .is::<watch::error::RecvError>()
        );
    }

    fn pair(before: &str, after: &str) -> DocumentPair<SourceVersion> {
        let version = |text: &str| SourceVersion::new(text.as_bytes().to_owned(), Representation::Raw).unwrap();
        DocumentPair::Both(version(before), version(after))
    }

    fn request(engine: &Arc<DiffEngine>, source: &DocumentPair<SourceVersion>, language: Option<SyntaxLanguage>) -> Comparison {
        let snapshot = |version: &SourceVersion| Snapshot::new(
            vec![(DocumentId(0), Document::from_source(version.clone(), language))], None,
        ).unwrap();
        engine.prepare(snapshot(source.old()), snapshot(source.new_side()),
            vec![(PairId(0), DocumentPair::Both(DocumentId(0), DocumentId(0)))],
            DiffOptions::default()).unwrap()
    }

    #[tokio::test]
    async fn declaration_requests_coalesce_and_reuse_an_empty_partition_fallback() {
        let (mut engine, _) = crate::test_support::standalone(Default::default(), 4);
        let count = Arc::new(AtomicUsize::new(0));
        let count_worker = Arc::clone(&count);
        let (allow, allowed) = mpsc::channel();
        let allowed = Mutex::new(allowed);
        Arc::get_mut(&mut engine).unwrap().compute = Arc::new(move |source, matcher, budget| {
            if count_worker.fetch_add(1, Ordering::Relaxed) == 0 {
                allowed.lock().unwrap().recv().unwrap();
            }
            compute_comparison(source, matcher, budget)
        });
        let source = pair("const old = 1;\n", "const new = 2;\n");
        let comparison = request(&engine, &source, Some(SyntaxLanguage::Typescript));
        let compare = || comparison.analyze_one(WorkPriority::Visible);
        let mut first = Box::pin(compare());
        let mut joining = Box::pin(compare());
        for pending in [&mut first, &mut joining] {
            tokio::select! {
                biased;
                _ = pending => panic!("the admitted worker still holds its result"),
                _ = std::future::ready(()) => {}
            }
        }
        allow.send(()).unwrap();
        let (first, joined) = tokio::join!(first, joining);
        assert_eq!(first.unwrap().hunks()[0].id, joined.unwrap().hunks()[0].id);
        let cached = compare().await.unwrap();
        assert_eq!(count.load(Ordering::Relaxed), 1);

        let lines = request(&engine, &source, None).analyze_one(WorkPriority::Visible).await.unwrap();
        assert_eq!(cached.hunks()[0].id, lines.hunks()[0].id);
        request(&engine, &source, Some(SyntaxLanguage::Javascript)).analyze_one(WorkPriority::Visible).await.unwrap();
        assert_eq!(count.load(Ordering::Relaxed), 3);
    }

    #[tokio::test]
    async fn cancelling_partition_work_does_not_publish_an_analysis() {
        let (mut engine, _) = crate::test_support::standalone(Default::default(), 4);
        let (entered, entry) = tokio::sync::oneshot::channel();
        let entered = Mutex::new(Some(entered));
        let (allow, allowed) = mpsc::channel();
        let allowed = Mutex::new(allowed);
        Arc::get_mut(&mut engine).unwrap().compute = Arc::new(move |source, matcher, budget| {
            let DiffMatcher::Syntax { old, new } = matcher else {
                panic!("syntax should select a declaration comparison");
            };
            use crate::{declaration_change::DeclarationPartition, raw::{PartitionError, compute_partitioned_hunks}};
            let partition = DeclarationPartition::between(&old, &new, budget)
                .unwrap()
                .unwrap();
            entered.lock().unwrap().take().unwrap().send(()).unwrap();
            allowed.lock().unwrap().recv().unwrap();
            compute_partitioned_hunks(source, &partition, budget).map_err(|error| match error {
                PartitionError::Source(error) => EngineError::Partition(error),
                PartitionError::Stopped(reason) => engine_stop(reason),
            })
        });
        let source = pair("fn a() { old(); }\n", "fn a() { new(); }\n");
        let comparison = request(&engine, &source, Some(SyntaxLanguage::Rust));
        let mut pending = Box::pin(comparison.analyze_one(WorkPriority::Visible));
        tokio::select! {
            _ = &mut pending => panic!("the admitted worker still holds its result"),
            entered = entry => entered.unwrap(),
        };
        let ticket = engine.state.lock().unwrap().job.values().next().unwrap()
            .schedule
            .lock()
            .unwrap()
            .ticket
            .clone();
        drop(pending);
        allow.send(()).unwrap();
        ticket.completed().await;
        assert_eq!(engine.usage().cache.cached_entries, 0);
    }
}
