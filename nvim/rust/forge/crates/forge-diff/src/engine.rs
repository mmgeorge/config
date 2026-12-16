//! Shared comparisons retain admission until native work exits, independently of waiting callers.

use std::collections::HashMap;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use tokio::sync::{Notify, watch};

use crate::cache::{
    AnalysisBytes, AnalysisHandle, AnalysisKey, AnalysisReservation, AnalysisStore, CacheError,
    CacheLimits, CacheUsage, MatcherKey,
};
use crate::declaration_change::DeclarationPartition;
use crate::raw::{PartitionError, RawDiff, RawHunk, compute_hunks, compute_partitioned_hunks};
use forge_syntax::source::{Representation, SourceError, SourcePair};
use forge_syntax::syntax::{HighlightedSource, LanguageCapability, ParsedSource, SyntaxError};
use forge_syntax::workers::{
    AnalysisPool, PoolError, PoolLimits, PoolUsage, WorkBudget, WorkPriority, WorkStop, WorkTicket,
};

pub const MAX_ANALYSIS_CONSUMERS: usize = 64;

/// Owns exact immutable sources and the caller's scheduling priority for their shared comparison.
#[derive(Clone)]
pub struct DiffRequest {
    pub source: SourcePair,
    pub priority: WorkPriority,
    /// Requested comparison strategy.
    pub matcher: DiffMatcher,
}

/// Select line matching or declare the syntax snapshots used to partition it.
#[derive(Clone)]
pub enum DiffMatcher {
    /// Match lines across the complete comparison.
    Lines,
    /// Match within declaration boundaries from the exact source pair.
    Declarations {
        /// Baseline syntax.
        old: Arc<ParsedSource>,
        /// Proposed syntax.
        new: Arc<ParsedSource>,
    },
}

impl DiffMatcher {
    fn for_source(
        source: &SourcePair,
        old: Option<Arc<ParsedSource>>,
        new: Option<Arc<ParsedSource>>,
    ) -> Self {
        match (old, new) {
            (Some(old), Some(new))
                if old.source_identity() == source.old.identity()
                    && new.source_identity() == source.new.identity()
                    && old.language() == new.language()
                    && old.source_identity().representation != Representation::DisplayOnly
                    && new.source_identity().representation != Representation::DisplayOnly
                    && old.language().has_query(LanguageCapability::Declarations) =>
            {
                Self::Declarations { old, new }
            }
            _ => Self::Lines,
        }
    }

    fn normalize(self, source: &SourcePair) -> Self {
        match self {
            Self::Lines => Self::Lines,
            Self::Declarations { old, new } => Self::for_source(source, Some(old), Some(new)),
        }
    }

    fn key(&self) -> MatcherKey {
        match self {
            Self::Lines => MatcherKey::Lines,
            Self::Declarations { old, .. } => MatcherKey::Declarations(old.language()),
        }
    }
}

#[derive(Clone, Debug)]
pub enum EngineError {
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
    dyn Fn(SourcePair, DiffMatcher, &WorkBudget) -> Result<RawDiff, EngineError> + Send + Sync;

pub struct DiffEngine {
    syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
    state: Mutex<EngineState>,
    completed: Notify,
    max_jobs: usize,
    pool: Arc<AnalysisPool>,
    compute: Arc<ComputeDiff>,
}

struct EngineState {
    cache: Arc<AnalysisStore>,
    job: HashMap<AnalysisKey, Arc<AnalysisJob>>,
    closed: bool,
}

struct AnalysisJob {
    consumer: AtomicUsize,
    result: watch::Sender<Option<Result<AnalysisHandle, EngineError>>>,
    schedule: Mutex<AnalysisSchedule>,
}

struct AnalysisSchedule {
    priority: WorkPriority,
    ticket: WorkTicket,
}

struct AnalysisInterest {
    job: Arc<AnalysisJob>,
    pool: Arc<AnalysisPool>,
}

struct AnalysisWork {
    // Drop input bytes before the completion guard releases their reservation.
    source: SourcePair,
    matcher: DiffMatcher,
    completion: AnalysisCompletion,
}

struct AnalysisCompletion {
    engine: Arc<DiffEngine>,
    key: AnalysisKey,
    job: Arc<AnalysisJob>,
    reservation: Option<AnalysisReservation>,
    budget: WorkBudget,
}

impl DiffEngine {
    /// Share the runtime's parser with document and broker owners.
    pub fn source_analysis(&self) -> Arc<forge_syntax::syntax::SourceAnalysis> {
        self.syntax.clone()
    }

    /// Shares native admission with syntax analysis without starting another worker pool.
    pub fn analysis_pool(&self) -> Arc<AnalysisPool> {
        Arc::clone(&self.pool)
    }

    pub fn new(cache_limits: CacheLimits, max_jobs: usize) -> Arc<Self> {
        Self::with_cache(Arc::new(AnalysisStore::new(cache_limits)), max_jobs)
    }

    pub fn with_cache(cache: Arc<AnalysisStore>, max_jobs: usize) -> Arc<Self> {
        let pool = Arc::new(AnalysisPool::new(PoolLimits {
            workers: max_jobs.min(
                std::thread::available_parallelism()
                    .map_or(1, |count| count.get().saturating_sub(1).clamp(1, 4)),
            ),
            jobs: max_jobs,
        }));
        Arc::new(Self {
            state: Mutex::new(EngineState {
                cache,
                job: HashMap::new(),
                closed: false,
            }),
            completed: Notify::new(),
            max_jobs,
            syntax: forge_syntax::syntax::SourceAnalysis::new(pool.clone()),
            pool,
            compute: Arc::new(compute_comparison),
        })
    }

    /// Coalesces exact source identities and runs native comparison off the async executor.
    ///
    /// At most 64 callers can wait on one analysis. Additional callers receive `ConsumerLimit`.
    /// Temporary capacity pressure waits without holding native or cache admission. A matching
    /// job that lost its final consumer must exit before a replacement can acquire admission.
    /// Higher-priority consumers promote an existing queued job without changing its source
    /// identity or reserving duplicate work. Observed priority is never lowered for that job.
    pub async fn compare(
        self: &Arc<Self>,
        request: DiffRequest,
    ) -> Result<AnalysisHandle, EngineError> {
        loop {
            let changed = self.pool.admission_changed();
            tokio::pin!(changed);
            changed.as_mut().enable();
            match self.compare_admitted(request.clone()).await {
                Err(EngineError::Busy) if self.max_jobs > 0 => changed.await,
                Err(EngineError::Pool(PoolError::Busy)) => changed.await,
                result => return result,
            }
        }
    }

    /// Compare exact sources with their registered declaration strategy when both handles agree.
    pub async fn compare_with_syntax(
        self: &Arc<Self>,
        source: SourcePair,
        old: Option<HighlightedSource>,
        new: Option<HighlightedSource>,
        priority: WorkPriority,
    ) -> Result<AnalysisHandle, EngineError> {
        let matcher = DiffMatcher::for_source(
            &source,
            old.map(HighlightedSource::into_root),
            new.map(HighlightedSource::into_root),
        );
        self.compare(DiffRequest {
            source,
            priority,
            matcher,
        })
        .await
    }

    async fn compare_admitted(
        self: &Arc<Self>,
        request: DiffRequest,
    ) -> Result<AnalysisHandle, EngineError> {
        let DiffRequest {
            source,
            priority,
            matcher,
        } = request;
        let matcher = matcher.normalize(&source);
        let key = AnalysisKey {
            old: source.old.identity(),
            new: source.new.identity(),
            matcher: matcher.key(),
        };
        // Admit one immutable job or join its existing consumers.
        let (interest, mut result, work) = {
            let mut state = self.state.lock().expect("diff engine state poisoned");
            if state.closed {
                return Err(EngineError::Closed);
            }
            if let Some(handle) = state.cache.get(key) {
                return Ok(handle);
            }
            if let Some(job) = state.job.get(&key) {
                drop(source);
                drop(matcher);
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
                (
                    AnalysisInterest {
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
                let bytes = reservation_bytes(&source);
                let reservation = state.cache.reserve(bytes).map_err(EngineError::Cache)?;
                let budget = WorkBudget::new(bytes.source, None);
                let permit = self
                    .pool
                    .reserve(priority, budget.clone())
                    .map_err(EngineError::Pool)?;
                let (sender, receiver) = watch::channel(None);
                let job = Arc::new(AnalysisJob {
                    consumer: AtomicUsize::new(1),
                    result: sender,
                    schedule: Mutex::new(AnalysisSchedule {
                        priority,
                        ticket: permit.ticket(),
                    }),
                });
                state.job.insert(key, Arc::clone(&job));
                let work = AnalysisWork {
                    source,
                    matcher,
                    completion: AnalysisCompletion {
                        engine: Arc::clone(self),
                        key,
                        job: Arc::clone(&job),
                        reservation: Some(reservation),
                        budget,
                    },
                };
                (
                    AnalysisInterest {
                        job,
                        pool: Arc::clone(&self.pool),
                    },
                    receiver,
                    Some((permit, work)),
                )
            }
        };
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
            cache: state.cache.usage(),
            pool: self.pool.usage(),
        }
    }
}

impl Drop for AnalysisInterest {
    fn drop(&mut self) {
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
        let outcome = if self.completion.job.consumer.load(Ordering::Acquire) == 0 {
            drop(self.source);
            drop(self.matcher);
            Err(EngineError::Cancelled)
        } else {
            (self.completion.engine.compute)(self.source, self.matcher, &self.completion.budget)
        };
        let outcome = match self.completion.budget.check() {
            Ok(()) => outcome,
            Err(reason) => {
                drop(outcome);
                Err(match reason {
                    WorkStop::Cancelled => EngineError::Cancelled,
                    WorkStop::Deadline => EngineError::Deadline,
                })
            }
        };
        self.completion.publish(outcome);
    }
}

impl AnalysisCompletion {
    fn publish(&mut self, outcome: Result<RawDiff, EngineError>) {
        let Some(reservation) = self.reservation.take() else {
            return;
        };
        let mut state = self
            .engine
            .state
            .lock()
            .expect("diff engine state poisoned");
        let outcome = match outcome {
            Ok(diff) if self.job.consumer.load(Ordering::Acquire) > 0 => state
                .cache
                .insert(self.key, reservation, diff)
                .map_err(EngineError::Cache),
            discarded => {
                let error = discarded.err().unwrap_or(EngineError::Cancelled);
                drop(reservation);
                Err(error)
            }
        };
        self.job.result.send_replace(Some(outcome));
        state.job.remove(&self.key);
        self.engine.completed.notify_waiters();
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

/// Compute the same exact comparison as body demand without inserting it in the diff cache.
/// Run on an admitted analysis worker with the worker's cancellation budget.
pub fn compare_transient(
    source: SourcePair,
    old: Option<&HighlightedSource>,
    new: Option<&HighlightedSource>,
    budget: &WorkBudget,
) -> Result<RawDiff, EngineError> {
    let matcher = DiffMatcher::for_source(
        &source,
        old.cloned().map(HighlightedSource::into_root),
        new.cloned().map(HighlightedSource::into_root),
    );
    compute_comparison(source, matcher, budget)
}

pub fn reservation_bytes(source: &SourcePair) -> AnalysisBytes {
    let source_bytes = source.old.retained_bytes()
        + if source.old.shares_bytes(&source.new) {
            0
        } else {
            source.new.retained_bytes()
        };
    let lines = source.old.newline().line_count + source.new.newline().line_count;
    let hunk_capacity = if source.old.identity().content_hash == source.new.identity().content_hash
    {
        0
    } else if source.old.bytes().is_empty() || source.new.bytes().is_empty() {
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
    source: SourcePair,
    matcher: DiffMatcher,
    budget: &WorkBudget,
) -> Result<RawDiff, EngineError> {
    budget.check().map_err(engine_stop)?;
    let DiffMatcher::Declarations { old, new } = matcher else {
        return Ok(compute_hunks(source));
    };
    let partition =
        DeclarationPartition::for_sources(&old, &new, budget).map_err(|error| match error {
            SyntaxError::Cancelled => EngineError::Cancelled,
            SyntaxError::Deadline => EngineError::Deadline,
            _ => EngineError::WorkerFailed,
        })?;
    budget.check().map_err(engine_stop)?;
    match partition {
        Some(partition) => {
            compute_partitioned_hunks(source, &partition, budget).map_err(|error| match error {
                PartitionError::Source(error) => EngineError::Partition(error),
                PartitionError::Stopped(reason) => engine_stop(reason),
            })
        }
        None => Ok(compute_hunks(source)),
    }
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
    use forge_syntax::syntax::{ParseRequest, SourceAnalysis, SyntaxLanguage};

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

    fn pair(before: &str, after: &str) -> SourcePair {
        let version = |text: &str| {
            SourceVersion::new(text.as_bytes().to_owned(), Representation::Raw).unwrap()
        };
        SourcePair {
            old: version(before),
            new: version(after),
        }
    }

    async fn handles(
        engine: &Arc<DiffEngine>,
        source: &SourcePair,
        language: SyntaxLanguage,
    ) -> (HighlightedSource, HighlightedSource) {
        let syntax = SourceAnalysis::new(engine.analysis_pool());
        let request = |source| ParseRequest {
            source,
            language,
            priority: WorkPriority::Visible,
            deadline: None,
        };
        let (old, new) = tokio::join!(
            syntax.analyze(request(source.old.clone())),
            syntax.analyze(request(source.new.clone()))
        );
        (old.unwrap(), new.unwrap())
    }

    #[tokio::test]
    async fn declaration_requests_coalesce_and_reuse_an_empty_partition_fallback() {
        let mut engine = DiffEngine::new(Default::default(), 4);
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
        let (before, after) = handles(&engine, &source, SyntaxLanguage::Typescript).await;
        let compare = || {
            engine.compare_with_syntax(
                source.clone(),
                Some(before.clone()),
                Some(after.clone()),
                WorkPriority::Visible,
            )
        };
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

        let lines = engine
            .compare(DiffRequest {
                source: source.clone(),
                priority: WorkPriority::Visible,
                matcher: DiffMatcher::Lines,
            })
            .await
            .unwrap();
        assert_eq!(cached.hunks()[0].id, lines.hunks()[0].id);
        let (before, after) = handles(&engine, &source, SyntaxLanguage::Javascript).await;
        engine
            .compare_with_syntax(source, Some(before), Some(after), WorkPriority::Visible)
            .await
            .unwrap();
        assert_eq!(count.load(Ordering::Relaxed), 3);
    }

    #[tokio::test]
    async fn cancelling_partition_work_does_not_publish_an_analysis() {
        let mut engine = DiffEngine::new(Default::default(), 4);
        let (entered, entry) = tokio::sync::oneshot::channel();
        let entered = Mutex::new(Some(entered));
        let (allow, allowed) = mpsc::channel();
        let allowed = Mutex::new(allowed);
        Arc::get_mut(&mut engine).unwrap().compute = Arc::new(move |source, matcher, budget| {
            let DiffMatcher::Declarations { old, new } = matcher else {
                panic!("syntax should select a declaration comparison");
            };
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
        let key = AnalysisKey {
            old: source.old.identity(),
            new: source.new.identity(),
            matcher: MatcherKey::Declarations(SyntaxLanguage::Rust),
        };
        let (old, new) = handles(&engine, &source, SyntaxLanguage::Rust).await;
        let mut pending = Box::pin(engine.compare_with_syntax(
            source,
            Some(old),
            Some(new),
            WorkPriority::Visible,
        ));
        tokio::select! {
            _ = &mut pending => panic!("the admitted worker still holds its result"),
            entered = entry => entered.unwrap(),
        };
        let ticket = engine.state.lock().unwrap().job[&key]
            .schedule
            .lock()
            .unwrap()
            .ticket
            .clone();
        drop(pending);
        allow.send(()).unwrap();
        ticket.completed().await;
        assert!(engine.state.lock().unwrap().cache.get(key).is_none());
    }
}
