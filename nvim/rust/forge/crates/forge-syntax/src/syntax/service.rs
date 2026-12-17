use std::collections::HashMap;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Instant;

use tokio::sync::watch;

use crate::source::{SourceIdentity, SourceVersion};
use crate::workers::{AnalysisPool, WorkBudget, WorkPriority, WorkStop, WorkTicket};

use super::tree::{ParsedSource, parse};
use super::{HighlightedSource, SyntaxError, SyntaxLanguage};

use super::cache::SourceCache;
use super::call_graph::CallGraph;
use once_cell::sync::OnceCell;

type Root = Arc<ParsedSource>;
type Claim = OnceCell<Root>;

#[derive(Clone, Copy, Eq, Hash, PartialEq)]
struct StageKey {
    input: ParseKey,
    stage: Stage,
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
enum Stage {
    Parse,
    Highlight,
    Declarations,
    CallGraph,
    CallModules,
}

#[derive(Clone)]
enum Work {
    Parse,
    Highlight(Root),
    Declarations(Root),
    CallGraph(Root),
    CallModules(Root),
}

impl Work {
    fn stage(&self) -> Stage {
        match self {
            Self::Parse => Stage::Parse,
            Self::Highlight(_) => Stage::Highlight,
            Self::Declarations(_) => Stage::Declarations,
            Self::CallGraph(_) => Stage::CallGraph,
            Self::CallModules(_) => Stage::CallModules,
        }
    }
}

#[derive(Clone)]
pub struct ParseRequest {
    pub source: SourceVersion,
    pub language: SyntaxLanguage,
    pub priority: WorkPriority,
    pub deadline: Option<Instant>,
}

/// Resident storage by kind. Native trees are counted separately from source bytes.
#[derive(Clone, Copy, Debug, Default)]
pub struct SyntaxUsage {
    pub source_bytes: usize,
    pub root_trees: usize,
    pub outlines: usize,
    /// Cached executable call sites and file-local bindings.
    pub call_graphs: usize,
    /// Cached module dependencies for call discovery.
    pub call_modules: usize,
    pub highlights: usize,
    pub signatures: usize,
    pub declarations: usize,
    pub layouts: usize,
    pub protected_ranges: usize,
    pub overviews: usize,
    pub formatted: usize,
    pub validated: usize,
    pub callables: usize,
    pub comments: usize,
    pub contracts: usize,
    pub repaired_trees: usize,
    pub injected_trees: usize,
    pub captures: usize,
    pub declaration_indexes: usize,
    pub evidence_sets: usize,
    pub cached_entries: usize,
    pub active_jobs: usize,
}

pub struct SourceAnalysis {
    pool: Arc<AnalysisPool>,
    state: Mutex<SyntaxState>,
}

#[derive(Clone, Copy, Eq, Hash, PartialEq)]
pub(super) struct ParseKey {
    source: SourceIdentity,
    language: SyntaxLanguage,
}

struct SyntaxState {
    cache: SourceCache,
    claims: HashMap<ParseKey, std::sync::Weak<Claim>>,
    job: HashMap<StageKey, Arc<ParseJob>>,
    closed: bool,
}

struct ParseJob {
    consumer: AtomicUsize,
    result: watch::Sender<Option<Result<Root, SyntaxError>>>,
    ticket: WorkTicket,
}

struct SyntaxInterest {
    job: Arc<ParseJob>,
    pool: Arc<AnalysisPool>,
}

struct SyntaxCompletion {
    engine: Arc<SourceAnalysis>,
    key: StageKey,
    job: Arc<ParseJob>,
    budget: WorkBudget,
    published: bool,
}

impl SourceAnalysis {
    /// Shares parser workers and caches exact-source results without restricting live handles.
    pub fn new(pool: Arc<AnalysisPool>) -> Arc<Self> {
        Arc::new(Self {
            pool,
            state: Mutex::new(SyntaxState {
                cache: SourceCache::default(),
                claims: HashMap::new(),
                job: HashMap::new(),
                closed: false,
            }),
        })
    }

    /// Acquire an immutable full-document root without presentation queries.
    pub async fn parse(self: &Arc<Self>, request: ParseRequest) -> Result<Root, SyntaxError> {
        self.stage(request, Work::Parse).await
    }

    /// Prepare structural results on the analysis pool for asynchronous readers.
    pub async fn declarations(
        self: &Arc<Self>,
        request: ParseRequest,
    ) -> Result<Root, SyntaxError> {
        let root = self.parse(request.clone()).await?;
        self.stage(request, Work::Declarations(root)).await
    }

    /// Extract executable sites on the analysis pool, reusing the same root as file filters.
    pub async fn call_graph(
        self: &Arc<Self>,
        request: ParseRequest,
    ) -> Result<Arc<CallGraph>, SyntaxError> {
        let root = self.parse(request.clone()).await?;
        let root = self.stage(request, Work::CallGraph(root)).await?;
        Ok(root
            .call_graph
            .get()
            .expect("completed call graph stage")
            .clone())
    }

    /// Discover module dependencies without preparing call sites or highlighting.
    pub async fn call_modules(
        self: &Arc<Self>,
        request: ParseRequest,
    ) -> Result<Arc<[String]>, SyntaxError> {
        let root = self.parse(request.clone()).await?;
        let root = self.stage(request, Work::CallModules(root)).await?;
        Ok(root
            .call_modules
            .get()
            .expect("completed module stage")
            .clone())
    }

    /// Prepare rendering on the worker pool, reusing a resident structural parse.
    pub async fn analyze(
        self: &Arc<Self>,
        request: ParseRequest,
    ) -> Result<HighlightedSource, SyntaxError> {
        let root = self.parse(request.clone()).await?;
        let root = self.stage(request, Work::Highlight(root)).await?;
        let highlights = root
            .highlights
            .get()
            .expect("completed highlight stage")
            .clone();
        Ok(HighlightedSource { root, highlights })
    }

    /// Build newly discovered inputs inline without waiting on queued pool work.
    pub fn parse_inline(
        &self,
        source: SourceVersion,
        language: SyntaxLanguage,
        budget: &WorkBudget,
    ) -> Result<Root, SyntaxError> {
        budget.check().map_err(stop_error)?;
        let key = ParseKey {
            source: source.identity(),
            language,
        };
        let claim = {
            let mut state = self.state.lock().expect("syntax state poisoned");
            if state.closed {
                return Err(SyntaxError::Closed);
            }
            if let Some(root) = state.cache.get(&key) {
                return Ok(root);
            }
            if let Some(claim) = state.claims.get(&key).and_then(std::sync::Weak::upgrade) {
                claim
            } else {
                state.claims.retain(|_, claim| claim.strong_count() > 0);
                let claim = Arc::new(Claim::new());
                state.claims.insert(key, Arc::downgrade(&claim));
                claim
            }
        };
        let root = claim.get_or_try_init(|| {
            let root = Arc::new(parse(source, language, budget)?);
            let mut state = self.state.lock().expect("syntax state poisoned");
            budget.check().map_err(stop_error)?;
            if state.closed {
                return Err(SyntaxError::Closed);
            }
            state.cache.insert(key, root.clone());
            Ok(root)
        })?;
        budget.check().map_err(stop_error)?;
        Ok(root.clone())
    }

    async fn stage(
        self: &Arc<Self>,
        request: ParseRequest,
        operation: Work,
    ) -> Result<Root, SyntaxError> {
        loop {
            if request.deadline.is_some_and(|end| Instant::now() >= end) {
                return Err(SyntaxError::Deadline);
            }
            let changed = self.pool.admission_changed();
            tokio::pin!(changed);
            changed.as_mut().enable();
            let work = self.analyze_admitted(request.clone(), operation.clone());
            let outcome = match request.deadline {
                Some(end) => tokio::time::timeout_at(end.into(), work)
                    .await
                    .map_err(|_| SyntaxError::Deadline)?,
                None => work.await,
            };
            match outcome {
                Err(SyntaxError::Deadline)
                    if request.deadline.is_none_or(|end| Instant::now() < end) =>
                {
                    continue;
                }
                Err(SyntaxError::Busy | SyntaxError::Pool(crate::workers::PoolError::Busy)) => {
                    if let Some(deadline) = request.deadline {
                        tokio::time::timeout_at(deadline.into(), changed)
                            .await
                            .map_err(|_| SyntaxError::Deadline)?;
                    } else {
                        changed.await;
                    }
                }
                result => return result,
            }
        }
    }

    async fn analyze_admitted(
        self: &Arc<Self>,
        request: ParseRequest,
        operation: Work,
    ) -> Result<Root, SyntaxError> {
        let input = ParseKey {
            source: request.source.identity(),
            language: request.language,
        };
        let key = StageKey {
            input,
            stage: operation.stage(),
        };
        let (interest, mut receiver, work) = {
            let mut state = self.state.lock().expect("syntax state poisoned");
            if state.closed {
                return Err(SyntaxError::Closed);
            }
            let ready = match &operation {
                Work::Declarations(root) => root.declaration.get().map(|_| root.clone()),
                Work::CallGraph(root) => root.call_graph.get().map(|_| root.clone()),
                Work::CallModules(root) => root.call_modules.get().map(|_| root.clone()),
                Work::Highlight(root) => root.highlights.get().map(|_| root.clone()),
                Work::Parse => state.cache.get(&input),
            };
            if let Some(result) = ready {
                return Ok(result);
            }
            if let Some(job) = state.job.get(&key) {
                job.consumer
                    .try_update(Ordering::AcqRel, Ordering::Acquire, |count| {
                        (count > 0).then(|| count + 1)
                    })
                    .map_err(|_| SyntaxError::Busy)?;
                (
                    SyntaxInterest {
                        job: Arc::clone(job),
                        pool: Arc::clone(&self.pool),
                    },
                    job.result.subscribe(),
                    None,
                )
            } else {
                // Keep retained source ownership separate from worker concurrency admission.
                let budget = WorkBudget::new(0, request.deadline);
                let permit = self
                    .pool
                    .reserve(request.priority, budget.clone())
                    .map_err(SyntaxError::Pool)?;
                let (sender, receiver) = watch::channel(None);
                let job = Arc::new(ParseJob {
                    consumer: AtomicUsize::new(1),
                    result: sender,
                    ticket: permit.ticket(),
                });
                state.job.insert(key, Arc::clone(&job));
                let completion = SyntaxCompletion {
                    engine: Arc::clone(self),
                    key,
                    job: Arc::clone(&job),
                    budget,
                    published: false,
                };
                (
                    SyntaxInterest {
                        job,
                        pool: Arc::clone(&self.pool),
                    },
                    receiver,
                    Some((permit, completion)),
                )
            }
        };
        if let Some((permit, mut completion)) = work {
            permit.submit(move |budget| {
                let result = match operation {
                    Work::Declarations(root) => {
                        root.declarations_with_budget(&budget).map(|_| root)
                    }
                    Work::CallGraph(root) => root.call_graph(&budget).map(|_| root),
                    Work::CallModules(root) => root.call_modules(&budget).map(|_| root),
                    Work::Highlight(root) => root
                        .highlights
                        .get_or_try_init(|| super::highlight::prepare(&root, &budget).map(Arc::new))
                        .map(|_| root.clone()),
                    Work::Parse => {
                        completion
                            .engine
                            .parse_inline(request.source, request.language, &budget)
                    }
                };
                completion.publish(result);
            });
        }
        self.pool.promote(&interest.job.ticket, request.priority);
        loop {
            let outcome = receiver.borrow_and_update().clone();
            if let Some(outcome) = outcome {
                if !matches!(outcome, Err(SyntaxError::Closed)) {
                    interest.job.ticket.completed().await;
                }
                return outcome;
            }
            receiver
                .changed()
                .await
                .map_err(|_| SyntaxError::WorkerFailed)?;
        }
    }

    /// Closes only syntax admission. The shared pool remains owned by the runtime.
    pub fn close(&self) {
        let jobs = {
            let mut state = self.state.lock().expect("syntax state poisoned");
            state.closed = true;
            state.job.values().cloned().collect::<Vec<_>>()
        };
        for job in jobs {
            job.result.send_replace(Some(Err(SyntaxError::Closed)));
            self.pool.cancel(&job.ticket);
        }
        self.pool.wake_admission();
    }

    pub fn usage(&self) -> SyntaxUsage {
        let state = self.state.lock().expect("syntax state poisoned");
        state.cache.usage(state.job.len())
    }
}

impl SyntaxCompletion {
    fn publish(&mut self, result: Result<Root, SyntaxError>) {
        if self.published {
            return;
        }
        self.published = true;
        let mut state = self.engine.state.lock().expect("syntax state poisoned");
        let result = match (self.budget.check(), result) {
            (Err(stopped), _) => Err(stop_error(stopped)),
            (Ok(()), result) => result,
        };
        let result = if state.closed {
            Err(SyntaxError::Closed)
        } else {
            result
        };
        self.job.result.send_replace(Some(result));
        state.job.remove(&self.key);
    }
}

impl Drop for SyntaxCompletion {
    fn drop(&mut self) {
        self.publish(Err(self
            .budget
            .check()
            .err()
            .map(stop_error)
            .unwrap_or(SyntaxError::WorkerFailed)));
    }
}

impl Drop for SyntaxInterest {
    fn drop(&mut self) {
        if self.job.consumer.fetch_sub(1, Ordering::AcqRel) == 1 {
            self.pool.cancel(&self.job.ticket);
        }
    }
}

pub(super) fn stop_error(stopped: WorkStop) -> SyntaxError {
    match stopped {
        WorkStop::Cancelled => SyntaxError::Cancelled,
        WorkStop::Deadline => SyntaxError::Deadline,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::source::Representation;
    use crate::workers::{PoolLimits, WorkPermit};

    struct PendingParse {
        analysis: Arc<SourceAnalysis>,
        request: ParseRequest,
        budget: WorkBudget,
        original: SyntaxInterest,
        _permit: WorkPermit,
    }

    impl PendingParse {
        /// Model the interval between reserving the parse ticket and submitting it.
        fn new() -> Self {
            let pool = Arc::new(AnalysisPool::new(PoolLimits {
                workers: 1,
                jobs: 2,
            }));
            let analysis = SourceAnalysis::new(pool.clone());
            let request = ParseRequest {
                source: SourceVersion::empty(Representation::Raw),
                language: SyntaxLanguage::Rust,
                priority: WorkPriority::Foreground,
                deadline: None,
            };
            let key = StageKey {
                input: ParseKey {
                    source: request.source.identity(),
                    language: request.language,
                },
                stage: Stage::Parse,
            };
            let budget = WorkBudget::new(0, None);
            let permit = pool
                .reserve(WorkPriority::Speculative, budget.clone())
                .unwrap();
            let job = Arc::new(ParseJob {
                consumer: AtomicUsize::new(1),
                result: watch::channel(None).0,
                ticket: permit.ticket(),
            });
            analysis.state.lock().unwrap().job.insert(key, job.clone());
            Self {
                analysis,
                request,
                budget,
                original: SyntaxInterest { job, pool },
                _permit: permit,
            }
        }
    }

    #[tokio::test]
    async fn last_waiter_cancels_shared_work() {
        let pending = PendingParse::new();
        let mut joining = Box::pin(pending.analysis.parse(pending.request));
        tokio::select! {
            biased;
            _ = &mut joining => panic!("the parse has no result yet"),
            _ = std::future::ready(()) => {}
        }
        assert_eq!(pending.original.job.consumer.load(Ordering::Acquire), 2);
        drop(pending.original);
        assert_eq!(pending.budget.check(), Ok(()));
        drop(joining);
        assert_eq!(pending.budget.check(), Err(WorkStop::Cancelled));
    }

    #[tokio::test]
    async fn closing_admission_wakes_joiners_before_ticket_release() {
        let pending = PendingParse::new();
        let mut joining = Box::pin(pending.analysis.parse(pending.request));
        tokio::select! {
            biased;
            _ = &mut joining => panic!("the parse has no result yet"),
            _ = std::future::ready(()) => {}
        }
        pending.analysis.close();
        assert!(matches!(joining.await, Err(SyntaxError::Closed)));
        assert_eq!(pending.budget.check(), Err(WorkStop::Cancelled));
    }
}
