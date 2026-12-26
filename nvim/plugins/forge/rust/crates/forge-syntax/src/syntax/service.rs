use std::collections::HashMap;
use std::sync::{Arc, Mutex};
use std::time::Instant;

use crate::profile::{Outcome, Profile};
use crate::source::{SourceIdentity, SourceVersion};
use crate::workers::{
    Admission, AnalysisPool, JobError, JobRequest, SharedJobs, WorkBudget, WorkPriority, WorkStop,
};

use super::tree::{ParsedSource, parse};
use super::{HighlightedSource, SyntaxError, SyntaxLanguage};

use super::cache::SourceCache;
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
}

#[derive(Clone)]
enum Work {
    Parse(Option<Root>),
    Highlight(Root),
    Declarations(Root),
}

impl Work {
    fn stage(&self) -> Stage {
        match self {
            Self::Parse(_) => Stage::Parse,
            Self::Highlight(_) => Stage::Highlight,
            Self::Declarations(_) => Stage::Declarations,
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

/// Cached storage by kind. Native trees are counted separately from source bytes.
#[derive(Clone, Copy, Debug, Default)]
pub struct SyntaxUsage {
    pub(crate) source_bytes: usize,
    pub root_trees: usize,
    pub(crate) normalized_units: usize,
    pub(crate) references: usize,
    pub outlines: usize,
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
    jobs: Arc<SharedJobs<StageKey, Root, SyntaxError>>,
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
}

impl SourceAnalysis {
    /// Shares parser workers and caches exact-source results without restricting live handles.
    pub fn new(pool: Arc<AnalysisPool>) -> Arc<Self> {
        Arc::new(Self {
            jobs: SharedJobs::new(Arc::clone(&pool)),
            pool,
            state: Mutex::new(SyntaxState {
                cache: SourceCache::default(),
                claims: HashMap::new(),
            }),
        })
    }

    /// Share admission with workers using this syntax cache.
    pub fn pool(&self) -> Arc<AnalysisPool> {
        Arc::clone(&self.pool)
    }

    /// Open a new profiling operation on the service collector.
    pub fn profile(&self) -> Profile {
        self.pool.profile()
    }

    /// Reuse a compatible full root when computing a new immutable version.
    pub async fn update(
        self: &Arc<Self>,
        previous: Arc<ParsedSource>,
        request: ParseRequest,
    ) -> Result<Root, SyntaxError> {
        if previous.language() != request.language
            || previous.source_identity().representation != request.source.identity().representation
        {
            return self.parse(request).await;
        }
        self.stage(request, Work::Parse(Some(previous))).await
    }

    /// Acquire an immutable full-document root without presentation queries.
    pub async fn parse(self: &Arc<Self>, request: ParseRequest) -> Result<Root, SyntaxError> {
        self.stage(request, Work::Parse(None)).await
    }

    /// Prepare structural results on the analysis pool for asynchronous readers.
    pub async fn declarations(
        self: &Arc<Self>,
        request: ParseRequest,
    ) -> Result<Root, SyntaxError> {
        let root = self.parse(request.clone()).await?;
        self.stage(request, Work::Declarations(root)).await
    }

    /// Prepare rendering on the worker pool, reusing a cached structural parse.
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
        Ok(HighlightedSource::from_complete(root, highlights))
    }

    /// Build newly discovered inputs inline without waiting on queued pool work.
    pub fn parse_inline(
        &self,
        source: SourceVersion,
        language: SyntaxLanguage,
        budget: &WorkBudget,
    ) -> Result<Root, SyntaxError> {
        self.parse_claim(source, language, budget, None)
    }

    fn parse_claim(
        &self,
        source: SourceVersion,
        language: SyntaxLanguage,
        budget: &WorkBudget,
        previous: Option<Root>,
    ) -> Result<Root, SyntaxError> {
        budget.check().map_err(stop_error)?;
        // Admission reads the cache while holding the job table, so never nest these locks here.
        if self.jobs.closed() {
            return Err(SyntaxError::Closed);
        }
        let probe = budget.profile.measure("syntax.inline");
        let key = ParseKey {
            source: source.identity(),
            language,
        };
        let claim = {
            let mut state = self.state.lock().expect("syntax state poisoned");
            if let Some(root) = state.cache.get(&key) {
                drop(state);
                probe.finish(Outcome::Hit, 1, 0);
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
        let mut status = Outcome::Joined;
        let root = claim.get_or_try_init(|| {
            status = Outcome::Completed;
            let root = Arc::new(match previous {
                Some(old) => super::tree::reparse(&old, source, budget)?,
                None => parse(source, language, budget)?,
            });
            budget.check().map_err(stop_error)?;
            if self.jobs.closed() {
                return Err(SyntaxError::Closed);
            }
            let mut state = self.state.lock().expect("syntax state poisoned");
            state.cache.insert(key, root.clone());
            Ok(root)
        })?;
        budget.check().map_err(stop_error)?;
        probe.finish(status, 1, 0);
        Ok(root.clone())
    }

    async fn stage(
        self: &Arc<Self>,
        request: ParseRequest,
        operation: Work,
    ) -> Result<Root, SyntaxError> {
        let profile = self.profile();
        let timer = profile.measure(match operation.stage() {
            Stage::Parse => "syntax.cache.parse",
            Stage::Highlight => "syntax.cache.highlight",
            Stage::Declarations => "syntax.cache.declarations",
        });
        let expired = || request.deadline.is_some_and(|end| Instant::now() >= end);
        let mut status = Outcome::Completed;
        let result = loop {
            if expired() {
                return Err(SyntaxError::Deadline);
            }
            let work = self.shared_stage(&request, &operation, &profile, &mut status);
            let result = match request.deadline {
                Some(end) => tokio::time::timeout_at(end.into(), work)
                    .await
                    .map_err(|_| SyntaxError::Deadline)?,
                None => work.await,
            };
            // The caller that started a joined job can have an earlier deadline.
            if !matches!(result, Err(SyntaxError::Deadline)) || expired() {
                break result;
            }
        };
        timer.finish(
            match &result {
                Ok(_) => status,
                Err(SyntaxError::Deadline | SyntaxError::Closed) => Outcome::Cancelled,
                Err(_) => Outcome::Failed,
            },
            1,
            0,
        );
        result
    }

    /// Reuse a completed stage, or share one worker job with callers of the same source.
    async fn shared_stage(
        self: &Arc<Self>,
        request: &ParseRequest,
        operation: &Work,
        profile: &Profile,
        status: &mut Outcome,
    ) -> Result<Root, SyntaxError> {
        let key = StageKey {
            input: ParseKey {
                source: request.source.identity(),
                language: request.language,
            },
            stage: operation.stage(),
        };
        // Keep retained source ownership separate from worker concurrency admission.
        let mut budget = WorkBudget::new(request.deadline);
        budget.profile = profile.child();
        let demand = JobRequest {
            priority: request.priority,
            retain: false,
            budget,
        };
        let work = {
            let engine = Arc::clone(self);
            let request = request.clone();
            let operation = operation.clone();
            move |budget: &WorkBudget| engine.run_stage(request, operation, budget)
        };
        let admission = self
            .jobs
            .admit(
                &key,
                &demand,
                || self.completed(&key.input, operation),
                work,
                |_, _| 0,
            )
            .await?;
        let (outcome, waiter) = match admission {
            Admission::Ready(root) => {
                *status = Outcome::Hit;
                return Ok(root);
            }
            Admission::Started(waiter) => (Outcome::Completed, waiter),
            Admission::Joined(waiter) => (Outcome::Joined, waiter),
        };
        *status = outcome;
        waiter.result().await
    }

    fn completed(&self, input: &ParseKey, operation: &Work) -> Option<Root> {
        match operation {
            Work::Declarations(root) => root.declaration.get().map(|_| root.clone()),
            Work::Highlight(root) => root.highlights.get().map(|_| root.clone()),
            Work::Parse(_) => {
                let mut state = self.state.lock().expect("syntax state poisoned");
                state.cache.get(input)
            }
        }
    }

    fn run_stage(
        &self,
        request: ParseRequest,
        operation: Work,
        budget: &WorkBudget,
    ) -> Result<Root, SyntaxError> {
        match operation {
            Work::Declarations(root) => root.declarations_with_budget(budget).map(|_| root),
            Work::Highlight(root) => root
                .highlights
                .get_or_try_init(|| super::highlight::prepare(&root, budget).map(Arc::new))
                .map(|_| root.clone()),
            Work::Parse(previous) => {
                self.parse_claim(request.source, request.language, budget, previous)
            }
        }
    }

    /// Closes only syntax admission. The shared pool remains owned by the runtime.
    pub fn close(&self) {
        self.jobs.abort();
    }

    pub fn usage(&self) -> SyntaxUsage {
        let active = self.jobs.active();
        let state = self.state.lock().expect("syntax state poisoned");
        state.cache.usage(active)
    }
}

impl From<JobError> for SyntaxError {
    fn from(error: JobError) -> Self {
        match error {
            JobError::Closed => Self::Closed,
            JobError::Stopped(reason) => stop_error(reason),
            JobError::WorkerFailed => Self::WorkerFailed,
            JobError::Pool(error) => Self::Pool(error),
        }
    }
}

pub(super) fn stop_error(stopped: WorkStop) -> SyntaxError {
    match stopped {
        WorkStop::Cancelled => SyntaxError::Cancelled,
        WorkStop::Deadline => SyntaxError::Deadline,
    }
}
