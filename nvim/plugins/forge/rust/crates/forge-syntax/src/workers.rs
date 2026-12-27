//! Dedicated analysis threads retain job admission through native completion.

use std::collections::{HashMap, VecDeque};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Condvar, Mutex, Weak};
use std::thread::JoinHandle;
use std::time::{Duration, Instant};

use tokio::sync::{Notify, oneshot, watch};

/// Queue selection order, with the highest priority first.
#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub enum WorkPriority {
    Foreground,
    Visible,
    Speculative,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum WorkStop {
    Cancelled,
    Deadline,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum PoolError {
    Closed,
    Busy,
    WorkerUnavailable,
    Stopped(WorkStop),
}

impl std::fmt::Display for PoolError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Closed => formatter.write_str("syntax worker pool is closed"),
            Self::Busy => formatter.write_str("syntax worker pool is busy"),
            Self::WorkerUnavailable => formatter.write_str("syntax worker is unavailable"),
            Self::Stopped(WorkStop::Cancelled) => formatter.write_str("syntax work was cancelled"),
            Self::Stopped(WorkStop::Deadline) => {
                formatter.write_str("syntax work deadline expired")
            }
        }
    }
}

impl std::error::Error for PoolError {}

#[derive(Clone, Copy, Debug)]
pub struct PoolLimits {
    pub workers: usize,
    pub jobs: usize,
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct PoolUsage {
    pub admitted_jobs: usize,
    pub(crate) running_jobs: usize,
    pub(crate) live_workers: usize,
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct PoolShutdown {
    pub usage: PoolUsage,
    pub unfinished_workers: usize,
}

/// Shares cancellation and an optional cooperative deadline with one native job.
#[derive(Clone)]
pub struct WorkBudget {
    pub profile: crate::profile::Profile,
    deadline: WorkDeadline,
    cancelled: Arc<AtomicBool>,
}

/// Selects how a budget decides deadline expiry at cooperative checkpoints.
#[derive(Clone)]
enum WorkDeadline {
    Unbounded,
    At(Instant),
}

impl WorkDeadline {
    fn expired(&self) -> bool {
        match self {
            Self::Unbounded => false,
            Self::At(deadline) => Instant::now() >= *deadline,
        }
    }
}

/// Identifies one submission within its owning pool. Dropping a ticket does not cancel work.
#[derive(Clone)]
pub struct WorkTicket {
    owner: Weak<PoolShared>,
    sequence: u64,
}

/// Reserves a job slot before the caller transfers its input closure.
pub struct WorkPermit {
    priority: WorkPriority,
    lease: WorkLease,
}

/// Owns lazily started native threads and bounded FIFO queues ordered by priority.
///
/// Closing admission drains accepted work. Dropping the pool never waits for running native code.
/// Worker threads retain accepted jobs until completion.
pub struct AnalysisPool {
    sink: Option<Arc<dyn crate::profile::ProfileSink>>,
    shared: Arc<PoolShared>,
    worker: Mutex<Vec<JoinHandle<()>>>,
}

struct PoolShared {
    limits: PoolLimits,
    state: Mutex<PoolState>,
    ready: Condvar,
    completed: Notify,
}

struct PoolState {
    queue: [VecDeque<WorkItem>; 3],
    job: HashMap<u64, Arc<WorkRecord>>,
    usage: PoolUsage,
    next_sequence: u64,
    closed: bool,
}

struct WorkRecord {
    budget: WorkBudget,
    // The pool state lock orders this flag with usage accounting.
    running: AtomicBool,
}

struct WorkItem {
    // Input-owning closures must drop before the lease releases admission.
    task: Box<dyn FnOnce(WorkBudget) + Send>,
    lease: WorkLease,
}

struct WorkLease {
    shared: Arc<PoolShared>,
    sequence: u64,
    record: Arc<WorkRecord>,
}

impl WorkBudget {
    /// Observe work under the admitted job's operation.
    pub fn profile(&self) -> crate::profile::Profile {
        self.profile.clone()
    }

    pub fn new(deadline: Option<Instant>) -> Self {
        Self {
            deadline: deadline.map_or(WorkDeadline::Unbounded, WorkDeadline::At),
            cancelled: Arc::new(AtomicBool::new(false)),
            profile: Default::default(),
        }
    }

    /// Returns a stop reason at a cooperative checkpoint without interrupting native code.
    pub fn check(&self) -> Result<(), WorkStop> {
        if self.cancelled.load(Ordering::Acquire) {
            Err(WorkStop::Cancelled)
        } else if self.deadline.expired() {
            Err(WorkStop::Deadline)
        } else {
            Ok(())
        }
    }
}

impl AnalysisPool {
    /// Install the host collector before sharing the pool.
    pub fn with_profiler(mut self, sink: Arc<dyn crate::profile::ProfileSink>) -> Self {
        self.sink = Some(sink);
        self
    }

    /// Sample collector interest once for this request.
    pub fn profile(&self) -> crate::profile::Profile {
        crate::profile::Profile::start(self.sink.as_ref())
    }

    pub fn new(limits: PoolLimits) -> Self {
        Self {
            sink: None,
            shared: Arc::new(PoolShared {
                limits,
                state: Mutex::new(PoolState {
                    queue: std::array::from_fn(|_| VecDeque::new()),
                    job: HashMap::new(),
                    usage: PoolUsage::default(),
                    next_sequence: 0,
                    closed: false,
                }),
                ready: Condvar::new(),
                completed: Notify::new(),
            }),
            worker: Mutex::new(Vec::new()),
        }
    }

    /// Charges a job slot before queuing the closure.
    ///
    /// Rejection drops the closure without execution. Zero workers or jobs reject all work.
    /// Expired or cancelled queued work is dropped before execution. Native panics drop the
    /// closure and release admission while preserving the worker for subsequent jobs.
    pub fn submit(
        &self,
        priority: WorkPriority,
        budget: WorkBudget,
        task: impl FnOnce(WorkBudget) + Send + 'static,
    ) -> Result<WorkTicket, PoolError> {
        Ok(self.reserve(priority, budget)?.submit(task))
    }

    /// Runs one closure without a deadline and waits until its worker releases the slot.
    ///
    /// The outer error reports rejected admission. The inner error reports a worker that ended
    /// before delivering a value. Dropping the future does not cancel admitted work.
    pub async fn run<Value: Send + 'static>(
        &self,
        priority: WorkPriority,
        work: impl FnOnce() -> Value + Send + 'static,
    ) -> Result<Result<Value, oneshot::error::RecvError>, PoolError> {
        let (sender, receiver) = oneshot::channel();
        let ticket = self.submit(priority, WorkBudget::new(None), move |_| {
            let _ = sender.send(work());
        })?;
        let value = receiver.await;
        ticket.completed().await;
        Ok(value)
    }

    /// Reserves admission without retaining caller inputs. Dropping the permit releases admission.
    pub fn reserve(
        &self,
        priority: WorkPriority,
        mut budget: WorkBudget,
    ) -> Result<WorkPermit, PoolError> {
        if !budget.profile.enabled() {
            budget.profile = self.profile();
        }
        budget.check().map_err(PoolError::Stopped)?;
        let mut state = self.shared.state.lock().expect("analysis pool poisoned");
        if state.closed {
            return Err(PoolError::Closed);
        }
        if self.shared.limits.workers == 0 || self.shared.limits.jobs == 0 {
            return Err(PoolError::WorkerUnavailable);
        }
        if state.usage.admitted_jobs >= self.shared.limits.jobs {
            return Err(PoolError::Busy);
        }
        let sequence = state.next_sequence;
        let next_sequence = sequence
            .checked_add(1)
            .ok_or(PoolError::WorkerUnavailable)?;

        // Start capacity before retaining a queued closure, with workers blocked on the state lock.
        if state.usage.live_workers < self.shared.limits.workers
            && state.usage.live_workers <= state.usage.admitted_jobs
        {
            let shared = Arc::clone(&self.shared);
            let worker = std::thread::Builder::new()
                .name(format!("forge-analysis-{}", state.usage.live_workers))
                .spawn(move || run_worker(shared))
                .map_err(|_| PoolError::WorkerUnavailable)?;
            self.worker
                .lock()
                .expect("analysis workers poisoned")
                .push(worker);
            state.usage.live_workers += 1;
        }
        state.next_sequence = next_sequence;
        state.usage.admitted_jobs += 1;
        let record = Arc::new(WorkRecord {
            budget,
            running: AtomicBool::new(false),
        });
        state.job.insert(sequence, Arc::clone(&record));
        Ok(WorkPermit {
            priority,
            lease: WorkLease {
                shared: Arc::clone(&self.shared),
                sequence,
                record,
            },
        })
    }

    /// Drops queued inputs or signals an active job. Foreign and retired tickets return false.
    pub fn cancel(&self, ticket: &WorkTicket) -> bool {
        if !Weak::ptr_eq(&ticket.owner, &Arc::downgrade(&self.shared)) {
            return false;
        }
        let queued = {
            let mut state = self.shared.state.lock().expect("analysis pool poisoned");
            let Some(record) = state.job.get(&ticket.sequence) else {
                return false;
            };
            record.budget.cancelled.store(true, Ordering::Release);
            state.queue.iter_mut().find_map(|queue| {
                let position = queue
                    .iter()
                    .position(|item| item.lease.sequence == ticket.sequence)?;
                queue.remove(position)
            })
        };
        // Dropping feature-owned input can reenter its owner, so release the pool lock first.
        drop(queued);
        true
    }

    /// Raises queued work to the tail of a higher-priority queue without changing admission.
    ///
    /// Foreign, stopped, running, and retired tickets return false. Equal or lower priority
    /// requests do not reorder work. Promotion does not interrupt a running native operation.
    pub fn promote(&self, ticket: &WorkTicket, priority: WorkPriority) -> bool {
        if !Weak::ptr_eq(&ticket.owner, &Arc::downgrade(&self.shared)) {
            return false;
        }
        let mut state = self.shared.state.lock().expect("analysis pool poisoned");
        if state.job.get(&ticket.sequence).is_none_or(|record| {
            record.running.load(Ordering::Relaxed) || record.budget.check().is_err()
        }) {
            return false;
        }
        let promoted = state
            .queue
            .iter_mut()
            .skip(priority as usize + 1)
            .find_map(|queue| {
                let position = queue
                    .iter()
                    .position(|item| item.lease.sequence == ticket.sequence)?;
                queue.remove(position)
            });
        let Some(promoted) = promoted else {
            return false;
        };
        state.queue[priority as usize].push_back(promoted);
        self.shared.ready.notify_one();
        true
    }

    pub(crate) fn close(&self) {
        self.shared
            .state
            .lock()
            .expect("analysis pool poisoned")
            .closed = true;
        self.shared.ready.notify_all();
        self.wake_admission();
    }

    /// Subscribe before attempting admission so a concurrent release cannot be missed.
    pub fn admission_changed(&self) -> tokio::sync::futures::Notified<'_> {
        self.shared.completed.notified()
    }

    /// Wake blocked comparisons when their owner releases capacity or closes.
    pub fn wake_admission(&self) {
        self.shared.completed.notify_waiters();
    }

    pub fn usage(&self) -> PoolUsage {
        self.shared
            .state
            .lock()
            .expect("analysis pool poisoned")
            .usage
    }

    /// Closes admission and joins finished threads until the deadline, returning unfinished owners.
    pub async fn shutdown(&self, deadline: Duration) -> PoolShutdown {
        self.close();
        let expires = tokio::time::Instant::now() + deadline;
        loop {
            let completed = self.shared.completed.notified();
            tokio::pin!(completed);
            completed.as_mut().enable();
            let remaining = self.join_finished();
            let usage = self.usage();
            if remaining == 0 || tokio::time::Instant::now() >= expires {
                return PoolShutdown {
                    usage,
                    unfinished_workers: remaining,
                };
            }
            if usage.live_workers == 0 {
                tokio::task::yield_now().await;
            } else if tokio::time::timeout_at(expires, completed).await.is_err() {
                return PoolShutdown {
                    usage: self.usage(),
                    unfinished_workers: self.join_finished(),
                };
            }
        }
    }

    fn join_finished(&self) -> usize {
        let mut worker = self.worker.lock().expect("analysis workers poisoned");
        let mut position = 0;
        while position < worker.len() {
            if worker[position].is_finished() {
                let _ = worker.swap_remove(position).join();
            } else {
                position += 1;
            }
        }
        worker.len()
    }
}

impl Drop for AnalysisPool {
    fn drop(&mut self) {
        self.close();
        self.join_finished();
    }
}

impl WorkPermit {
    /// Captures completion identity before the reserved work can be published or queued.
    pub fn ticket(&self) -> WorkTicket {
        WorkTicket {
            owner: Arc::downgrade(&self.lease.shared),
            sequence: self.lease.sequence,
        }
    }

    /// Transfers accepted input ownership into its priority queue, including after admission closes.
    pub fn submit(self, task: impl FnOnce(WorkBudget) + Send + 'static) -> WorkTicket {
        let shared = Arc::clone(&self.lease.shared);
        let ticket = self.ticket();
        let profile = &self.lease.record.budget.profile;
        let task: Box<dyn FnOnce(WorkBudget) + Send> = if profile.enabled() {
            let queued = profile.measure("worker.queue");
            Box::new(move |budget: WorkBudget| {
                use crate::profile::Outcome;
                queued.finish(Outcome::Completed, 1, 0);
                let running = budget.profile.measure("worker.run");
                task(budget);
                running.finish(Outcome::Completed, 1, 0);
            })
        } else {
            Box::new(task)
        };
        shared.state.lock().expect("analysis pool poisoned").queue[self.priority as usize]
            .push_back(WorkItem {
                task,
                lease: self.lease,
            });
        shared.ready.notify_one();
        ticket
    }
}

impl WorkTicket {
    /// Waits until native inputs and their admission lease have been released.
    ///
    /// A dropped unsubmitted permit also completes this receipt. Waiting does not cancel work
    /// or require the executor that submitted it to remain alive.
    pub async fn completed(&self) {
        let Some(shared) = self.owner.upgrade() else {
            return;
        };
        loop {
            let completed = shared.completed.notified();
            tokio::pin!(completed);
            completed.as_mut().enable();
            if !shared
                .state
                .lock()
                .expect("analysis pool poisoned")
                .job
                .contains_key(&self.sequence)
            {
                return;
            }
            completed.await;
        }
    }
}

/// Reason a shared job ended before producing its own result.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum JobError {
    Closed,
    Stopped(WorkStop),
    WorkerFailed,
    Pool(PoolError),
}

/// Demand that one caller places on a shared job.
pub struct JobRequest {
    pub priority: WorkPriority,
    /// Publish a successful result for later callers.
    pub retain: bool,
    /// Limits and profile of the job if this caller starts it.
    pub budget: WorkBudget,
}

/// How a request obtains its result.
pub enum Admission<V, E> {
    /// The caller's cache already held the result.
    Ready(V),
    Started(JobWaiter<V, E>),
    Joined(JobWaiter<V, E>),
}

/// Runs at most one pool job per key and shares its result with every waiter.
///
/// A job continues while any waiter remains. Dropping the last waiter cancels it.
pub struct SharedJobs<K, V, E> {
    pool: Arc<AnalysisPool>,
    table: Mutex<JobTable<K, V, E>>,
    removed: Notify,
}

struct JobTable<K, V, E> {
    jobs: HashMap<K, Arc<SharedJob<V, E>>>,
    closed: bool,
}

struct SharedJob<V, E> {
    ticket: WorkTicket,
    profile: crate::profile::Profile,
    // Lock after the job table, never before it.
    demand: Mutex<JobDemand>,
    state: watch::Sender<JobState<V, E>>,
}

#[derive(Clone, Copy)]
struct JobDemand {
    waiters: usize,
    retaining: usize,
    priority: WorkPriority,
}

#[derive(Clone)]
enum JobState<V, E> {
    Pending,
    Finished(Result<V, E>),
    /// Admission closed while the worker still holds its ticket.
    Aborted,
}

impl<K, V, E> SharedJobs<K, V, E>
where
    K: Clone + Eq + std::hash::Hash + Send + 'static,
    V: Clone + Send + Sync + 'static,
    E: Clone + From<JobError> + Send + Sync + 'static,
{
    pub fn new(pool: Arc<AnalysisPool>) -> Arc<Self> {
        Arc::new(Self {
            pool,
            table: Mutex::new(JobTable {
                jobs: HashMap::new(),
                closed: false,
            }),
            removed: Notify::new(),
        })
    }

    /// Get a cached result, join the running job or start one, waiting while the pool is full.
    ///
    /// `ready` and `publish` run under the job table lock, so a result is always visible either
    /// as a job or in the caller's cache. `publish` gets the job's priority, returns the number
    /// of evicted results, and runs only for a success that a retaining waiter still wants.
    pub async fn admit(
        self: &Arc<Self>,
        key: &K,
        request: &JobRequest,
        ready: impl Fn() -> Option<V>,
        work: impl FnOnce(&WorkBudget) -> Result<V, E> + Clone + Send + 'static,
        publish: impl FnOnce(&V, WorkPriority) -> usize + Clone + Send + 'static,
    ) -> Result<Admission<V, E>, E> {
        loop {
            let changed = self.pool.admission_changed();
            tokio::pin!(changed);
            changed.as_mut().enable();
            if let Some(admission) = self.try_admit(key, request, &ready, &work, &publish)? {
                return Ok(admission);
            }
            changed.await;
        }
    }

    /// Get no admission while the pool is full or the job for this key is being cancelled.
    fn try_admit<W, P>(
        self: &Arc<Self>,
        key: &K,
        request: &JobRequest,
        ready: &impl Fn() -> Option<V>,
        work: &W,
        publish: &P,
    ) -> Result<Option<Admission<V, E>>, E>
    where
        W: FnOnce(&WorkBudget) -> Result<V, E> + Clone + Send + 'static,
        P: FnOnce(&V, WorkPriority) -> usize + Clone + Send + 'static,
    {
        let mut table = self.table.lock().expect("shared jobs poisoned");
        if table.closed {
            return Err(JobError::Closed.into());
        }
        if let Some(value) = ready() {
            return Ok(Some(Admission::Ready(value)));
        }
        if let Some(job) = table.jobs.get(key) {
            let waiter = JobWaiter::join(&self.pool, job, request);
            drop(table);
            // Promotion can wait on the pool, so it never holds the job table.
            if let Some(waiter) = &waiter {
                waiter.job.promote(&self.pool, request.priority);
            }
            return Ok(waiter.map(Admission::Joined));
        }
        let permit = match self.pool.reserve(request.priority, request.budget.clone()) {
            Ok(permit) => permit,
            Err(PoolError::Busy) => return Ok(None),
            Err(error) => return Err(JobError::Pool(error).into()),
        };
        let job = Arc::new(SharedJob {
            ticket: permit.ticket(),
            profile: request.budget.profile(),
            demand: Mutex::new(JobDemand {
                waiters: 1,
                retaining: usize::from(request.retain),
                priority: request.priority,
            }),
            state: watch::Sender::new(JobState::Pending),
        });
        table.jobs.insert(key.clone(), Arc::clone(&job));
        drop(table);
        let running = RunningJob {
            work: work.clone(),
            guard: JobGuard {
                jobs: Arc::clone(self),
                key: key.clone(),
                job: Arc::clone(&job),
                budget: request.budget.clone(),
                publish: Some(publish.clone()),
            },
        };
        permit.submit(move |_| running.run());
        // A caller that joined before submission could not promote the queued work itself.
        job.promote(&self.pool, request.priority);
        Ok(Some(Admission::Started(JobWaiter {
            pool: Arc::clone(&self.pool),
            job,
            retain: request.retain,
        })))
    }

    /// Reject new requests. Running jobs still deliver their results.
    pub fn close(&self) {
        self.table.lock().expect("shared jobs poisoned").closed = true;
        self.pool.wake_admission();
    }

    /// Reject new requests, cancel every job and wake its waiters before the worker returns.
    pub fn abort(&self) {
        let jobs: Vec<_> = {
            let mut table = self.table.lock().expect("shared jobs poisoned");
            table.closed = true;
            table.jobs.values().cloned().collect()
        };
        for job in jobs {
            job.state.send_replace(JobState::Aborted);
            self.pool.cancel(&job.ticket);
        }
        self.pool.wake_admission();
    }

    /// Check whether new requests are rejected.
    pub fn closed(&self) -> bool {
        self.table.lock().expect("shared jobs poisoned").closed
    }

    /// Count jobs that have not delivered a result.
    pub fn active(&self) -> usize {
        self.table.lock().expect("shared jobs poisoned").jobs.len()
    }

    /// Wait until no job remains.
    pub async fn finished(&self) {
        loop {
            let removed = self.removed.notified();
            tokio::pin!(removed);
            removed.as_mut().enable();
            if self.active() == 0 {
                return;
            }
            removed.await;
        }
    }
}

impl<V, E> SharedJob<V, E> {
    fn promote(&self, pool: &AnalysisPool, priority: WorkPriority) {
        let priority = {
            let mut demand = self.demand.lock().expect("job demand poisoned");
            demand.priority = demand.priority.min(priority);
            demand.priority
        };
        pool.promote(&self.ticket, priority);
    }
}

/// One caller's interest in a shared job. Dropping it withdraws that interest.
pub struct JobWaiter<V, E> {
    pool: Arc<AnalysisPool>,
    job: Arc<SharedJob<V, E>>,
    retain: bool,
}

impl<V, E> JobWaiter<V, E> {
    /// Add demand unless the last waiter already cancelled the job.
    fn join(
        pool: &Arc<AnalysisPool>,
        job: &Arc<SharedJob<V, E>>,
        request: &JobRequest,
    ) -> Option<Self> {
        let mut demand = job.demand.lock().expect("job demand poisoned");
        if demand.waiters == 0 {
            return None;
        }
        demand.waiters += 1;
        demand.retaining += usize::from(request.retain);
        Some(Self {
            pool: Arc::clone(pool),
            job: Arc::clone(job),
            retain: request.retain,
        })
    }

    /// Get the profile of the job, which another caller may have started.
    pub fn profile(&self) -> &crate::profile::Profile {
        &self.job.profile
    }

    /// Wait for the shared result and, unless the jobs were aborted, for the worker's release.
    pub async fn result(self) -> Result<V, E>
    where
        V: Clone,
        E: Clone + From<JobError>,
    {
        let mut state = self.job.state.subscribe();
        loop {
            let current = state.borrow_and_update().clone();
            match current {
                JobState::Finished(result) => {
                    self.job.ticket.completed().await;
                    return result;
                }
                JobState::Aborted => return Err(JobError::Closed.into()),
                JobState::Pending => {}
            }
            state
                .changed()
                .await
                .expect("the waiter keeps its job's sender alive");
        }
    }
}

impl<V, E> Drop for JobWaiter<V, E> {
    fn drop(&mut self) {
        let remaining = {
            let mut demand = self.job.demand.lock().expect("job demand poisoned");
            demand.waiters -= 1;
            demand.retaining -= usize::from(self.retain);
            demand.waiters
        };
        if remaining == 0 {
            self.pool.cancel(&self.job.ticket);
        }
    }
}

struct RunningJob<K, V, E, W, P>
where
    K: Eq + std::hash::Hash,
    E: From<JobError>,
    P: FnOnce(&V, WorkPriority) -> usize,
{
    // Drop captured inputs before the guard reports the job as finished.
    work: W,
    guard: JobGuard<K, V, E, P>,
}

impl<K, V, E, W, P> RunningJob<K, V, E, W, P>
where
    K: Eq + std::hash::Hash,
    E: From<JobError>,
    W: FnOnce(&WorkBudget) -> Result<V, E>,
    P: FnOnce(&V, WorkPriority) -> usize,
{
    fn run(self) {
        let Self { work, mut guard } = self;
        let result = work(&guard.budget);
        guard.finish(result);
    }
}

/// Removes the job and wakes its waiters even if the work panics or never starts.
struct JobGuard<K, V, E, P>
where
    K: Eq + std::hash::Hash,
    E: From<JobError>,
    P: FnOnce(&V, WorkPriority) -> usize,
{
    jobs: Arc<SharedJobs<K, V, E>>,
    key: K,
    job: Arc<SharedJob<V, E>>,
    budget: WorkBudget,
    /// Present until the job finishes.
    publish: Option<P>,
}

impl<K, V, E, P> JobGuard<K, V, E, P>
where
    K: Eq + std::hash::Hash,
    E: From<JobError>,
    P: FnOnce(&V, WorkPriority) -> usize,
{
    fn finish(&mut self, result: Result<V, E>) {
        use crate::profile::Outcome;
        let Some(publish) = self.publish.take() else {
            return;
        };
        let interval = self.budget.profile().measure("jobs.publish");
        let mut table = self.jobs.table.lock().expect("shared jobs poisoned");
        let demand = *self.job.demand.lock().expect("job demand poisoned");
        let stopped = if demand.waiters == 0 {
            Err(WorkStop::Cancelled)
        } else {
            self.budget.check()
        };
        let result = match stopped {
            Ok(()) => result,
            Err(reason) => Err(JobError::Stopped(reason).into()),
        };
        let evicted = match &result {
            Ok(value) if demand.retaining > 0 => publish(value, demand.priority),
            _ => 0,
        };
        let status = match (&result, stopped) {
            (Ok(_), _) => Outcome::Completed,
            (Err(_), Err(WorkStop::Cancelled)) => Outcome::Cancelled,
            (Err(_), _) => Outcome::Failed,
        };
        self.job.state.send_if_modified(|state| {
            let pending = matches!(state, JobState::Pending);
            if pending {
                *state = JobState::Finished(result);
            }
            pending
        });
        table.jobs.remove(&self.key);
        drop(table);
        self.jobs.removed.notify_waiters();
        interval.finish(status, evicted, 0);
    }
}

impl<K, V, E, P> Drop for JobGuard<K, V, E, P>
where
    K: Eq + std::hash::Hash,
    E: From<JobError>,
    P: FnOnce(&V, WorkPriority) -> usize,
{
    fn drop(&mut self) {
        // `finish` replaces this error when the budget stopped the job before it ran.
        self.finish(Err(JobError::WorkerFailed.into()));
    }
}

impl Drop for WorkLease {
    fn drop(&mut self) {
        let mut state = self.shared.state.lock().expect("analysis pool poisoned");
        if let Some(record) = state.job.remove(&self.sequence) {
            state.usage.admitted_jobs -= 1;
            if record.running.load(Ordering::Relaxed) {
                state.usage.running_jobs -= 1;
            }
        }
        self.shared.completed.notify_waiters();
        self.shared.ready.notify_all();
    }
}

fn run_worker(shared: Arc<PoolShared>) {
    loop {
        let (work, budget) = {
            let mut state = shared.state.lock().expect("analysis pool poisoned");
            loop {
                if let Some(work) = state.queue.iter_mut().find_map(VecDeque::pop_front) {
                    let record = &work.lease.record;
                    record.running.store(true, Ordering::Relaxed);
                    let budget = record.budget.clone();
                    state.usage.running_jobs += 1;
                    break (work, budget);
                }
                if state.closed && state.job.is_empty() {
                    state.usage.live_workers -= 1;
                    shared.completed.notify_waiters();
                    return;
                }
                state = shared.ready.wait(state).expect("analysis pool poisoned");
            }
        };
        let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(move || {
            let WorkItem { task, lease } = work;
            if budget.check().is_ok() {
                task(budget);
            } else {
                drop(task);
            }
            drop(lease);
        }));
    }
}
