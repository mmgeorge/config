//! Low-overhead observations shared across syntax and comparison workers.
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::{Duration, Instant};

static NEXT: AtomicU64 = AtomicU64::new(1);

/// Aggregate activity for one operation and phase.
#[derive(Clone, Copy, Debug)]
pub struct Measurement {
    /// Ephemeral key independent of source identity.
    pub operation: u64,
    /// Containing activity or shared worker id.
    pub parent: Option<u64>,
    /// Fixed label from the profiling schema.
    pub phase: &'static str,
    /// Cache or completion disposition.
    pub outcome: Outcome,
    /// Monotonic interval.
    pub elapsed: Duration,
    /// Units processed by the phase.
    pub items: u64,
    /// Bytes processed or retained by this phase.
    pub bytes: u64,
    /// Calls aggregated without per-item logging.
    pub invocations: u64,
}

/// Distinguish cache reuse from actual worker execution.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Outcome {
    /// Newly executed work.
    Completed,
    /// Cached result.
    Hit,
    /// Caller waited on a shared job.
    Joined,
    /// A previous root supplied edited input.
    Incremental,
    /// Ordinary analysis after an unsupported or invalid path.
    Fallback,
    /// No publication.
    Cancelled,
    /// Worker or input failure.
    Failed,
}

/// Observe summaries without retaining compared source data.
pub trait ProfileSink: Send + Sync {
    /// Check interest before allocating statistics or sampling clocks.
    fn enabled(&self) -> bool;

    /// Collect individual rule timing only in an explicit diagnostic mode.
    fn time_rules(&self) -> bool {
        false
    }

    /// Accept numeric aggregates after releasing service locks.
    fn record(&self, measurement: Measurement);
}

/// Propagate opt-in measurements across asynchronous and worker boundaries.
#[derive(Clone, Default)]
pub struct Profile {
    /// Absent on the fast path.
    sink: Option<Arc<dyn ProfileSink>>,
    /// Ephemeral request or job number.
    operation: u64,
    /// Enclosing observation.
    parent: Option<u64>,
}

impl Profile {
    pub fn start(sink: Option<&Arc<dyn ProfileSink>>) -> Self {
        let Some(sink) = sink.filter(|s| s.enabled()) else {
            return Self::default();
        };
        Self {
            sink: Some(Arc::clone(sink)),
            operation: NEXT.fetch_add(1, Ordering::Relaxed),
            parent: None,
        }
    }

    /// A disabled operation never acquires a clock.
    pub fn enabled(&self) -> bool {
        self.sink.is_some()
    }

    /// Associate a worker with the operation which scheduled it.
    pub fn child(&self) -> Self {
        if !self.enabled() {
            return Self::default();
        }
        Self {
            sink: self.sink.clone(),
            operation: NEXT.fetch_add(1, Ordering::Relaxed),
            parent: Some(self.operation),
        }
    }

    pub fn time_rules(&self) -> bool {
        self.sink.as_ref().is_some_and(|sink| sink.time_rules())
    }

    /// Publish a worker-local total with no per-item sink calls.
    pub fn aggregate(&self, phase: &'static str, invocations: u64, elapsed: Duration) {
        if let Some(sink) = &self.sink {
            sink.record(Measurement {
                operation: self.operation,
                parent: self.parent,
                phase,
                elapsed,
                outcome: Outcome::Completed,
                invocations,
                items: invocations,
                bytes: 0,
            });
        }
    }

    /// Measure a fixed phase without recording any source details.
    pub fn measure(&self, phase: &'static str) -> Interval {
        Interval {
            active: self
                .enabled()
                .then(|| (self.clone(), phase, Instant::now())),
        }
    }
}

/// One scoped observation, closed even on cancellation.
pub struct Interval {
    active: Option<(Profile, &'static str, Instant)>,
}

impl Interval {
    /// Publish work counts once, after releasing service locks.
    pub fn finish(mut self, outcome: Outcome, items: usize, bytes: usize) {
        self.complete(outcome, items, bytes);
    }

    fn complete(&mut self, outcome: Outcome, items: usize, bytes: usize) {
        if let Some((profile, phase, start)) = self.active.take()
            && let Some(sink) = profile.sink
        {
            sink.record(Measurement {
                operation: profile.operation,
                parent: profile.parent,
                phase,
                outcome,
                elapsed: start.elapsed(),
                items: items as u64,
                bytes: bytes as u64,
                invocations: 1,
            });
        }
    }
}

impl Drop for Interval {
    fn drop(&mut self) {
        if self.active.is_some() {
            let outcome = if std::thread::panicking() {
                Outcome::Failed
            } else {
                Outcome::Cancelled
            };
            self.complete(outcome, 0, 0);
        }
    }
}
