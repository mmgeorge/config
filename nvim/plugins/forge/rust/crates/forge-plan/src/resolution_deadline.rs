use crate::error::Result;
use std::future::Future;
use std::time::Duration;
use tokio::time::Instant;

/// Bound automated resolution across the tool and the broker that prepares the revision.
pub const LIMIT: Duration = Duration::from_secs(60);

/// Identify an internal processing failure separately from an invalid authored plan.
#[derive(Debug, thiserror::Error)]
#[error(
    "Harness encountered a bug: plan resolution exceeded {limit} seconds. Stop working and report this error to the user.",
    limit = LIMIT.as_secs()
)]
pub struct ResolutionTimeout;

tokio::task_local! {
    static PROCESSING: ResolutionDeadline;
}

/// Carry a monotonic deadline through read-only analysis, including synchronous resolver calls.
#[derive(Clone, Copy)]
pub struct ResolutionDeadline(Instant);

impl ResolutionDeadline {
    /// Propagate only an active submission deadline to synchronous parsers.
    pub fn budget() -> forge_syntax::workers::WorkBudget {
        let deadline = PROCESSING.try_with(|deadline| deadline.0.into_std()).ok();
        forge_syntax::workers::WorkBudget::new(0, deadline)
    }

    /// Start with the portion of the processing allowance still available to this owner.
    pub fn new(remaining: Duration) -> Self {
        Self(Instant::now() + remaining.min(LIMIT))
    }

    /// Share the caller's budget when validation is already inside submission processing.
    pub fn current() -> Self {
        PROCESSING
            .try_with(|deadline| *deadline)
            .unwrap_or_else(|_| Self::new(LIMIT))
    }

    /// Hand unused processing time to the next owner without charging human review.
    pub fn remaining(self) -> Result<Duration> {
        self.0
            .checked_duration_since(Instant::now())
            .filter(|time| !time.is_zero())
            .ok_or_else(|| ResolutionTimeout.into())
    }

    /// Stop synchronous traversal when its enclosing submission expires.
    pub fn check() -> Result<()> {
        PROCESSING
            .try_with(|deadline| deadline.remaining().map(drop))
            .unwrap_or(Ok(()))
    }

    /// Bound a read-only asynchronous stage and reject results that crossed the deadline.
    pub async fn wait<T, E: From<crate::PlanError>>(
        self,
        work: impl Future<Output = Result<T, E>>,
    ) -> Result<T, E> {
        self.remaining()?;
        let result = tokio::time::timeout_at(self.0, PROCESSING.scope(self, work)).await;
        self.remaining()?;
        result.map_err(|_| crate::PlanError::from(ResolutionTimeout))?
    }

    /// Run CPU-bound preparation off the async runtime. Only the caller can commit its output.
    pub async fn process<T: Send + 'static, E: From<crate::PlanError> + Send + 'static>(
        self,
        work: impl FnOnce() -> Result<T, E> + Send + 'static,
    ) -> Result<T, E> {
        self.wait(async {
            tokio::task::spawn_blocking(super::analysis::worker(move || {
                PROCESSING.sync_scope(self, || {
                    Self::check()?;
                    work()
                })
            }))
            .await
            .map_err(crate::PlanError::from)?
        })
        .await
    }

    /// Bind synchronous broker preparation to its remaining budget.
    pub fn scope<T, E: From<crate::PlanError>>(
        self,
        work: impl FnOnce() -> Result<T, E>,
    ) -> Result<T, E> {
        self.remaining()?;
        PROCESSING.sync_scope(self, work)
    }
}
