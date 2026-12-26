//! Finish cleanup and settings writes even if the request that started them goes away.

use std::sync::{Mutex, MutexGuard, PoisonError};
use std::task::{Context, Poll, ready};

use tokio::task::{JoinError, JoinSet};

use crate::session::checkpoints::CheckpointCaptureError;
use crate::session::provider::ProviderError;

/// Own started work until a collector waits for it and takes its failures.
#[derive(Default)]
pub(super) struct RetainedWork {
    state: Mutex<WorkState>,
    /// `JoinSet` wakes only its latest waiter, so collectors take turns.
    collecting: tokio::sync::Mutex<()>,
}

#[derive(Default)]
struct WorkState {
    tasks: JoinSet<Result<(), RetainedWorkError>>,
    failures: Vec<RetainedWorkError>,
    closed: bool,
}

impl RetainedWork {
    /// Start work unless shutdown has begun to collect it.
    pub(super) fn start(
        &self,
        work: impl Future<Output = Result<(), RetainedWorkError>> + Send + 'static,
    ) -> Result<(), RetainedWorkError> {
        let mut state = self.lock();
        if state.closed {
            return Err(RetainedWorkError::Closed);
        }
        let runtime = tokio::runtime::Handle::try_current()?;
        state.tasks.spawn_on(work, &runtime);
        Ok(())
    }

    /// Refuse new work. Call before the final collection so nothing can start behind it.
    pub(super) fn close(&self) {
        self.lock().closed = true;
    }

    /// Keep a failure for the next collection.
    pub(super) fn record_failure(&self, error: RetainedWorkError) {
        self.lock().failures.push(error);
    }

    /// Wait for all started work, then take its failures. A cancelled wait loses neither.
    pub(super) async fn collect(&self) -> Result<(), RetainedWorkErrors> {
        let _collecting = self.collecting.lock().await;
        std::future::poll_fn(|context| self.poll_collect(context)).await
    }

    fn poll_collect(&self, context: &mut Context<'_>) -> Poll<Result<(), RetainedWorkErrors>> {
        let mut state = self.lock();
        while let Some(finished) = ready!(state.tasks.poll_join_next(context)) {
            if let Err(error) = finished.unwrap_or_else(|error| Err(error.into())) {
                state.failures.push(error);
            }
        }
        let failures = std::mem::take(&mut state.failures);
        Poll::Ready(if failures.is_empty() {
            Ok(())
        } else {
            Err(RetainedWorkErrors(failures))
        })
    }

    fn lock(&self) -> MutexGuard<'_, WorkState> {
        self.state.lock().unwrap_or_else(PoisonError::into_inner)
    }
}

impl Drop for RetainedWork {
    /// Let unfinished work end by itself. Dropping the set would cancel a settings write midway.
    fn drop(&mut self) {
        self.state
            .get_mut()
            .unwrap_or_else(PoisonError::into_inner)
            .tasks
            .detach_all();
    }
}

/// Explain why retained work could not start or finish.
#[derive(Debug, thiserror::Error)]
pub(crate) enum RetainedWorkError {
    #[error("the provider is shutting down and accepts no new work")]
    Closed,
    #[error("provider work has no async runtime: {0}")]
    RuntimeUnavailable(#[from] tokio::runtime::TryCurrentError),
    #[error("{0}")]
    Provider(#[from] ProviderError),
    #[error("{0}")]
    Checkpoint(#[source] CheckpointCaptureError),
    /// The message omits the panic text, which can contain private data.
    #[error("cleanup worker {}", if .0.is_cancelled() { "was cancelled" } else { "panicked" })]
    Worker(#[from] JoinError),
}

/// Every failure from one collection, in the order the work ended. Never empty.
#[derive(Debug)]
pub(crate) struct RetainedWorkErrors(Vec<RetainedWorkError>);

impl std::fmt::Display for RetainedWorkErrors {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for (index, error) in self.0.iter().enumerate() {
            if index != 0 {
                formatter.write_str("; ")?;
            }
            write!(formatter, "{error}")?;
        }
        Ok(())
    }
}

impl std::error::Error for RetainedWorkErrors {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        self.0.first().map(|error| error as _)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn cancelled_collection_keeps_work_and_its_failure() {
        let work = RetainedWork::default();
        let (release, released) = tokio::sync::oneshot::channel::<()>();
        work.start(async move {
            released.await.expect("the test releases the work");
            Err(ProviderError::Cancelled.into())
        })
        .unwrap();
        {
            let mut cancelled = Box::pin(work.collect());
            assert!(futures_util::poll!(&mut cancelled).is_pending());
        }
        release.send(()).expect("the work outlives its collector");

        let error = work.collect().await.unwrap_err();
        assert!(matches!(
            error.0.as_slice(),
            [RetainedWorkError::Provider(ProviderError::Cancelled)]
        ));
        work.collect().await.unwrap();
    }

    #[tokio::test]
    async fn worker_panic_keeps_its_typed_source_and_a_safe_message() {
        use std::error::Error;

        let work = RetainedWork::default();
        work.start(async { panic!("private panic payload") })
            .unwrap();
        let error = work.collect().await.unwrap_err();
        let join = error.source().and_then(Error::source);
        assert!(join.is_some_and(|cause| cause.is::<JoinError>()));
        assert_eq!(error.to_string(), "cleanup worker panicked");
    }

    #[tokio::test]
    async fn closed_work_refuses_new_tasks_and_still_collects_old_ones() {
        let work = RetainedWork::default();
        work.start(async { Err(ProviderError::Cancelled.into()) })
            .unwrap();
        work.close();
        assert!(matches!(
            work.start(async { Ok(()) }),
            Err(RetainedWorkError::Closed)
        ));
        assert!(work.collect().await.is_err());
    }
}
