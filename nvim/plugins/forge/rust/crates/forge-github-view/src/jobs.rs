//! Run document work that must finish after the request that started it goes away.

use std::{
    future::Future,
    sync::{Arc, Mutex},
    time::Duration,
};

use tokio::{sync::oneshot, task::JoinSet};

use crate::ViewShutdown;
use crate::error::{Context, Result, ensure};

const MAX_JOBS: usize = 32;

/// Owns every running job of one document service. Clones share the same jobs.
#[derive(Clone)]
pub(crate) struct JobOwner {
    service: &'static str,
    state: Arc<Mutex<JobState>>,
}

#[derive(Default)]
struct JobState {
    closed: bool,
    task: JoinSet<()>,
    failed: Vec<Arc<tokio::task::JoinError>>,
}

impl JobOwner {
    /// Name the owning service in admission and result errors.
    pub(crate) fn new(service: &'static str) -> Self {
        Self {
            service,
            state: Arc::default(),
        }
    }

    /// Run a job to completion even if the caller stops waiting for its result.
    pub(crate) async fn run<Output: Send + 'static>(
        &self,
        work: impl Future<Output = Result<Output>> + Send + 'static,
    ) -> Result<Output> {
        self.start(work)?
            .await
            .with_context(|| format!("{} job ended without a result", self.service))?
    }

    /// Start a job and get its result channel. A failure means the job never ran.
    pub(crate) fn start<Output: Send + 'static>(
        &self,
        work: impl Future<Output = Output> + Send + 'static,
    ) -> Result<oneshot::Receiver<Output>> {
        let (sender, receiver) = oneshot::channel();
        self.spawn(async move {
            let _ = sender.send(work.await);
        })?;
        Ok(receiver)
    }

    /// Own a task until it finishes. Reject it when the service is closed or already runs 32 jobs.
    pub(crate) fn spawn(&self, work: impl Future<Output = ()> + Send + 'static) -> Result<()> {
        let service = self.service;
        tokio::runtime::Handle::try_current()
            .with_context(|| format!("{service} job requires a Tokio executor"))?;
        let mut state = self.state.lock().expect("job state poisoned");
        ensure!(!state.closed, "{service} service is closed");
        state.reap();
        ensure!(
            state.task.len() < MAX_JOBS,
            "{service} job admission is full"
        );
        state.task.spawn(work);
        Ok(())
    }

    /// Reject new jobs without stopping running ones.
    pub(crate) fn close(&self) {
        self.state.lock().expect("job state poisoned").closed = true;
    }

    /// Wait for running jobs. Leave unfinished work running at the deadline.
    pub(crate) async fn shutdown(&self, timeout: Duration) -> ViewShutdown {
        self.close();
        let deadline = tokio::time::Instant::now() + timeout;
        loop {
            {
                let mut state = self.state.lock().expect("job state poisoned");
                state.reap();
                let unfinished_jobs = state.task.len();
                if unfinished_jobs == 0 || tokio::time::Instant::now() >= deadline {
                    return ViewShutdown {
                        unfinished_jobs,
                        failures: state.failed.clone(),
                    };
                }
            }
            tokio::time::sleep(Duration::from_millis(5)).await;
        }
    }
}

impl JobState {
    fn reap(&mut self) {
        while let Some(result) = self.task.try_join_next() {
            if let Err(failure) = result {
                self.failed.push(Arc::new(failure));
            }
        }
    }
}
