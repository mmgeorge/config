//! Run document work that must finish after the request that started it goes
//! away.

use {
  crate::documents::error::{Context, GithubViewError, Result, ensure},
  std::{
    future::Future,
    sync::{Arc, Mutex, OnceLock},
    time::Duration,
  },
  tokio::{sync::oneshot, task::JoinSet},
};

const MAX_JOBS: usize = 32;

/// Own running document jobs across cancelled shutdown attempts.
pub(crate) struct JobOwner {
  service: &'static str,
  active: Mutex<Option<JobState>>,
  draining: OnceLock<tokio::sync::Mutex<JobState>>,
}

#[derive(Default)]
struct JobState {
  task: JoinSet<()>,
  failed: Vec<Arc<tokio::task::JoinError>>,
}

impl JobOwner {
  /// Name the owning service in admission and result errors.
  pub(crate) fn new(service: &'static str) -> Self {
    Self {
      service,
      active: Mutex::new(Some(JobState::default())),
      draining: OnceLock::new(),
    }
  }

  /// Run a job to completion even if the caller stops waiting for its result.
  pub(crate) async fn run<Output: Send + 'static>(
    &self,
    work: impl Future<Output = Result<Output>> + Send + 'static,
  ) -> Result<Output> {
    self
      .start(work)?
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

  /// Own a task until it finishes. Reject it when the service is closed or
  /// already runs 32 jobs.
  pub(crate) fn spawn(&self, work: impl Future<Output = ()> + Send + 'static) -> Result<()> {
    let service = self.service;
    tokio::runtime::Handle::try_current()
      .with_context(|| format!("{service} job requires a Tokio executor"))?;
    let mut active = self.active.lock().expect("job state poisoned");
    let state = active.as_mut().with_context(|| format!("{service} service is closed"))?;
    state.reap();
    ensure!(state.task.len() < MAX_JOBS, "{service} job admission is full");
    state.task.spawn(work);
    Ok(())
  }

  /// Reject new jobs without stopping running ones.
  pub(crate) fn close(&self) {
    self.draining.get_or_init(|| {
      let mut active = self.active.lock().expect("job state poisoned");
      tokio::sync::Mutex::new(active.take().expect("only the first close takes the jobs"))
    });
  }

  /// Wait for running jobs. Leave unfinished work running at the deadline.
  pub(crate) async fn shutdown(&self, timeout: Duration) -> Result<()> {
    let deadline = tokio::time::Instant::now() + timeout;
    let draining = self.draining.get().expect("document admission closed before shutdown");
    let mut state = tokio::time::timeout_at(deadline, draining.lock()).await
      .map_err(|_| GithubViewError::Invalid(format!("{} shutdown still in progress", self.service)))?;
    while let Ok(Some(outcome)) = tokio::time::timeout_at(deadline, state.task.join_next()).await {
      state.record(outcome);
    }
    let unfinished = state.task.len();
    if let Some((first, additional)) = state.failed.split_first() {
      return Err(GithubViewError::Shutdown {
        unfinished,
        source: first.clone(),
        additional: additional.to_vec(),
      });
    }
    ensure!(unfinished == 0, "{} has {unfinished} unfinished jobs", self.service);
    Ok(())
  }
}

impl JobState {
  fn reap(&mut self) {
    while let Some(result) = self.task.try_join_next() {
      self.record(result);
    }
  }

  fn record(&mut self, outcome: Result<(), tokio::task::JoinError>) {
    if let Err(error) = outcome {
      self.failed.push(Arc::new(error));
    }
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  #[tokio::test(start_paused = true)]
  async fn timed_out_shutdown_retains_document_jobs_and_rejects_new_work() {
    let jobs = JobOwner::new("catalog");
    let (release, released) = oneshot::channel();
    let result = jobs.start(async move { released.await.unwrap() }).unwrap();
    jobs.close();
    assert!(jobs.shutdown(Duration::from_secs(1)).await.is_err());
    assert!(jobs.spawn(async {}).is_err());
    release.send(42).unwrap();
    jobs.shutdown(Duration::from_secs(1)).await.unwrap();
    assert_eq!(result.await.unwrap(), 42);
  }
}
