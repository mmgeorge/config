use super::CheckRun;
use crate::broker::publication::{SessionUpdate, SessionUpdateSink};
use anyhow::{Context, Result};
use std::{path::PathBuf, sync::Arc};
use tokio::{sync::watch, task::JoinHandle};

/// Persists the latest snapshot independently of command I/O and cancellation.
pub(super) struct CheckPublication {
    update: watch::Sender<Arc<CheckRun>>,
    worker: JoinHandle<Result<()>>,
}

impl CheckPublication {
    /// Starts persistence with the admitted run's first snapshot.
    ///
    /// Every write replaces the whole record, so a failed progress write is superseded by the
    /// next successful one. The worker therefore keeps writing after a failure. `finish`
    /// reports the final record's error. A
    /// transient error, such as a Windows sharing violation on one rename, cannot turn a run
    /// whose terminal record was saved into an execution error.
    #[cfg(test)]
    pub(super) fn new(path: PathBuf, run: Arc<CheckRun>) -> Self {
        Self::with_writer(path.clone(), run, move |run| {
            super::supervisor::write_record(&path, run)
        })
    }

    /// Start the progress worker with the supervisor's selected history writer.
    pub(super) fn with_writer(
        path: PathBuf,
        run: Arc<CheckRun>,
        write: impl Fn(&CheckRun) -> Result<()> + Send + Sync + 'static,
    ) -> Self {
        let write = Arc::new(write);
        let (update, mut pending) = watch::channel(run);
        let worker = tokio::spawn(async move {
            loop {
                let run = Arc::clone(&pending.borrow_and_update());
                let path = path.clone();
                let written = tokio::task::spawn_blocking({
                    let write = Arc::clone(&write);
                    move || write(&run)
                })
                .await
                .context("check persistence worker failed")
                .and_then(|written| written);
                // `changed` reports an unseen snapshot before it reports the closed channel, so
                // the terminal snapshot sent by `finish` is always written last.
                if pending.changed().await.is_err() {
                    return written;
                }
                if let Err(error) = written {
                    tracing::warn!(
                        target: "forge::checks",
                        event_name = "checks.progress_write_failed",
                        path = %path.display(),
                        error = %format!("{error:#}"),
                        "check progress record write failed; retrying with the next snapshot"
                    );
                }
            }
        });
        Self { update, worker }
    }

    /// Replaces pending progress while a prior snapshot is being written.
    pub(super) fn update(&self, run: Arc<CheckRun>) {
        self.update.send_replace(run);
    }

    /// Flushes the terminal snapshot and returns any persistence failure.
    pub(super) async fn finish(self, run: Arc<CheckRun>) -> Result<()> {
        self.update(run);
        drop(self.update);
        self.worker.await.context("check persistence task failed")?
    }
}

/// Coalesces view invalidations without retaining a completed run's transport.
pub(super) struct CheckNotification {
    pending: Arc<std::sync::Mutex<PendingNotice>>,
    wake: tokio::sync::mpsc::Sender<()>,
    _worker: JoinHandle<()>,
    trace: Arc<crate::trace::TraceStore>,
    session_id: String,
}

#[derive(Default)]
struct PendingNotice {
    latest: Option<(
        Option<SessionUpdateSink>,
        crate::timeline::stream::TimelinePatch,
    )>,
    error: Vec<(SessionUpdateSink, SessionUpdate)>,
}

impl CheckNotification {
    /// Starts a delivery worker with one pending progress slot.
    pub(super) fn new(
        trace: Arc<crate::trace::TraceStore>,
        session_id: String,
        publications: Option<Arc<crate::exchange::SessionPublications>>,
    ) -> Self {
        let pending = Arc::new(std::sync::Mutex::new(PendingNotice::default()));
        let (wake, mut receiver) = tokio::sync::mpsc::channel(1);
        let queue = Arc::clone(&pending);
        let worker_trace = trace.clone();
        let worker_session = session_id.clone();
        let worker = tokio::spawn(async move {
            while receiver.recv().await.is_some() {
                let (latest, errors) = {
                    let mut pending = queue.lock().expect("check notification lock poisoned");
                    (pending.latest.take(), std::mem::take(&mut pending.error))
                };
                if let Some(publications) = &publications {
                    use crate::broker::publication::encode_session_event;
                    let result = (|| -> Result<()> {
                        let mut updates = errors
                            .into_iter()
                            .map(|(_, event)| event)
                            .collect::<Vec<_>>();
                        if let Some((_, patch)) = latest {
                            updates.push(SessionUpdate::ChecksChanged);
                            updates.push(SessionUpdate::DocumentChanged { patch });
                        }
                        let events = updates
                            .iter()
                            .map(|update| encode_session_event(&worker_session, update))
                            .collect::<Result<Vec<_>, _>>()?;
                        publications.publish_batch(events)?;
                        Ok(())
                    })();
                    if let Err(error) = result {
                        worker_trace.record(
                            &worker_session,
                            "checks.presentation_delivery_failed",
                            serde_json::json!({"error":error.to_string()}),
                        );
                    }
                    continue;
                }
                for (sink, event) in errors {
                    if let Err(error) = sink.send_wait(event).await {
                        worker_trace.record(
                            &worker_session,
                            "checks.error_delivery_failed",
                            serde_json::json!({"error":error.to_string()}),
                        );
                    }
                }
                if let Some((Some(sink), patch)) = latest {
                    if let Err(error) = sink.send_wait(SessionUpdate::ChecksChanged).await {
                        worker_trace.record(
                            &worker_session,
                            "checks.catalog_delivery_failed",
                            serde_json::json!({"error":error.to_string()}),
                        );
                    }
                    let event = SessionUpdate::DocumentChanged { patch };
                    // Finish an admitted multipart transfer before replacing pending progress.
                    if let Err(error) = sink.send_wait(event).await {
                        worker_trace.record(
                            &worker_session,
                            "checks.presentation_delivery_failed",
                            serde_json::json!({"error":error.to_string()}),
                        );
                    }
                }
            }
        });
        Self {
            pending,
            wake,
            _worker: worker,
            trace,
            session_id,
        }
    }

    /// Retains the latest complete view invalidation without waiting for transport capacity.
    pub(super) fn publish(
        &self,
        sink: Option<&SessionUpdateSink>,
        patch: crate::timeline::stream::TimelinePatch,
    ) {
        self.pending
            .lock()
            .expect("check notification lock poisoned")
            .latest = Some((sink.cloned(), patch));
        self.signal();
    }

    /// Queues a unique error separately from replaceable progress updates.
    pub(super) fn error(&self, sink: &SessionUpdateSink, event: SessionUpdate) {
        self.pending
            .lock()
            .expect("check notification lock poisoned")
            .error
            .push((sink.clone(), event));
        self.signal();
    }

    fn signal(&self) {
        if matches!(
            self.wake.try_send(()),
            Err(tokio::sync::mpsc::error::TrySendError::Closed(()))
        ) {
            self.trace.record(
                &self.session_id,
                "checks.notification_worker_closed",
                serde_json::json!({}),
            );
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Build the ordinary serialized history contract without starting a check process.
    fn run() -> CheckRun {
        serde_json::from_value(serde_json::json!({
            "id":"run", "owner":{"kind":"session","session_id":"session"},
            "revision":0, "shell":"system", "executable":null, "workspace":".",
            "environment_digest":"test", "started_at_ms":1, "completed_at_ms":null,
            "state":"running", "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null, "workspace_digest":{}, "commands":[]
        }))
        .unwrap()
    }

    /// Preserve errors and deliver only the latest progress to a standalone observer.
    #[tokio::test]
    async fn standalone_notifications_preserve_errors_and_coalesce_progress() -> Result<()> {
        use crate::timeline::stream::TimelinePatch;

        let root = tempfile::tempdir()?;
        let observer = CheckNotification::new(
            Arc::new(crate::trace::TraceStore::open(root.path())?),
            "session".into(),
            None,
        );
        let (sink, mut stream) = crate::broker::publication::channel();
        for revision in 1..=2 {
            observer.publish(
                Some(&sink),
                TimelinePatch {
                    session_id: "session".into(),
                    base_revision: revision - 1,
                    revision,
                    operation: Vec::new(),
                },
            );
        }
        observer.error(
            &sink,
            SessionUpdate::CheckFailure {
                run_id: "run".into(),
                error: "Check failed".into(),
            },
        );

        assert!(matches!(
            stream.recv().await?,
            Some(SessionUpdate::CheckFailure { .. })
        ));
        assert!(matches!(
            stream.recv().await?,
            Some(SessionUpdate::ChecksChanged)
        ));
        assert!(matches!(
            stream.recv().await?,
            Some(SessionUpdate::DocumentChanged { patch }) if patch.revision == 2
        ));
        Ok(())
    }

    /// Older progress cannot replace the terminal record.
    #[tokio::test]
    async fn finish_writes_terminal_state_after_progress() -> Result<()> {
        let root = tempfile::tempdir()?;
        let path = root.path().join("run/record.json");
        let mut run = run();
        let publication = CheckPublication::new(path.clone(), Arc::new(run.clone()));
        run.revision = 1;
        publication.update(Arc::new(run.clone()));
        run.revision = 2;
        publication.update(Arc::new(run.clone()));
        run.revision = 3;
        publication.finish(Arc::new(run)).await?;
        let recorded: serde_json::Value = serde_json::from_slice(&std::fs::read(&path)?)?;
        assert_eq!(recorded["run"]["revision"], 3);
        Ok(())
    }

    /// A failed terminal write retains its I/O cause.
    #[tokio::test]
    async fn finish_reports_storage_failure() -> Result<()> {
        let root = tempfile::tempdir()?;
        let parent = root.path().join("blocked");
        std::fs::write(&parent, "not a directory")?;
        let path = parent.join("record.json");
        let run = Arc::new(run());
        let publication = CheckPublication::new(path.clone(), Arc::clone(&run));
        let error = publication.finish(run).await.unwrap_err();
        assert!(error.chain().any(|cause| cause.is::<std::io::Error>()));
        Ok(())
    }
}
