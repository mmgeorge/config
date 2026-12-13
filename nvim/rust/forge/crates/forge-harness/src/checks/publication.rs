use crate::broker::publication::{SessionUpdate, SessionUpdateSink};
use anyhow::Result;
use std::sync::Arc;
use tokio::task::JoinHandle;

#[derive(serde::Serialize)]
struct DeliveryFailure {
    error: String,
}

#[derive(serde::Serialize)]
struct WorkerClosed {}

/// Coalesces view invalidations without retaining a completed run's transport.
pub(super) struct CheckNotification {
    pending: Arc<std::sync::Mutex<PendingNotice>>,
    wake: tokio::sync::mpsc::Sender<()>,
    _worker: JoinHandle<()>,
    trace: Arc<forge_trace::TraceStore>,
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
        trace: Arc<forge_trace::TraceStore>,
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
                            DeliveryFailure {
                                error: error.to_string(),
                            },
                        );
                    }
                    continue;
                }
                for (sink, event) in errors {
                    if let Err(error) = sink.send_wait(event).await {
                        worker_trace.record(
                            &worker_session,
                            "checks.error_delivery_failed",
                            DeliveryFailure {
                                error: error.to_string(),
                            },
                        );
                    }
                }
                if let Some((Some(sink), patch)) = latest {
                    if let Err(error) = sink.send_wait(SessionUpdate::ChecksChanged).await {
                        worker_trace.record(
                            &worker_session,
                            "checks.catalog_delivery_failed",
                            DeliveryFailure {
                                error: error.to_string(),
                            },
                        );
                    }
                    let event = SessionUpdate::DocumentChanged { patch };
                    // Finish an admitted multipart transfer before replacing pending progress.
                    if let Err(error) = sink.send_wait(event).await {
                        worker_trace.record(
                            &worker_session,
                            "checks.presentation_delivery_failed",
                            DeliveryFailure {
                                error: error.to_string(),
                            },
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
                WorkerClosed {},
            );
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Build the ordinary serialized history contract without starting a check process.
    #[tokio::test]
    async fn standalone_notifications_preserve_errors_and_coalesce_progress() -> Result<()> {
        use crate::timeline::stream::TimelinePatch;

        let root = tempfile::tempdir()?;
        let observer = CheckNotification::new(
            Arc::new(crate::trace::open(root.path())?),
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
}
