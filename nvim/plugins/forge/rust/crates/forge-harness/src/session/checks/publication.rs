use crate::error::Result;
use crate::session::state::publication::{SessionUpdate, SessionUpdateSink};
use std::sync::Arc;
use tokio::task::JoinHandle;

/// Coalesces view invalidations without retaining a completed run's transport.
pub(super) struct CheckNotification {
    pending: Arc<std::sync::Mutex<PendingNotice>>,
    wake: tokio::sync::mpsc::Sender<()>,
    _worker: JoinHandle<()>,
}

#[derive(Default)]
struct PendingNotice {
    latest: Option<(
        Option<SessionUpdateSink>,
        crate::session::updates::stream::TimelinePatch,
    )>,
    error: Vec<(SessionUpdateSink, SessionUpdate)>,
}

impl CheckNotification {
    /// Starts a delivery worker with one pending progress slot.
    pub(super) fn new(
        session_id: String,
        publications: Option<Arc<crate::session::SessionPublications>>,
    ) -> Self {
        let pending = Arc::new(std::sync::Mutex::new(PendingNotice::default()));
        let (wake, mut receiver) = tokio::sync::mpsc::channel(1);
        let queue = Arc::clone(&pending);
        let worker = tokio::spawn(async move {
            while receiver.recv().await.is_some() {
                let (latest, errors) = {
                    let mut pending = queue.lock().expect("check notification lock poisoned");
                    (pending.latest.take(), std::mem::take(&mut pending.error))
                };
                if let Some(publications) = &publications {
                    use crate::session::state::publication::encode_session_event;
                    let _ = (|| -> Result<()> {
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
                            .map(|update| encode_session_event(&session_id, update))
                            .collect::<Result<Vec<_>, _>>()?;
                        publications.publish_batch(events)?;
                        Ok(())
                    })();
                    continue;
                }
                for (sink, event) in errors {
                    let _ = sink.send_wait(event).await;
                }
                if let Some((Some(sink), patch)) = latest {
                    let _ = sink.send_wait(SessionUpdate::ChecksChanged).await;
                    let event = SessionUpdate::DocumentChanged { patch };
                    // Finish an admitted multipart transfer before replacing pending progress.
                    let _ = sink.send_wait(event).await;
                }
            }
        });
        Self {
            pending,
            wake,
            _worker: worker,
        }
    }

    /// Retains the latest complete view invalidation without waiting for transport capacity.
    pub(super) fn publish(
        &self,
        sink: Option<&SessionUpdateSink>,
        patch: crate::session::updates::stream::TimelinePatch,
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
        let _ = self.wake.try_send(());
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Build the ordinary serialized history contract without starting a check process.
    #[tokio::test]
    async fn standalone_notifications_preserve_errors_and_coalesce_progress() -> Result<()> {
        use crate::session::updates::stream::TimelinePatch;

        let observer = CheckNotification::new("session".into(), None);
        let (sink, mut stream) = crate::session::state::publication::channel();
        for revision in 1..=2 {
            observer.publish(
                Some(&sink),
                TimelinePatch {
                    session_id: "session".into(),
                    base_revision: revision - 1,
                    revision,
                    operation: Vec::new(),
                    status: None,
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
