use crate::session::publication::SessionPublications;
use crate::session::timeline::TimelineChange;
use crate::session::updates::{SessionUpdate, SessionUpdateSink, encode_session_event};
use std::sync::{Arc, Mutex};
use tokio::sync::mpsc;
use tokio::task::JoinHandle;

/// Coalesce view invalidations while preserving error order.
pub(super) struct CheckProgressPublisher {
    pending: Arc<Mutex<PendingCheckUpdates>>,
    wake: mpsc::Sender<()>,
    _worker: JoinHandle<()>,
}

impl CheckProgressPublisher {
    /// Start a delivery worker with one pending progress slot.
    pub(super) fn new(
        session_id: String,
        publications: Option<Arc<SessionPublications>>,
    ) -> Self {
        let pending = Arc::new(Mutex::new(PendingCheckUpdates::default()));
        let (wake, mut receiver) = mpsc::channel(1);
        let queue = Arc::clone(&pending);
        let worker = tokio::spawn(async move {
            while receiver.recv().await.is_some() {
                let pending = {
                    let mut pending = queue.lock().expect("check progress lock poisoned");
                    std::mem::take(&mut *pending)
                };
                if let Some(publications) = &publications {
                    pending.publish_batch(&session_id, publications);
                } else {
                    pending.send_standalone().await;
                }
            }
        });
        Self {
            pending,
            wake,
            _worker: worker,
        }
    }

    /// Retain the latest complete view invalidation without waiting for transport capacity.
    pub(super) fn publish(&self, sink: Option<&SessionUpdateSink>, change: TimelineChange) {
        self.pending
            .lock()
            .expect("check progress lock poisoned")
            .latest_change = Some((sink.cloned(), change));
        let _ = self.wake.try_send(());
    }

    /// Queue a unique error before the next progress update.
    pub(super) fn error(&self, sink: &SessionUpdateSink, event: SessionUpdate) {
        self.pending
            .lock()
            .expect("check progress lock poisoned")
            .errors
            .push((sink.clone(), event));
        let _ = self.wake.try_send(());
    }
}

#[derive(Default)]
struct PendingCheckUpdates {
    latest_change: Option<(Option<SessionUpdateSink>, TimelineChange)>,
    errors: Vec<(SessionUpdateSink, SessionUpdate)>,
}

impl PendingCheckUpdates {
    fn publish_batch(self, session_id: &str, publications: &SessionPublications) {
        let mut updates = self.errors.into_iter().map(|(_, event)| event).collect::<Vec<_>>();
        if let Some((_, change)) = self.latest_change {
            updates.push(SessionUpdate::ChecksChanged);
            updates.push(SessionUpdate::DocumentChanged(change));
        }
        let events = updates
            .iter()
            .map(|update| encode_session_event(session_id, update))
            .collect::<Result<Vec<_>, _>>();
        if let Ok(events) = events {
            let _ = publications.publish_batch(events);
        }
    }

    async fn send_standalone(self) {
        for (sink, event) in self.errors {
            let _ = sink.send_wait(event).await;
        }
        if let Some((Some(sink), change)) = self.latest_change {
            let _ = sink.send_wait(SessionUpdate::ChecksChanged).await;
            // Finish an admitted multipart transfer before replacing pending progress.
            let _ = sink.send_wait(SessionUpdate::DocumentChanged(change)).await;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::error::Result;

    /// Build the ordinary serialized history contract without starting a check process.
    #[tokio::test]
    async fn standalone_notifications_preserve_errors_and_coalesce_progress() -> Result<()> {
        let observer = CheckProgressPublisher::new("session".into(), None);
        let (sink, mut stream) = crate::session::updates::channel();
        for revision in 1..=2 {
            observer.publish(
                Some(&sink),
                TimelineChange::status_changed("session".into(), revision),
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
            Some(SessionUpdate::DocumentChanged(change)) if change.revision == 2
        ));
        Ok(())
    }
}
