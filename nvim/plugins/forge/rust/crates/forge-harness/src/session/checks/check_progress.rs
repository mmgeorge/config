use crate::session::editor::SessionEditor;
use crate::session::timeline::TimelineChange;
use crate::session::updates::{SessionUpdate, SessionUpdateSink};
use std::sync::{Arc, Mutex};
use tokio::sync::mpsc;
use tokio::task::JoinHandle;

/// Coalesce view invalidations while preserving error order.
pub(super) struct CheckProgressUpdates {
    pending: Arc<Mutex<PendingCheckUpdates>>,
    wake: mpsc::Sender<()>,
    _worker: JoinHandle<()>,
}

impl CheckProgressUpdates {
    /// Start an editor update worker with one pending progress slot.
    pub(super) fn new(
        session_id: String,
        editor: Option<Arc<SessionEditor>>,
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
                if let Some(editor) = &editor {
                    pending.send(&session_id, editor);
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
    pub(super) fn refresh(&self, sink: Option<&SessionUpdateSink>, change: TimelineChange) {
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
    fn send(self, session_id: &str, editor: &SessionEditor) {
        let mut updates = self.errors.into_iter().map(|(_, event)| event).collect::<Vec<_>>();
        if let Some((_, change)) = self.latest_change {
            updates.push(SessionUpdate::ChecksChanged);
            updates.push(SessionUpdate::DocumentChanged(change));
        }
        let events = updates
            .iter()
            .map(|update| update.editor_event(session_id))
            .collect::<Result<Vec<_>, _>>();
        if let Ok(events) = events {
            let _ = editor.send_batch(events);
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
    async fn check_updates_preserve_errors_and_coalesce_progress() -> Result<()> {
        let progress = CheckProgressUpdates::new("session".into(), None);
        let (sink, mut stream) = crate::session::updates::channel();
        for revision in 1..=2 {
            progress.refresh(
                Some(&sink),
                TimelineChange::status_changed("session".into(), revision),
            );
        }
        progress.error(
            &sink,
            SessionUpdate::CheckFailure {
                run_id: "run".into(),
                error: "Check failed".into(),
            },
        );

        assert!(matches!(
            stream.recv().await.as_deref(),
            Some(SessionUpdate::CheckFailure { .. })
        ));
        assert!(matches!(
            stream.recv().await.as_deref(),
            Some(SessionUpdate::ChecksChanged)
        ));
        assert!(matches!(
            stream.recv().await.as_deref(),
            Some(SessionUpdate::DocumentChanged(change)) if change.revision == 2
        ));
        Ok(())
    }
}
