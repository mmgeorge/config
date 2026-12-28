use {
  crate::session::{
    service::EventEmitter,
    timeline::TimelineChange,
    updates::SessionUpdate,
  },
  std::sync::{Arc, Mutex},
  tokio::{sync::mpsc, task::JoinHandle},
};

/// Publish pending check failures followed by the latest view invalidation.
#[derive(Debug, Default)]
pub(crate) struct CheckEvent {
  latest_change: Option<TimelineChange>,
  failures: Vec<CheckFailure>,
}

impl CheckEvent {
  /// Expand one check observation into ordered session updates.
  pub(crate) fn into_updates(self) -> impl Iterator<Item = SessionUpdate> {
    let Self { latest_change, failures } = self;
    let progress = latest_change.map(|change| {
      [SessionUpdate::ChecksChanged, SessionUpdate::DocumentChanged(change)]
    });
    failures
      .into_iter()
      .map(|CheckFailure { run_id, error }| SessionUpdate::CheckFailure { run_id, error })
      .chain(progress.into_iter().flatten())
  }
}

#[derive(Debug)]
struct CheckFailure {
  run_id: String,
  error: String,
}

/// Coalesce view invalidations while preserving error order.
pub(super) struct CheckProgressUpdates {
  pending: Arc<Mutex<CheckEvent>>,
  wake: mpsc::Sender<()>,
  _worker: JoinHandle<()>,
}

impl CheckProgressUpdates {
  /// Start a check event worker with one pending progress slot.
  pub(super) fn new(events: EventEmitter<super::CheckSupervisor>) -> Self {
    let pending = Arc::new(Mutex::new(CheckEvent::default()));
    let (wake, mut receiver) = mpsc::channel(1);
    let queue = Arc::clone(&pending);
    let worker = tokio::spawn(async move {
      while receiver.recv().await.is_some() {
        let pending = std::mem::take(&mut *queue.lock().expect("check progress lock poisoned"));
        if let Err(error) = events.emit(pending) {
          tracing::warn!(%error, "could not emit check progress");
        }
      }
    });
    Self {
      pending,
      wake,
      _worker: worker,
    }
  }

  /// Retain the latest complete view invalidation without waiting for transport
  /// capacity.
  pub(super) fn refresh(&self, change: TimelineChange) {
    self
      .pending
      .lock()
      .expect("check progress lock poisoned")
      .latest_change = Some(change);
    let _ = self.wake.try_send(());
  }

  /// Queue a unique error before the next progress update.
  pub(super) fn error(&self, run_id: String, error: String) {
    self
      .pending
      .lock()
      .expect("check progress lock poisoned")
      .failures
      .push(CheckFailure { run_id, error });
    let _ = self.wake.try_send(());
  }
}

#[cfg(test)]
mod tests {
  use {
    super::*,
    crate::{
      error::{Context, Result},
      session::output::SessionOutput,
    },
    forge_protocol::{contract::SessionEventName, outbound},
  };

  /// Verify coalescing when several updates arrive before the worker wakes.
  /// Public check requests cannot schedule this shared pending slot directly.
  #[tokio::test]
  async fn check_updates_preserve_errors_and_coalesce_progress() -> Result<()> {
    let output = Arc::new(SessionOutput::new("session")?);
    let (sender, mut receiver) = outbound::channel();
    output.attach(sender)?;
    let progress = CheckProgressUpdates::new(EventEmitter::new(output));
    for revision in 1..=2 {
      progress.refresh(TimelineChange::status_changed("session".into(), revision));
    }
    progress.error("run".into(), "Check failed".into());

    for expected in [
      SessionEventName::ProviderEvent,
      SessionEventName::ChecksChanged,
    ] {
      let (outbound::Message::SessionEvent(event), _) =
        receiver.recv().await.context("the client disconnected")?
      else {
        panic!("expected a session event");
      };
      assert_eq!(event.event, expected.as_str());
    }
    assert!(receiver.try_recv().is_err());
    Ok(())
  }
}
