use {
  crate::session::{editor::SessionEditor, timeline::TimelineChange, updates::SessionUpdate},
  std::sync::{Arc, Mutex},
  tokio::{sync::mpsc, task::JoinHandle},
};

/// Coalesce view invalidations while preserving error order.
pub(super) struct CheckProgressUpdates {
  pending: Arc<Mutex<PendingCheckUpdates>>,
  wake: mpsc::Sender<()>,
  _worker: JoinHandle<()>,
}

impl CheckProgressUpdates {
  /// Start an editor update worker with one pending progress slot.
  pub(super) fn new(editor: Arc<SessionEditor>) -> Self {
    let pending = Arc::new(Mutex::new(PendingCheckUpdates::default()));
    let (wake, mut receiver) = mpsc::channel(1);
    let queue = Arc::clone(&pending);
    let worker = tokio::spawn(async move {
      while receiver.recv().await.is_some() {
        let pending = std::mem::take(&mut *queue.lock().expect("check progress lock poisoned"));
        if let Err(error) = pending.send(&editor) {
          tracing::warn!(%error, "check updates could not reach the editor");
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
  pub(super) fn error(&self, update: SessionUpdate) {
    self
      .pending
      .lock()
      .expect("check progress lock poisoned")
      .errors
      .push(update);
    let _ = self.wake.try_send(());
  }
}

#[derive(Default)]
struct PendingCheckUpdates {
  latest_change: Option<TimelineChange>,
  errors: Vec<SessionUpdate>,
}

impl PendingCheckUpdates {
  fn send(self, editor: &SessionEditor) -> crate::error::Result<()> {
    let mut updates = self.errors;
    if let Some(change) = self.latest_change {
      updates.push(SessionUpdate::ChecksChanged);
      updates.push(SessionUpdate::DocumentChanged(change));
    }
    let events = updates
      .iter()
      .map(|update| update.editor_update(editor.session_id()))
      .collect::<Result<Vec<_>, _>>()?;
    editor.send_batch(events)?;
    Ok(())
  }
}

#[cfg(test)]
mod tests {
  use {
    super::*,
    crate::error::{Context, Result},
    forge_protocol::{contract::SessionEventName, message::OutboundMessage},
  };

  /// Deliver an error ahead of the single progress change that replaces earlier
  /// ones.
  #[tokio::test]
  async fn check_updates_preserve_errors_and_coalesce_progress() -> Result<()> {
    let editor = Arc::new(SessionEditor::new("session")?);
    let (sender, mut receiver) = forge_protocol::outbound::channel();
    editor.attach(sender)?;
    let progress = CheckProgressUpdates::new(editor);
    for revision in 1..=2 {
      progress.refresh(TimelineChange::status_changed("session".into(), revision));
    }
    progress.error(SessionUpdate::CheckFailure {
      run_id: "run".into(),
      error: "Check failed".into(),
    });

    for expected in [
      SessionEventName::ProviderEvent,
      SessionEventName::ChecksChanged,
    ] {
      let (OutboundMessage::Event(event), _) =
        receiver.recv().await.context("the editor disconnected")?
      else {
        panic!("expected a session event");
      };
      assert_eq!(event.event, expected.as_str());
    }
    assert!(receiver.try_recv().is_err());
    Ok(())
  }
}
