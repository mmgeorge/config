//! Collect edits and editor events while the session is locked.

use super::updates::{SessionUpdate, SessionUpdateSink};
use crate::session::EditorUpdate;

impl super::Session {
    /// Collect changes under the session lock and send them after releasing it.
    pub(super) fn pending_updates(
        &mut self,
        updates: Vec<SessionUpdate>,
    ) -> crate::error::Result<PendingUpdates> {
        self.pending_updates_with_events(updates, Vec::new())
    }

    pub(super) fn pending_updates_with_events(
        &mut self,
        mut updates: Vec<SessionUpdate>,
        mut events: Vec<EditorUpdate>,
    ) -> crate::error::Result<PendingUpdates> {
        self.accept_updates(&mut updates);
        if self.event_sink.is_none() {
            self.encode_updates(&updates, &mut events)?;
        }
        Ok(PendingUpdates {
            edits: self.take_edit_patch(),
            sink: self.event_sink.clone(),
            updates,
            events,
        })
    }

    /// Encode events outside a request. Edit replay can finish after its update stream closes.
    pub(super) fn editor_events(
        &mut self,
        mut updates: Vec<SessionUpdate>,
    ) -> crate::error::Result<Vec<EditorUpdate>> {
        self.accept_updates(&mut updates);
        let mut events = Vec::with_capacity(updates.len());
        self.encode_updates(&updates, &mut events)?;
        if self.session_updates.is_some()
            && let Some(edits) = self.take_edit_patch()
        {
            let pending_updates = PendingUpdates {
                edits: Some(edits),
                sink: self.session_updates.clone(),
                updates: Vec::new(),
                events: Vec::new(),
            };
            tokio::spawn(async move {
                if let Err(error) = pending_updates.send().await {
                    tracing::warn!(%error, "session edit update failed");
                }
            });
        }
        Ok(events)
    }

    pub(super) fn accept_updates(&self, updates: &mut Vec<SessionUpdate>) {
        updates.retain(|update| {
            !matches!(update,
                SessionUpdate::DocumentChanged(change) if change.is_empty()
            )
        });
        if updates.iter().any(SessionUpdate::changes_input_readiness) {
            self.view.input.changed.notify_one();
        }
    }

    fn encode_updates(
        &self,
        updates: &[SessionUpdate],
        events: &mut Vec<EditorUpdate>,
    ) -> crate::error::Result<()> {
        for update in updates {
            events.push(update.editor_update(&self.info.id)?);
        }
        Ok(())
    }

    fn take_edit_patch(&mut self) -> Option<super::edits::PendingEditPatch> {
        self.edits
            .as_mut()?
            .take_patch(&self.info.id, &self.view.timeline)
    }
}

/// Own ordered session updates after the state lock is released.
pub(crate) struct PendingUpdates {
    edits: Option<super::edits::PendingEditPatch>,
    sink: Option<SessionUpdateSink>,
    pub(super) updates: Vec<SessionUpdate>,
    pub(super) events: Vec<EditorUpdate>,
}

impl PendingUpdates {
    pub(super) fn from_events(events: Vec<EditorUpdate>) -> Self {
        Self {
            events,
            edits: None,
            sink: None,
            updates: Vec::new(),
        }
    }

    /// Coalesce adjacent document changes and keep the newest cumulative edit replay.
    pub(super) fn append_to(mut self, combined: &mut Option<Self>) {
        if self.edits.is_none() && self.updates.is_empty() && self.events.is_empty() {
            return;
        }
        let target = combined.get_or_insert_with(|| Self::from_events(Vec::new()));
        if self.edits.is_some() {
            target.edits = self.edits;
        }
        if target.sink.is_none() {
            target.sink = self.sink;
        }
        for update in self.updates {
            push_coalesced_update(&mut target.updates, update);
        }
        target.events.append(&mut self.events);
    }

    /// Deliver queued updates in order and collect events for non-streaming callers.
    pub(crate) async fn send(mut self) -> crate::error::Result<Vec<EditorUpdate>> {
        if let Some(edits) = self.edits.take()
            && let Some(patch) = edits.resolve().await?
            && !patch.is_empty()
        {
            let update = SessionUpdate::DocumentChanged(patch);
            if self.sink.is_none() {
                self.events.push(update.editor_update(&edits.session_id)?);
            }
            self.updates.push(update);
        }
        if let Some(sink) = self.sink {
            for update in self.updates {
                sink.send_wait(update).await?;
            }
        }
        Ok(self.events)
    }

    /// Take the updates without also sending their encoded copies.
    pub(crate) fn into_updates(self) -> Vec<SessionUpdate> {
        self.updates
    }

    /// Wait until the session has handled every update in this batch.
    pub(crate) async fn send_and_flush(self) -> crate::error::Result<Vec<EditorUpdate>> {
        let sink = self.sink.clone();
        let events = self.send().await?;
        if let Some(sink) = sink {
            sink.flush().await?;
        }
        Ok(events)
    }
}

fn push_coalesced_update(updates: &mut Vec<SessionUpdate>, update: SessionUpdate) {
    let SessionUpdate::DocumentChanged(change) = update else {
        updates.push(update);
        return;
    };
    if let Some(SessionUpdate::DocumentChanged(previous)) = updates.last_mut()
        && !previous.is_handoff()
    {
        previous.revision = previous.revision.max(change.revision);
        if change.status.is_some() {
            previous.status = change.status;
        }
        return;
    }
    updates.push(SessionUpdate::DocumentChanged(change));
}
