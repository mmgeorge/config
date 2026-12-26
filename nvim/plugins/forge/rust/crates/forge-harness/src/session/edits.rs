//! Order successful workspace mutations across a root invocation and its children.
use super::{Exchange, Session, SessionTimeline, TimelineChange};
use crate::error::Result;
use forge_exchange::{
    HostFileChange,
    change::replay::EditLedger,
    metrics::LiveEdits,
    turn::{ToolLifecycle, ToolState},
};
use forge_provider_api::{InvocationScope, ItemId, ProviderChangeSet, host_tools::ToolCallId};
use std::{
    collections::{HashMap, HashSet, hash_map::Entry},
    sync::{Arc, Mutex, Weak},
};
use tokio::sync::watch;

type Replay = watch::Receiver<Option<Arc<EditLedger>>>;

enum FileEdit {
    Started(usize),
    HostReported,
    NativeCompleted,
}

/// Track file changes for the root exchange and order their ledger updates.
pub(super) struct ExchangeEdits {
    pub(super) exchange_id: forge_provider_api::ExchangeId,
    /// Opening checkpoint the edits and the closing comparison start from.
    pub(super) baseline: Option<Arc<forge_checkpoint::CheckpointRecord>>,
    view: LiveEdits,
    host_callbacks: HashSet<(InvocationScope, ToolCallId)>,
    native_edits: HashMap<(InvocationScope, ItemId), FileEdit>,
    revision: usize,
    tail: Option<Replay>,
    pending: bool,
    lifetime: Arc<()>,
}

impl ExchangeEdits {
    pub(super) fn open(exchange: &Exchange) -> Self {
        let view = exchange
            .metrics
            .live_edits
            .clone()
            .expect("admitted exchange tracks live edits");
        Self {
            exchange_id: exchange.id.as_str().into(),
            baseline: None,
            view,
            host_callbacks: HashSet::new(),
            native_edits: HashMap::new(),
            revision: 0,
            tail: None,
            pending: false,
            lifetime: Arc::new(()),
        }
    }

    pub(super) fn capture(&self) -> EditCapture {
        EditCapture {
            revision: self.revision,
            tail: self.tail.clone(),
        }
    }

    /// Get the revision of the latest accepted workspace edit.
    pub(super) fn revision(&self) -> usize {
        self.revision
    }

    pub(super) fn take_patch(
        &mut self,
        session: &str,
        timeline: &Arc<Mutex<SessionTimeline>>,
    ) -> Option<PendingEditPatch> {
        if !std::mem::take(&mut self.pending) {
            return None;
        }
        Some(PendingEditPatch {
            replay: self.tail.as_ref().expect("pending edit worker").clone(),
            session_id: session.to_owned(),
            exchange_id: self.exchange_id.clone(),
            timeline: timeline.clone(),
            lifetime: Arc::downgrade(&self.lifetime),
            revision: self.revision,
        })
    }

    fn enqueue(
        &mut self,
        objects: forge_checkpoint::ObjectStore,
        repositories: Arc<forge_git::store::RepositoryStore>,
        changes: ProviderChangeSet,
        started: usize,
    ) {
        let before = self.baseline.clone();
        self.revision += 1;
        let revision = self.revision;
        self.view.enqueue(revision, &changes);
        let previous = self.tail.take();
        let (sender, replay) = watch::channel(None);
        self.tail = Some(replay);
        self.pending = true;
        let view = self.view.clone();
        if before.is_none() && previous.is_none() {
            let mut ledger = EditLedger::default();
            ledger.record_ordered(&objects, None, &changes, started, revision);
            let result = Arc::new(ledger);
            view.publish(result.view());
            sender.send_replace(Some(result));
            return;
        }
        // Wait for the preceding operation before reserving a worker. Otherwise a
        // long chain could occupy every pool slot waiting for its own predecessor.
        tokio::spawn(async move {
            let mut ledger = match previous {
                Some(previous) => completed(previous).await,
                None => Arc::new(EditLedger::default()),
            };
            let work = repositories
                .reads
                .submit_wait(move |_| {
                    let edits = Arc::make_mut(&mut ledger);
                    edits.record_ordered(&objects, before.as_deref(), &changes, started, revision);
                    Ok(ledger)
                })
                .await;
            let result = match work {
                Ok(task) => task.finish().await.unwrap_or_else(|_| incomplete()),
                Err(_) => incomplete(),
            };
            view.publish(result.view());
            sender.send_replace(Some(result));
        });
    }
}

/// Freeze the ordered prefix with the existing final capture job.
pub(super) struct EditCapture {
    pub(super) revision: usize,
    tail: Option<Replay>,
}

impl EditCapture {
    pub(super) async fn ledger(self) -> Arc<EditLedger> {
        match self.tail {
            Some(replay) => completed(replay).await,
            None => Arc::new(EditLedger::default()),
        }
    }
}

/// Deliver the newest result after its tool patch, outside session state ownership.
pub(super) struct PendingEditPatch {
    pub(super) session_id: String,
    exchange_id: forge_provider_api::ExchangeId,
    timeline: Arc<Mutex<SessionTimeline>>,
    replay: Replay,
    lifetime: Weak<()>,
    revision: usize,
}

impl PendingEditPatch {
    pub(super) async fn resolve(&self) -> Result<Option<TimelineChange>> {
        let edits = completed(self.replay.clone()).await;
        let mut timeline = SessionTimeline::lock(&self.timeline)?;
        if self.lifetime.upgrade().is_none() {
            return Ok(None);
        }
        timeline.refresh_edits(self.exchange_id.as_str(), self.revision, &edits.view())
    }
}

impl Session {
    /// Merge a native file change after its exact turn and item have been admitted.
    pub(super) fn record_edit(
        &mut self,
        exchange: &Exchange,
        change: &crate::session::ExchangeChange,
    ) {
        use crate::session::{ExchangeChange, ToolEdit};
        let ExchangeChange::Tool(ToolEdit::Lifecycle(update)) = change else {
            return;
        };
        let Some((_, tool, _)) = exchange.tool_history_record(&update.call) else {
            return;
        };
        if tool.kind != "file_change" {
            return;
        }
        let call = &update.call;
        let root_id = if exchange.opening == crate::session::ExchangeOpening::NativeAgent {
            call.turn.scope.exchange_id.as_str()
        } else {
            exchange.id.as_str()
        };
        let Some(root) = self
            .edits
            .as_mut()
            .filter(|root| root.exchange_id.as_str() == root_id)
        else {
            return;
        };
        // Admission has already matched the native thread and turn to this scope.
        let key = (call.turn.scope.clone(), call.item_id.clone());
        if !matches!(update.lifecycle, ToolLifecycle::Completed) {
            root.native_edits
                .entry(key)
                .or_insert(FileEdit::Started(root.revision));
            return;
        }
        if tool.failed || tool.state() != ToolState::Completed {
            if let Entry::Occupied(entry) = root.native_edits.entry(key)
                && matches!(entry.get(), FileEdit::Started(_))
            {
                entry.remove();
            }
            return;
        }
        let started = match root.native_edits.insert(key, FileEdit::NativeCompleted) {
            Some(FileEdit::Started(revision)) => revision,
            None => root.revision,
            Some(FileEdit::HostReported | FileEdit::NativeCompleted) => return,
        };
        root.enqueue(
            self.store.objects.clone(),
            self.runtime.repositories.clone(),
            tool.change.clone(),
            started,
        );
    }

    /// Merge a committed host callback and record any native item it describes.
    pub(super) fn record_lsp_edit(&mut self, change: &HostFileChange) {
        let Some(root) = self
            .edits
            .as_mut()
            .filter(|root| root.exchange_id == change.scope.exchange_id)
        else {
            return;
        };
        // A replay of an earlier callback can supply its correlation for the first time.
        let already_native = change.native_item_id.as_ref().is_some_and(|item| {
            let edit = root
                .native_edits
                .entry((change.scope.clone(), item.clone()))
                .or_insert(FileEdit::HostReported);
            if matches!(edit, FileEdit::NativeCompleted) {
                return true;
            }
            *edit = FileEdit::HostReported;
            false
        });
        if root
            .host_callbacks
            .insert((change.scope.clone(), change.call_id.clone()))
            && !already_native
        {
            root.enqueue(
                self.store.objects.clone(),
                self.runtime.repositories.clone(),
                change.changes.clone(),
                root.revision,
            );
        }
    }
}

async fn completed(mut replay: Replay) -> Arc<EditLedger> {
    match replay.wait_for(Option::is_some).await {
        Ok(ready) => ready.as_ref().expect("ready edit ledger").clone(),
        Err(_) => incomplete(),
    }
}

fn incomplete() -> Arc<EditLedger> {
    let mut ledger = EditLedger::default();
    ledger.mark_incomplete();
    Arc::new(ledger)
}
