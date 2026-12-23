//! Order successful workspace mutations across a root invocation and its children.
use super::{Exchange, SessionPresentation, SessionState, TimelinePatch};
use crate::error::Result;
use forge_exchange::{
    HostFileChange,
    change::replay::EditLedger,
    metrics::LiveEdits,
    turn::{ToolAddress, ToolState},
};
use forge_provider_api::{InvocationScope, ItemId, ProviderChangeSet, control::ToolCallId};
use std::{
    collections::{HashMap, HashSet},
    sync::{Arc, Mutex, Weak},
};
use tokio::sync::watch;

type Replay = watch::Receiver<Option<Arc<EditLedger>>>;

/// Retain only this exchange's input identities and the latest worker.
pub(super) struct RootEdits {
    pub(super) owner: String,
    view: LiveEdits,
    host: HashSet<(InvocationScope, ToolCallId)>,
    correlated: HashSet<(InvocationScope, ItemId)>,
    native: HashSet<ToolAddress>,
    started: HashMap<ToolAddress, usize>,
    revision: usize,
    tail: Option<Replay>,
    pending: Mutex<Option<Replay>>,
    current: Arc<()>,
}

impl RootEdits {
    pub(super) fn open(exchange: &mut Exchange) -> Self {
        let view = LiveEdits::default();
        exchange.metrics.live_edits = Some(view.clone());
        Self {
            owner: exchange.id.clone(),
            view,
            host: HashSet::new(),
            correlated: HashSet::new(),
            native: HashSet::new(),
            started: HashMap::new(),
            revision: 0,
            tail: None,
            pending: Mutex::new(None),
            current: Arc::new(()),
        }
    }

    pub(super) fn capture(&self) -> EditCapture {
        EditCapture {
            revision: self.revision,
            tail: self.tail.clone(),
        }
    }

    pub(super) fn publication(
        &self,
        session: &str,
        presentation: &Arc<Mutex<SessionPresentation>>,
    ) -> Option<EditPublication> {
        Some(EditPublication {
            replay: self.pending.lock().expect("edit publication").take()?,
            session_id: session.to_owned(),
            root: self.owner.clone(),
            presentation: presentation.clone(),
            current: Arc::downgrade(&self.current),
            plan_revision: self.view.plan_revision(),
        })
    }

    fn enqueue(
        &mut self,
        objects: forge_checkpoint::ObjectStore,
        repositories: Arc<forge_git::store::RepositoryStore>,
        before: Option<Arc<forge_checkpoint::CheckpointRecord>>,
        changes: ProviderChangeSet,
        started: usize,
    ) {
        self.revision += 1;
        let revision = self.revision;
        if changes
            .files()
            .iter()
            .any(forge_exchange::change::authoring_change)
        {
            self.view.note_plan_edit(revision);
        }
        let previous = self.tail.take();
        let (sender, replay) = watch::channel(None);
        self.tail = Some(replay.clone());
        *self.pending.get_mut().expect("edit publication") = Some(replay);
        self.current = Arc::new(());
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
            let bytes = changes.files().iter().map(|file| file.diff.len()).sum();
            let work = repositories
                .reads
                .submit_wait(bytes, move |_| {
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
pub(super) struct EditPublication {
    pub(super) session_id: String,
    root: String,
    presentation: Arc<Mutex<SessionPresentation>>,
    replay: Replay,
    current: Weak<()>,
    plan_revision: Option<usize>,
}

impl EditPublication {
    pub(super) async fn project(&self) -> Result<Option<TimelinePatch>> {
        let edits = completed(self.replay.clone()).await;
        let mut presentation = self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?;
        if self.current.upgrade().is_none() {
            return Ok(None);
        }
        presentation.update_reported_edits(&self.root, edits.view(), self.plan_revision)
    }
}

impl SessionState {
    fn owns_report(&self, exchange_id: &str) -> bool {
        self.reported_edits
            .as_ref()
            .is_some_and(|root| root.owner == exchange_id)
    }

    pub(super) fn observe_edit(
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
        let report_owner = if exchange.opening == crate::session::ExchangeOpening::NativeAgent {
            update.call.turn.scope.exchange_id.as_str()
        } else {
            exchange.id.as_str()
        };
        if tool.kind != "file_change" || !self.owns_report(report_owner) {
            return;
        }
        let root = self.reported_edits.as_mut().expect("verified root");
        let call = &update.call;
        if !matches!(
            update.lifecycle,
            forge_exchange::turn::ToolLifecycle::Completed
        ) {
            root.started.entry(call.clone()).or_insert(root.revision);
            return;
        }
        let started = root.started.remove(call).unwrap_or(root.revision);
        if tool.failed
            || tool.state() != ToolState::Completed
            || !root.native.insert(call.clone())
            || root
                .correlated
                .contains(&(call.turn.scope.clone(), call.item_id.clone()))
        {
            return;
        }
        root.enqueue(
            self.store.objects.clone(),
            self.repositories.clone(),
            self.resident_workspace_baseline.clone(),
            tool.change.clone(),
            started,
        );
    }

    pub(super) fn observe_host_edit(&mut self, change: &HostFileChange) {
        if !self.owns_report(change.scope.exchange_id.as_str()) {
            return;
        }
        let root = self.reported_edits.as_mut().expect("verified root");
        let already_native = change.native_item_id.as_ref().is_some_and(|item| {
            root.correlated.insert((change.scope.clone(), item.clone()));
            root.native
                .iter()
                .any(|call| call.turn.scope == change.scope && call.item_id == *item)
        });
        if root
            .host
            .insert((change.scope.clone(), change.call_id.clone()))
            && !already_native
        {
            root.enqueue(
                self.store.objects.clone(),
                self.repositories.clone(),
                self.resident_workspace_baseline.clone(),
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
