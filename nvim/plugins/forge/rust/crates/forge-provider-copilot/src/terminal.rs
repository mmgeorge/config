use crate::error::{native_failure, sdk_failure};
use forge_provider_api::terminal::TerminalInventory;
use forge_provider_api::{
    AdapterActivity, FailureDisposition, ProviderError, ProviderErrorKind, ProviderEventSink,
    ProviderOperation, ProviderOperationError, ProviderPhase, ThreadEvent, ThreadId,
};
use forge_provider_runtime::error::LockUnpoisoned;
use std::sync::{Arc, Weak};
use tokio::sync::watch;
use tokio::task::JoinSet;

/// Identify the independently owned native inventories contributing to one binding.
#[derive(Clone, Copy)]
pub(super) enum TerminalSource {
    Main,
    Helper,
}

/// Serialize complete binding inventories instead of letting independent readers replace each other.
pub(super) struct TerminalPublisher {
    owner: forge_provider_api::ThreadId,
    sink: forge_provider_api::ProviderEventSink,
    state: std::sync::Mutex<PublishedInventories>,
    subscription: tokio::sync::Mutex<()>,
}

impl TerminalPublisher {
    /// Create an empty binding inventory before either native reader is attached.
    pub(super) fn new(
        owner: forge_provider_api::ThreadId,
        sink: forge_provider_api::ProviderEventSink,
    ) -> Arc<Self> {
        Arc::new(Self {
            owner,
            sink,
            state: std::sync::Mutex::new(PublishedInventories::default()),
            subscription: tokio::sync::Mutex::new(()),
        })
    }

    /// Replace one reader's authority while retaining the other reader's inventory.
    pub(super) fn source(self: &Arc<Self>, source: TerminalSource) -> TerminalSourceHandle {
        let generation = uuid::Uuid::new_v4();
        let mut state = self
            .state
            .lock()
            .expect("terminal subscription state is not poisoned");
        let slot = match source {
            TerminalSource::Main => &mut state.main,
            TerminalSource::Helper => &mut state.helper,
        };
        // The main reader attaches with the native session, so its inventory starts unreported.
        let snapshot = match source {
            TerminalSource::Main => forge_provider_api::terminal::TerminalInventory::opening(),
            TerminalSource::Helper => {
                forge_provider_api::terminal::TerminalInventory::complete(Vec::new())
            }
        };
        let lease = match slot {
            Some(previous) => {
                previous.lease.send_replace(generation);
                previous.generation = generation;
                previous.lease.subscribe()
            }
            None => {
                let (lease, receiver) = tokio::sync::watch::channel(generation);
                *slot = Some(PublishedInventory {
                    generation,
                    lease,
                    snapshot,
                });
                receiver
            }
        };
        TerminalSourceHandle {
            publisher: self.clone(),
            source,
            generation,
            lease,
        }
    }

    /// Notify the owning binding when one of its terminal readers loses authority.
    pub(super) fn fail(&self, fault: forge_provider_api::ExecutionError) {
        self.sink
            .fail(forge_provider_api::events::EventSendError::Execution(fault));
    }

    /// Get the same combined inventory published to the binding event stream.
    pub(super) fn snapshot(&self) -> forge_provider_api::terminal::TerminalInventory {
        self.state
            .lock()
            .expect("terminal subscription state is not poisoned")
            .snapshot()
    }
}

/// Retain only one source generation's authority to replace its inventory component.
#[derive(Clone)]
pub(super) struct TerminalSourceHandle {
    publisher: Arc<TerminalPublisher>,
    source: TerminalSource,
    generation: uuid::Uuid,
    lease: tokio::sync::watch::Receiver<uuid::Uuid>,
}

impl TerminalSourceHandle {
    /// Publish the union atomically; retiring a source also interrupts an unadmitted send.
    pub(super) async fn publish(
        &self,
        snapshot: forge_provider_api::terminal::TerminalInventory,
    ) -> Result<(), forge_provider_api::ProviderError> {
        let mut lease = self.lease.clone();
        if *lease.borrow_and_update() != self.generation {
            return Ok(());
        }
        let _send = tokio::select! {
            biased;
            _ = lease.changed() => return Ok(()),
            subscription = self.publisher.subscription.lock() => subscription,
        };
        let merged = {
            let mut state = self
                .publisher
                .state
                .lock()
                .expect("terminal subscription state is not poisoned");
            let slot = match self.source {
                TerminalSource::Main => &mut state.main,
                TerminalSource::Helper => &mut state.helper,
            };
            let Some(current) = slot
                .as_mut()
                .filter(|current| current.generation == self.generation)
            else {
                return Ok(());
            };
            current.snapshot = snapshot;
            state.snapshot()
        };
        let writer = self.publisher.sink.activity_writer();
        tokio::select! {
            biased;
            _ = lease.changed() => Ok(()),
            result = writer.send_wait(forge_provider_api::AdapterActivity::Thread {
                thread_id: self.publisher.owner.clone(), event: forge_provider_api::ThreadEvent::TerminalsUpdated(Ok(merged)),
            }) => result.map_err(Into::into),
        }
    }
}

#[derive(Default)]
struct PublishedInventories {
    main: Option<PublishedInventory>,
    helper: Option<PublishedInventory>,
}

impl PublishedInventories {
    /// Combine both source components in stable main-then-helper order.
    fn snapshot(&self) -> forge_provider_api::terminal::TerminalInventory {
        let mut snapshot = forge_provider_api::terminal::TerminalInventory::complete(Vec::new());
        for inventory in self.main.iter().chain(self.helper.iter()) {
            snapshot.complete &= inventory.snapshot.complete;
            snapshot
                .terminal
                .extend(inventory.snapshot.terminal.iter().cloned());
        }
        snapshot
    }
}

struct PublishedInventory {
    generation: uuid::Uuid,
    lease: tokio::sync::watch::Sender<uuid::Uuid>,
    snapshot: forge_provider_api::terminal::TerminalInventory,
}

/// Issue opaque terminal handles within one exact live binding.
#[derive(Default)]
pub(super) struct TerminalRegistry {
    native: std::collections::HashMap<forge_provider_api::terminal::TerminalId, String>,
}

impl TerminalRegistry {
    /// Replace native identities with issued handles and retire handles missing from this snapshot.
    pub(super) fn issue(
        &mut self,
        snapshot: &mut forge_provider_api::terminal::TerminalInventory,
    ) -> Result<(), forge_provider_api::ProviderError> {
        let present = snapshot
            .terminal
            .iter()
            .map(|terminal| terminal.id.as_str().to_owned())
            .collect::<std::collections::HashSet<_>>();
        self.native.retain(|_, native| present.contains(native));
        for terminal in &mut snapshot.terminal {
            let native = terminal.id.as_str().to_owned();
            let issued = self
                .native
                .iter()
                .find_map(|(issued, target)| (target == &native).then(|| issued.clone()));
            terminal.id = if let Some(issued) = issued {
                issued
            } else {
                let issued = forge_provider_api::terminal::TerminalId::new(
                    uuid::Uuid::new_v4().to_string(),
                )?;
                self.native.insert(issued.clone(), native);
                issued
            };
        }
        Ok(())
    }

    /// Resolve only a handle previously issued by this binding, without native-ID fallback.
    pub(super) fn resolve(
        &self,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Option<String> {
        self.native.get(terminal).cloned()
    }

    /// Retire a successfully stopped occurrence before a native task ID can be reused.
    pub(super) fn retire(&mut self, terminal: &forge_provider_api::terminal::TerminalId) {
        self.native.remove(terminal);
    }
}

type Snapshot = Result<TerminalInventory, ProviderError>;

/// Follow the terminals of a binding's native session between and during turns.
pub(super) struct Terminals {
    owner: ThreadId,
    sink: ProviderEventSink,
    publisher: Arc<TerminalPublisher>,
    pub(super) registry: tokio::sync::Mutex<TerminalRegistry>,
    latest: std::sync::Mutex<Option<Snapshot>>,
    reader: tokio::sync::Mutex<JoinSet<()>>,
}

impl Terminals {
    /// Create a dormant reader, sharing `publisher` with the binding's shell helper if it has one.
    pub(super) fn new(
        owner: ThreadId,
        sink: ProviderEventSink,
        publisher: Option<Arc<TerminalPublisher>>,
    ) -> Arc<Self> {
        let publisher =
            publisher.unwrap_or_else(|| TerminalPublisher::new(owner.clone(), sink.clone()));
        Arc::new(Self {
            owner,
            sink,
            publisher,
            registry: Default::default(),
            latest: Default::default(),
            reader: Default::default(),
        })
    }

    /// Start following a native session, beginning with its current terminals.
    pub(super) async fn attach(self: &Arc<Self>, thread: &super::thread::CopilotThread) {
        // Observe changes before the first list so no transition is lost at attachment.
        let changes = thread.events.terminal_changes();
        let session = Arc::downgrade(&thread.sdk_session);
        let source = self.publisher.source(TerminalSource::Main);
        let terminals = self.clone();
        self.reader
            .lock()
            .await
            .spawn(async move { terminals.follow(session, source, changes).await });
    }

    /// Stop the reader and retire every handle it issued.
    pub(super) async fn detach(&self) {
        self.reader.lock().await.shutdown().await;
        *self.registry.lock().await = TerminalRegistry::default();
        self.latest.lock_unpoisoned().take();
    }

    /// Get the last list the reader completed without asking Copilot again.
    pub(super) fn latest(&self) -> Snapshot {
        self.latest
            .lock_unpoisoned()
            .clone()
            .unwrap_or_else(|| Ok(TerminalInventory::opening()))
    }

    async fn follow(
        &self,
        session: Weak<copilot_sdk::session::Session>,
        source: TerminalSourceHandle,
        mut changes: watch::Receiver<()>,
    ) {
        // Refresh once at attachment; refreshing on each notification would manufacture another
        // notification and create a feedback loop.
        let mut refresh = true;
        let mut published = None;
        loop {
            let Some(native) = session.upgrade() else {
                return;
            };
            let snapshot = self.list(&native, std::mem::take(&mut refresh)).await;
            drop(native);
            let sent = match &snapshot {
                Ok(current) if published.as_ref() == Some(current) => Ok(()),
                Ok(current) => {
                    published = Some(current.clone());
                    source.publish(current.clone()).await
                }
                Err(_) => {
                    published = None;
                    self.report_failure().await
                }
            };
            if sent.is_err() {
                return;
            }
            *self.latest.lock_unpoisoned() = Some(snapshot);
            if changes.changed().await.is_err() {
                *self.latest.lock_unpoisoned() = Some(Err(native_failure(
                    ProviderOperation::TerminalList,
                    ProviderErrorKind::Transport,
                )));
                return;
            }
        }
    }

    /// List the session's terminals under the binding's own handles.
    async fn list(&self, session: &copilot_sdk::session::Session, refresh: bool) -> Snapshot {
        let failed = |error| {
            sdk_failure(
                ProviderOperation::TerminalList,
                ProviderErrorKind::Runtime,
                error,
            )
        };
        if refresh {
            crate::transport::request::typed(
                "session.tasks.refresh",
                session.rpc().tasks().refresh(),
            )
            .await
            .map_err(failed)?;
        }
        let native =
            crate::transport::request::typed("session.tasks.list", session.rpc().tasks().list())
                .await
                .map_err(failed)?;
        let mut snapshot =
            crate::task::parse_snapshot(native.tasks.iter().map(crate::transport::wire::fields))
                .map_err(|error| {
                    ProviderError::from(ProviderOperationError::terminal_inventory(
                        ProviderOperation::TerminalList,
                        error,
                    ))
                })?;
        self.registry.lock().await.issue(&mut snapshot)?;
        Ok(snapshot)
    }

    /// Tell the host that the last published list may be stale.
    async fn report_failure(&self) -> Result<(), ProviderError> {
        let failure = ProviderOperationError::new(
            ProviderOperation::TerminalList,
            ProviderErrorKind::Runtime,
        )
        .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Unchanged);
        self.sink
            .activity_writer()
            .send_wait(AdapterActivity::Thread {
                thread_id: self.owner.clone(),
                event: ThreadEvent::TerminalsUpdated(Err(failure)),
            })
            .await
            .map_err(Into::into)
    }
}
