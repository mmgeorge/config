use crate::events::stream;
use crate::failure::Context;
use forge_provider_api::ProviderError;
use std::sync::Arc;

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
            .fail(forge_provider_api::events::EventSendError::Execution(
                fault,
            ));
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

/// Route terminal inventory through the binding's normalized stream and opaque handle registry.
#[derive(Clone)]
pub(super) struct TerminalSubscription {
    pub(super) owner: forge_provider_api::ThreadId,
    pub(super) sink: forge_provider_api::ProviderEventSink,
    pub(super) registry: Arc<tokio::sync::Mutex<TerminalRegistry>>,
    pub(super) publisher: Option<Arc<TerminalPublisher>>,
}

/// Keep receiving terminal events after the prompt event subscription ends.
pub struct CopilotTerminalMonitor {
    session: std::sync::Weak<copilot_sdk::session::Session>,
    snapshot: tokio::sync::watch::Receiver<
        Option<
            std::result::Result<
                forge_provider_api::terminal::TerminalInventory,
                forge_provider_api::ProviderError,
            >,
        >,
    >,
    task: Option<tokio::task::JoinHandle<Result<(), forge_provider_api::ProviderError>>>,
    shutdown: Option<tokio::sync::oneshot::Sender<()>>,
}

impl Drop for CopilotTerminalMonitor {
    fn drop(&mut self) {
        if let Some(shutdown) = self.shutdown.take() {
            let _ = shutdown.send(());
        }
    }
}

impl CopilotTerminalMonitor {
    /// Subscribe before the first query so terminal transitions cannot be lost at attachment.
    pub fn new(
        session: &std::sync::Arc<super::thread::CopilotThread>,
        subscription: TerminalSubscription,
    ) -> Self {
        let event = stream::SessionEventStream::new(
            session,
            |event| event.event_type == "session.background_tasks_changed",
            subscription.owner.to_string(),
        );
        Self::from_stream(event, Arc::downgrade(&session.sdk_session), subscription)
    }

    /// Retain the reader inside the cooperative monitor until explicit collection joins both.
    fn from_stream(
        mut event: stream::SessionEventStream,
        session: std::sync::Weak<copilot_sdk::session::Session>,
        subscription: TerminalSubscription,
    ) -> Self {
        let monitored_session = session.clone();
        let publisher = subscription.publisher.clone().unwrap_or_else(|| {
            TerminalPublisher::new(subscription.owner.clone(), subscription.sink.clone())
        });
        let source = publisher.source(TerminalSource::Main);
        let (send, snapshot) = tokio::sync::watch::channel(None);
        let (shutdown, closing) = tokio::sync::oneshot::channel();
        let task = tokio::spawn(async move {
            let observe = async {
                let mut first = true;
                let mut previous = None;
                loop {
                    let Some(session) = session.upgrade() else {
                        return;
                    };
                    let result = async {
                        // Refresh once at attachment; refreshing on each notification would
                        // manufacture another notification and create a feedback loop.
                        if first {
                            crate::transport::request::typed(
                                "session.tasks.refresh",
                                session.rpc().tasks().refresh(),
                            )
                            .await
                            .context("refresh Copilot background terminals")?;
                        }
                        let result = crate::transport::request::typed(
                            "session.tasks.list",
                            session.rpc().tasks().list(),
                        )
                        .await
                        .context("list Copilot background terminals")?;
                        Ok(crate::task::parse_snapshot(
                            result.tasks.iter().map(crate::transport::wire::fields),
                        )
                        .map_err(|error| {
                            ProviderError::from(
                                forge_provider_api::ProviderOperationError::terminal_inventory(
                                    forge_provider_api::ProviderOperation::TerminalList,
                                    error,
                                ),
                            )
                        })?)
                    }
                    .await
                    .map_err(|error: crate::CopilotError| {
                        error.into_provider().unwrap_or_else(|_| {
                            native_failure(
                                forge_provider_api::ProviderOperation::TerminalList,
                                forge_provider_api::ProviderErrorKind::Runtime,
                            )
                        })
                    });
                    first = false;
                    let result = match result {
                        Ok(mut snapshot) => {
                            match subscription.registry.lock().await.issue(&mut snapshot) {
                                Ok(()) => Ok(snapshot),
                                Err(error) => Err(error),
                            }
                        }
                        Err(error) => Err(error),
                    };
                    if let Ok(snapshot) = &result
                        && previous.as_ref() != Some(snapshot)
                    {
                        if source.publish(snapshot.clone()).await.is_err() {
                            return;
                        }
                        previous = Some(snapshot.clone());
                    }
                    if result.is_err() {
                        previous = None;
                        let failure = forge_provider_api::ProviderOperationError::new(
                            forge_provider_api::ProviderOperation::TerminalList,
                            forge_provider_api::ProviderErrorKind::Runtime,
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::ReadingResult,
                            forge_provider_api::FailureDisposition::Unchanged,
                        );
                        if subscription
                            .sink
                            .activity_writer()
                            .send_wait(forge_provider_api::AdapterActivity::Thread {
                                thread_id: subscription.owner.clone(),
                                event: forge_provider_api::ThreadEvent::TerminalsUpdated(Err(
                                    failure,
                                )),
                            })
                            .await
                            .is_err()
                        {
                            return;
                        }
                    }
                    if send.send(Some(result)).is_err() {
                        return;
                    }
                    drop(session);
                    match event.recv().await {
                        Ok(_) => {}
                        Err(_) => {
                            let _ = send.send(Some(Err(native_failure(
                                forge_provider_api::ProviderOperation::TerminalList,
                                forge_provider_api::ProviderErrorKind::Transport,
                            ))));
                            return;
                        }
                    }
                }
            };
            tokio::select! { _ = closing => {}, _ = observe => {} }
            event.close().await.map_err(|_| {
                native_failure(
                    forge_provider_api::ProviderOperation::ThreadClose,
                    forge_provider_api::ProviderErrorKind::Runtime,
                )
            })
        });
        Self {
            session: monitored_session,
            snapshot,
            task: Some(task),
            shutdown: Some(shutdown),
        }
    }
}

impl CopilotTerminalMonitor {
    /// Check whether this monitor still observes the requested native session.
    pub fn matches_thread(&self, session: &Arc<super::thread::CopilotThread>) -> bool {
        let session = &session.sdk_session;
        self.task.as_ref().is_some_and(|task| !task.is_finished())
            && self.session.ptr_eq(&Arc::downgrade(session))
    }

    /// Get the latest completed native inventory without waiting for another refresh.
    pub fn snapshot(
        &self,
    ) -> Option<
        std::result::Result<
            forge_provider_api::terminal::TerminalInventory,
            forge_provider_api::ProviderError,
        >,
    > {
        self.snapshot.borrow().clone()
    }

    /// Cancel and join the terminal monitor before releasing the session.
    pub async fn shutdown(&mut self) -> Result<(), forge_provider_api::ProviderError> {
        if let Some(shutdown) = self.shutdown.take() {
            let _ = shutdown.send(());
        }
        let Some(task) = self.task.as_mut() else {
            return Ok(());
        };
        let result = task.await.map_err(|_| {
            native_failure(
                forge_provider_api::ProviderOperation::ThreadClose,
                forge_provider_api::ProviderErrorKind::Runtime,
            )
        });
        self.task.take();
        result?
    }
}

fn native_failure(
    operation: forge_provider_api::ProviderOperation,
    kind: forge_provider_api::ProviderErrorKind,
) -> forge_provider_api::ProviderError {
    forge_provider_api::ProviderError::from(forge_provider_api::ProviderOperationError::new(
        operation, kind,
    ))
}
