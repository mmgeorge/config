use crate::{
    OperationContext, ProviderDescriptor, ProviderError, ProviderFailureKind, ProviderOperation,
};
use std::{
    collections::HashMap,
    sync::{Arc, Mutex, OnceLock, atomic::Ordering},
    time::Duration,
};
use tokio::{sync::watch, time::Instant};

pub(super) mod instances;
mod session;
pub use session::ProviderSession;
const SHUTDOWN_GRACE: Duration = Duration::from_secs(10);
const TERMINATION_LIMIT: Duration = Duration::from_secs(20);

type ShutdownResult = watch::Receiver<Option<Result<(), ProviderError>>>;

/// Retain immutable registration metadata together with its adapter and fixture controls.
#[derive(Clone)]
pub struct RegisteredProvider {
    descriptor: ProviderDescriptor,
    adapter: Arc<dyn crate::provider::Provider>,
    test_control: Option<Arc<dyn crate::testing::ProviderTestControl>>,
}

impl RegisteredProvider {
    /// Create a registration, including explicit metadata overrides for generic fixtures.
    pub fn new(
        descriptor: ProviderDescriptor,
        adapter: Arc<dyn crate::provider::Provider>,
        test_control: Option<Arc<dyn crate::testing::ProviderTestControl>>,
    ) -> Self {
        Self {
            descriptor,
            adapter,
            test_control,
        }
    }

    /// Get immutable identity and baseline support without starting provider work.
    pub fn descriptor(&self) -> &ProviderDescriptor {
        &self.descriptor
    }

    /// Get the adapter installed for this registration.
    pub fn adapter(&self) -> &Arc<dyn crate::provider::Provider> {
        &self.adapter
    }

    /// Get optional provider-neutral deterministic controls.
    pub fn test_control(&self) -> Option<&Arc<dyn crate::testing::ProviderTestControl>> {
        self.test_control.as_ref()
    }
}

/// Retain the adapter until its caller collects every binding it established.
#[derive(Clone)]
pub struct ProviderLease {
    instance: Arc<Instance>,
    shared: bool,
}

/// Collect host-owned descendants that the native adapter cannot see.
pub trait InstanceProcesses: Send + Sync {
    /// Block new spawns and capture descendants before the adapter ends its processes.
    fn fence(&self);
    /// Verify graceful shutdown left no host-owned descendants.
    fn verify_empty(&self) -> Result<(), ProviderError>;
    /// Stop any descendants that survived native termination.
    fn stop_remaining(&self) -> Result<(), ProviderError>;
}

#[derive(Clone, Copy, PartialEq)]
enum BindingState {
    Active,
    Retired,
    Ambiguous,
}

struct ProcessScope {
    owner: Arc<dyn forge_process::process::ProcessOwner>,
    processes: Arc<dyn InstanceProcesses>,
}

/// Report confirmed transport or process loss without joining the reporting reader.
#[derive(Clone, Default)]
pub struct InstanceLossReporter(std::sync::Weak<Instance>);

impl InstanceLossReporter {
    /// Fence only the generation that installed this reporter. Disposal owns the join.
    pub fn report(&self) {
        let Some(instance) = self.0.upgrade() else {
            return;
        };
        let Some(Ok(registered)) = instance.started.get() else {
            return;
        };
        let id =
            crate::OperationId::new(uuid::Uuid::new_v4().to_string()).expect("UUID is nonempty");
        let context = OperationContext::unbounded(id, crate::OperationCancellation::channel().1);
        Instance::begin_shutdown(&instance, registered, context, false);
    }
}

struct Instance {
    scope: Option<ProcessScope>,
    replacement: OnceLock<Result<std::sync::Weak<Instance>, ProviderError>>,
    bindings: Mutex<HashMap<crate::BindingId, BindingState>>,
    shutdown: Mutex<Option<ShutdownResult>>,
    processes: Mutex<Vec<std::sync::Weak<dyn InstanceProcesses>>>,
    started: OnceLock<Result<RegisteredProvider, ProviderError>>,
    collected: std::sync::atomic::AtomicBool,
    invalidated: tokio::sync::watch::Sender<bool>,
}

impl Default for Instance {
    fn default() -> Self {
        Self {
            scope: None,
            replacement: OnceLock::new(),
            bindings: Mutex::default(),
            shutdown: Mutex::default(),
            processes: Mutex::default(),
            started: OnceLock::new(),
            collected: false.into(),
            invalidated: tokio::sync::watch::Sender::new(false),
        }
    }
}

impl ProviderLease {
    /// Wrap an already constructed adapter owned exclusively by one bridge.
    pub fn dedicated(registered: RegisteredProvider) -> Self {
        let instance = Arc::new(Instance {
            started: OnceLock::from(Ok(registered)),
            ..Instance::default()
        });
        Self {
            instance,
            shared: false,
        }
    }

    /// Include this host process scope in recovery of the exact leased generation.
    pub fn register_processes(&self, scope: Arc<dyn InstanceProcesses>) {
        let mut processes = self.instance.processes.lock().unwrap();
        if self.invalidated() {
            scope.fence();
            return;
        }
        processes.retain(|scope| scope.strong_count() != 0);
        processes.push(Arc::downgrade(&scope));
    }

    /// Observe invalidation even if recovery began before this listener attached.
    pub fn invalidation(&self) -> tokio::sync::watch::Receiver<bool> {
        self.instance.invalidated.subscribe()
    }

    /// Check whether the instance has lost authority to accept work.
    pub fn invalidated(&self) -> bool {
        *self.instance.invalidated.borrow()
    }

    /// Check whether shutdown confirmed collection of the adapter and its descendants.
    pub fn collected(&self) -> bool {
        self.instance.collected.load(Ordering::Acquire)
    }

    /// Wait for disposal of the invalidated generation before opening its replacement.
    pub async fn confirm_recovery(&self) -> Result<(), ProviderError> {
        let result = self.instance.shutdown.lock().unwrap().clone();
        await_shutdown(result.ok_or(ProviderError::MutationUnconfirmed)?).await
    }

    /// Get metadata and fixture controls for the acquired generation.
    pub fn registered(&self) -> &RegisteredProvider {
        self.instance
            .started
            .get()
            .and_then(|start| start.as_ref().ok())
            .expect("only a started instance can issue leases")
    }

    /// Get the adapter while keeping its instance registered with the owning host.
    pub fn adapter(&self) -> &Arc<dyn crate::provider::Provider> {
        self.registered().adapter()
    }

    /// Allow a native fork to move between owners only within one runtime.
    pub fn supports_fork_handoff(&self) -> bool {
        self.shared
    }

    /// Reserve each native identifier once, even across independent clients of this instance.
    pub fn claim(&self, binding: &crate::BindingId) -> bool {
        let mut bindings = self.instance.bindings.lock().unwrap();
        match bindings.entry(binding.clone()) {
            std::collections::hash_map::Entry::Vacant(entry) => {
                entry.insert(BindingState::Active);
                true
            }
            std::collections::hash_map::Entry::Occupied(mut entry) => {
                entry.insert(BindingState::Ambiguous);
                false
            }
        }
    }

    /// Check admission at dispatch, including reads that may target a workspace or a session.
    pub fn admit(
        &self,
        operation: ProviderOperation,
        binding: Option<&crate::BindingId>,
    ) -> Result<&dyn crate::provider::Provider, ProviderError> {
        if self.invalidated()
            || binding.is_some_and(|id| {
                self.instance.bindings.lock().unwrap().get(id) != Some(&BindingState::Active)
            })
        {
            return Err(ProviderError::failure(
                operation,
                ProviderFailureKind::BindingClosed,
            ));
        }
        Ok(self.adapter().as_ref())
    }

    /// Pin dispatch to this generation. The handle rechecks admission on first poll.
    pub fn session(&self, binding: &crate::BindingId) -> ProviderSession {
        ProviderSession {
            lease: self.clone(),
            binding: binding.clone(),
        }
    }

    /// Release the runtime and report whether the adapter was collected.
    pub async fn release(&self, context: OperationContext) -> Result<bool, ProviderError> {
        if !self.shared {
            self.shutdown_instance(context).await?;
        } else if self.invalidated() {
            self.confirm_recovery().await?;
        } else {
            return Ok(false);
        }
        Ok(true)
    }

    /// Whether this exact instance still admits new work.
    pub fn healthy(&self) -> bool {
        !self.collected() && !self.invalidated() && self.registered().adapter().instance_healthy()
    }

    /// Dispose of this exact generation, including every binding that shares it.
    /// Call after draining admission or when an isolated session cannot be closed.
    pub async fn shutdown_instance(&self, context: OperationContext) -> Result<(), ProviderError> {
        Instance::shutdown(&self.instance, self.registered(), context).await
    }
}

async fn await_shutdown(mut result: ShutdownResult) -> Result<(), ProviderError> {
    match result.wait_for(Option::is_some).await {
        Ok(outcome) => outcome.clone().expect("completed shutdown"),
        Err(_) => Err(ProviderError::MutationUnconfirmed),
    }
}

fn shutdown_timeout() -> ProviderError {
    ProviderError::failure(ProviderOperation::Shutdown, ProviderFailureKind::Timeout)
}

impl Instance {
    /// Keep one worker alive across concurrent callers and dropped waiters. Only a
    /// completed failure permits another attempt against this fenced generation.
    async fn shutdown(
        instance: &Arc<Instance>,
        registered: &RegisteredProvider,
        context: OperationContext,
    ) -> Result<(), ProviderError> {
        await_shutdown(Self::begin_shutdown(instance, registered, context, true)).await
    }

    fn begin_shutdown(
        instance: &Arc<Instance>,
        registered: &RegisteredProvider,
        context: OperationContext,
        retry_failed: bool,
    ) -> ShutdownResult {
        {
            let mut current = instance.shutdown.lock().unwrap();
            // The worker owns the only sender until it publishes its result.
            if let Some(result) = current.as_ref()
                && (!retry_failed
                    || result.has_changed().is_ok()
                    || instance.collected.load(Ordering::Acquire))
            {
                result.clone()
            } else {
                instance.invalidated.send_replace(true);
                let (sender, result) = watch::channel(None);
                *current = Some(result.clone());
                let instance = instance.clone();
                let adapter = registered.adapter().clone();
                tokio::spawn(async move {
                    let outcome = Self::dispose(&instance, adapter.as_ref(), context).await;
                    if outcome.is_ok() {
                        instance.collected.store(true, Ordering::Release);
                    }
                    sender.send_replace(Some(outcome));
                });
                result
            }
        }
    }

    async fn dispose(
        instance: &Instance,
        adapter: &dyn crate::provider::Provider,
        context: OperationContext,
    ) -> Result<(), ProviderError> {
        let scopes = instance
            .processes
            .lock()
            .unwrap()
            .iter()
            .filter_map(std::sync::Weak::upgrade)
            .chain(instance.scope.iter().map(|scope| scope.processes.clone()))
            .collect::<Vec<_>>();
        for scope in &scopes {
            scope.fence();
        }

        let context = context.bounded_by(Instant::now() + SHUTDOWN_GRACE);
        let result = tokio::time::timeout_at(
            context.deadline().expect("bounded shutdown"),
            adapter.shutdown(context),
        )
        .await
        .unwrap_or_else(|_| Err(shutdown_timeout()));
        match result.and_then(|()| scopes.iter().try_for_each(|scope| scope.verify_empty())) {
            Ok(()) => Ok(()),
            Err(primary) => Self::finish_failed_shutdown(adapter, scopes, primary).await,
        }
    }

    async fn finish_failed_shutdown(
        adapter: &dyn crate::provider::Provider,
        scopes: Vec<Arc<dyn InstanceProcesses>>,
        primary: ProviderError,
    ) -> Result<(), ProviderError> {
        // An expired shutdown context cannot authorize a fresh termination attempt.
        let id = crate::OperationId::new(uuid::Uuid::new_v4().to_string())?;
        let deadline = Instant::now() + TERMINATION_LIMIT;
        let context = OperationContext::unbounded(id, crate::OperationCancellation::channel().1)
            .bounded_by(deadline);
        let (native, mut failures) = tokio::join!(
            biased;
            tokio::time::timeout_at(deadline, adapter.terminate(context)),
            async { scopes.iter().filter_map(|scope| scope.stop_remaining().err()).collect::<Vec<_>>() },
        );
        if let Err(error) = native.unwrap_or_else(|_| Err(shutdown_timeout())) {
            failures.insert(0, error);
        }
        if failures.is_empty() {
            tracing::warn!(target: "forge::record", event_name = "provider.shutdown.forced",
                error = %primary, "Forced termination collected the provider after graceful shutdown failed");
            return Ok(());
        }
        Err(ProviderError::Combined {
            primary: Box::new(primary),
            secondary: failures,
        })
    }
}
