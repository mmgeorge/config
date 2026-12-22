//! Resolve immutable adapter definitions supplied by the host.
use crate::{
    OperationContext, ProviderDescriptor, ProviderError, ProviderFailureKind, ProviderId,
    ProviderLaunch, ProviderOperation,
    discovery::NativeSources,
    registration::{ProviderAllocation, ProviderDefinition, ProviderFeature, ProviderRegistration, ProviderResources},
};
use std::{
    collections::{HashMap, HashSet},
    path::{Path, PathBuf},
    sync::{Arc, Mutex, OnceLock, atomic::Ordering},
    time::Duration,
};
use thiserror::Error;
use tokio::{sync::watch, time::Instant};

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

/// Reports identity lookup failures without asking callers to inspect provider names.
#[derive(Debug, Error)]
pub enum ProviderResolutionError {
    /// The registry does not contain the supplied identity or alias.
    #[error("unknown provider identity: {0}")]
    Unknown(String),
}

/// Keep an ordered set of adapter declarations with a known default and unambiguous aliases.
#[derive(Clone, Copy)]
pub struct ProviderCatalog {
    entries: &'static [ProviderDefinition],
}

/// Identify the owner requesting an adapter before the first binding opens.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ProviderPurpose {
    /// A session's primary adapter.
    Session,
    /// A generation request with its own temporary history binding.
    Generation,
    /// An adapter opened solely for settings discovery.
    Discovery,
}

type Constructor = dyn Fn(
        crate::ProviderLaunch,
        PathBuf,
        ProviderPurpose,
    ) -> Result<crate::registration::ProviderInstance, crate::ProviderError>
    + Send
    + Sync;

/// Pair immutable provider metadata with the host's adapter construction policy.
#[derive(Clone)]
pub struct ProviderSource {
    catalog: ProviderCatalog,
    constructor: Option<Arc<Constructor>>,
}

/// Own lazily acquired adapter generations for a single host.
///
/// A catalog may be shared globally. A registry belongs to the host that drains its
/// bindings before calling shutdown. Clone it to give consumers that same owner.
#[derive(Clone)]
pub struct ProviderInstanceRegistry {
    source: ProviderSource,
    scope: Option<Arc<dyn Fn() -> ProcessScope + Send + Sync>>,
    state: Arc<Mutex<Instances>>,
    shutdown: Arc<tokio::sync::Mutex<()>>,
}

/// Retain the adapter until its caller collects every binding it established.
#[derive(Clone)]
pub struct ProviderLease {
    instance: Arc<Instance>,
    shared: bool,
}

#[derive(Default)]
struct Instances {
    closed: bool,
    resources: HashMap<LaunchKey, ProviderResources>,
    shared: HashMap<LaunchKey, Arc<Instance>>,
    dedicated: Vec<Arc<Instance>>,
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

/// Opaque key for retaining the execution driver associated with a launch.
#[derive(Clone, Eq, Hash, PartialEq)]
pub struct SessionRuntimeKey(Option<String>);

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
        ProviderInstanceRegistry::begin_shutdown(&instance, registered, context, false);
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

// Keep launch arguments out of logs. Roots distinguish process-wide workspace configuration.
#[derive(Clone, Eq, Hash, PartialEq)]
struct LaunchKey {
    provider: ProviderId,
    command: Vec<String>,
    runtime_root: PathBuf,
    workspace: PathBuf,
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
        self.instance.started.get().and_then(|start| start.as_ref().ok())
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
        if self.invalidated() || binding.is_some_and(|id| {
            self.instance.bindings.lock().unwrap().get(id) != Some(&BindingState::Active)
        }) {
            return Err(ProviderError::failure(operation, ProviderFailureKind::BindingClosed));
        }
        Ok(self.adapter().as_ref())
    }

    /// Pin dispatch to this generation. The handle rechecks admission on first poll.
    pub fn session(&self, binding: &crate::BindingId) -> ProviderSession {
        ProviderSession { lease: self.clone(), binding: binding.clone() }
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
        !self.collected() && !self.invalidated()
            && self.registered().adapter().instance_healthy()
    }

    /// Dispose of this exact generation, including every binding that shares it.
    /// Call after draining admission or when an isolated session cannot be closed.
    pub async fn shutdown_instance(&self, context: OperationContext) -> Result<(), ProviderError> {
        ProviderInstanceRegistry::shutdown_instance(&self.instance, self.registered(), context).await
    }
}

mod session;
pub use session::ProviderSession;

impl ProviderInstanceRegistry {
    /// Create a host registry without starting any adapters.
    pub fn new(source: ProviderSource) -> Self {
        Self {
            source,
            scope: None,
            state: Arc::new(Mutex::new(Instances::default())),
            shutdown: Arc::new(tokio::sync::Mutex::new(())),
        }
    }

    /// Supply containment for a newly allocated shared instance only.
    pub fn with_process_scope<T>(&self, create: impl Fn() -> T + Send + Sync + 'static) -> Self
    where
        T: InstanceProcesses + forge_process::process::ProcessOwner + 'static,
    {
        Self {
            scope: Some(Arc::new(move || {
                let scope = Arc::new(create());
                ProcessScope {
                    owner: scope.clone(),
                    processes: scope,
                }
            })),
            ..self.clone()
        }
    }

    /// Read adapter declarations without acquiring native state.
    pub fn catalog(&self) -> ProviderCatalog {
        self.source.catalog()
    }

    /// Get the driver cache key without exposing allocation policy to sessions.
    pub fn runtime_key(&self, provider: &ProviderId, session: &str) -> SessionRuntimeKey {
        SessionRuntimeKey((!self.shares_runtime(provider)).then(|| session.to_owned()))
    }

    /// Check whether a compatible runtime can serve more sessions after one closes.
    pub fn shares_runtime(&self, provider: &ProviderId) -> bool {
        self.catalog().lookup(provider.as_str())
            .is_some_and(|definition| definition.allocation == ProviderAllocation::Shared)
    }

    /// Join the one automatic replacement attempt for a collected generation.
    /// Keep failures for late siblings. Explicit new sessions can still acquire independently.
    pub fn replacement(
        &self,
        previous: &ProviderLease,
        launch: ProviderLaunch,
        runtime_root: PathBuf,
        workspace: &Path,
    ) -> Result<ProviderLease, ProviderError> {
        if !previous.collected() {
            return Err(ProviderError::MutationUnconfirmed);
        }
        let next = previous.instance.replacement.get_or_init(|| {
            self.acquire(launch, runtime_root, workspace, ProviderPurpose::Session)
                .map(|lease| Arc::downgrade(&lease.instance))
        });
        let instance = next.as_ref().map_err(Clone::clone)?.upgrade().ok_or_else(registry_closed)?;
        if self.state.lock().unwrap().closed || *instance.invalidated.borrow() {
            return Err(registry_closed());
        }
        Ok(ProviderLease { instance, shared: previous.shared })
    }

    /// Lease a compatible shared owner or create a dedicated owner.
    ///
    /// The caller supplies resolved launch arguments and canonical host roots. An adapter
    /// with unverified isolation uses dedicated allocation. A constructor failure evicts
    /// that exact generation so a later acquisition can retry.
    pub fn acquire(
        &self,
        launch: ProviderLaunch,
        runtime_root: PathBuf,
        workspace: &Path,
        purpose: ProviderPurpose,
    ) -> Result<ProviderLease, ProviderError> {
        let definition = self
            .source
            .catalog
            .lookup(launch.kind.as_str())
            .ok_or_else(|| {
                ProviderError::failure(
                    ProviderOperation::ThreadOpen,
                    ProviderFailureKind::Initialization,
                )
            })?;
        let launch_key = LaunchKey {
            provider: launch.kind.clone(),
            command: launch.command.clone(),
            runtime_root: runtime_root.clone(),
            workspace: workspace.to_owned(),
        };
        let key = (definition.allocation == ProviderAllocation::Shared).then_some(&launch_key);
        let (instance, resources) = {
            let mut state = self.state.lock().unwrap();
            if state.closed {
                return Err(registry_closed());
            }
            let instance = if let Some(key) = key {
                if let Some(instance) = state.shared.get(key) {
                    let active = !*instance.invalidated.borrow();
                    if active
                        && let Some(Ok(registered)) = instance.started.get()
                        && !registered.adapter().instance_healthy()
                    {
                        InstanceLossReporter(Arc::downgrade(instance)).report();
                    }
                    if *instance.invalidated.borrow() && !instance.collected.load(Ordering::Acquire) {
                        return Err(ProviderError::MutationUnconfirmed);
                    }
                }
                if state.shared.get(key).is_some_and(|instance| *instance.invalidated.borrow())
                {
                    state.shared.remove(key);
                    state.resources.remove(key);
                }
                state.shared.entry(key.clone()).or_insert_with(|| Arc::new(Instance {
                    scope: self.scope.as_ref().map(|create| create()),
                    ..Instance::default()
                })).clone()
            } else {
                let instance = Arc::new(Instance::default());
                state.dedicated.retain(|retained| {
                    !retained
                        .collected
                        .load(std::sync::atomic::Ordering::Acquire)
                });
                state.dedicated.push(instance.clone());
                instance
            };
            let resources = state.resources.entry(launch_key.clone()).or_default().clone();
            (instance, resources)
        };

        // Local construction may fail or block. Waiters on other keys remain independent.
        let start = instance
            .started
            .get_or_init(|| {
                let mut resources = resources;
                resources.workspace = Some(launch_key.workspace.clone());
                resources.process_owner = instance.scope.as_ref().map(|scope| scope.owner.clone());
                resources.loss = InstanceLossReporter(Arc::downgrade(&instance));
                self.source.create(launch, runtime_root, purpose, resources)
            });
        start
            .as_ref()
            .map_err(|error| {
                if let Some(key) = key {
                    let mut state = self.state.lock().unwrap();
                    if state
                        .shared
                        .get(key)
                        .is_some_and(|retained| Arc::ptr_eq(retained, &instance))
                    {
                        state.shared.remove(key);
                    }
                } else {
                    instance
                        .collected
                        .store(true, std::sync::atomic::Ordering::Release);
                }
                error.clone()
            })?;
        if self.state.lock().unwrap().closed || *instance.invalidated.borrow() {
            return Err(registry_closed());
        }
        Ok(ProviderLease {
            instance,
            shared: key.is_some(),
        })
    }

    /// Keep one worker alive across concurrent callers and dropped waiters. Only a
    /// completed failure permits another attempt against this fenced generation.
    async fn shutdown_instance(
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
                && (!retry_failed || result.has_changed().is_ok() || instance.collected.load(Ordering::Acquire))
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
        let scopes = instance.processes.lock().unwrap().iter()
            .filter_map(std::sync::Weak::upgrade)
            .chain(instance.scope.iter().map(|scope| scope.processes.clone()))
            .collect::<Vec<_>>();
        for scope in &scopes {
            scope.fence();
        }

        let context = context.bounded_by(Instant::now() + SHUTDOWN_GRACE);
        let result = tokio::time::timeout_at(
            context.deadline().expect("bounded shutdown"), adapter.shutdown(context),
        ).await.unwrap_or_else(|_| Err(shutdown_timeout()));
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
        Err(ProviderError::Combined { primary: Box::new(primary), secondary: failures })
    }

    /// Reject acquisitions and collect open instance generations after the host drains bindings.
    ///
    /// Keep a successful generation collected across later calls. A caller that drops an
    /// observation future can reuse its context to observe the retained native shutdown.
    pub async fn shutdown(&self, context: OperationContext) -> Result<(), ProviderError> {
        let _shutdown = self.shutdown.lock().await;
        let instances = {
            let mut state = self.state.lock().unwrap();
            state.closed = true;
            state.resources.clear();
            state
                .shared
                .values()
                .cloned()
                .chain(state.dedicated.iter().cloned())
                .collect::<Vec<_>>()
        };
        let mut failures = Vec::new();
        for instance in instances {
            // An unstarted reservation loses to shutdown.
            let Ok(registered) = instance.started.get_or_init(|| Err(registry_closed())) else {
                instance
                    .collected
                    .store(true, std::sync::atomic::Ordering::Release);
                continue;
            };
            if let Err(error) = Self::shutdown_instance(&instance, registered, context.clone()).await {
                failures.push(error);
            }
        }
        {
            let mut state = self.state.lock().unwrap();
            state.shared.retain(|_, instance| {
                !instance
                    .collected
                    .load(std::sync::atomic::Ordering::Acquire)
            });
            state.dedicated.retain(|instance| {
                !instance
                    .collected
                    .load(std::sync::atomic::Ordering::Acquire)
            });
        }
        collect_failures(failures)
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

fn collect_failures(failures: Vec<ProviderError>) -> Result<(), ProviderError> {
    let mut failures = failures.into_iter();
    let Some(primary) = failures.next() else {
        return Ok(());
    };
    if failures.len() == 0 {
        return Err(primary);
    }
    Err(ProviderError::Combined {
        primary: Box::new(primary),
        secondary: failures.collect(),
    })
}

impl From<ProviderSource> for ProviderInstanceRegistry {
    fn from(source: ProviderSource) -> Self {
        Self::new(source)
    }
}

impl From<ProviderCatalog> for ProviderInstanceRegistry {
    fn from(catalog: ProviderCatalog) -> Self {
        Self::new(catalog.into())
    }
}

fn registry_closed() -> ProviderError {
    ProviderError::failure(
        ProviderOperation::ThreadOpen,
        ProviderFailureKind::BindingClosed,
    )
}

impl From<ProviderCatalog> for ProviderSource {
    fn from(catalog: ProviderCatalog) -> Self {
        Self {
            catalog,
            constructor: None,
        }
    }
}

impl ProviderSource {
    /// Construct adapters with resources owned by the embedding host.
    pub fn new(
        catalog: ProviderCatalog,
        constructor: impl Fn(
            crate::ProviderLaunch,
            PathBuf,
            ProviderPurpose,
        )
            -> Result<crate::registration::ProviderInstance, crate::ProviderError>
        + Send
        + Sync
        + 'static,
    ) -> Self {
        Self {
            catalog,
            constructor: Some(Arc::new(constructor)),
        }
    }

    /// Read the same declarations used to validate launches.
    pub fn catalog(&self) -> ProviderCatalog {
        self.catalog
    }

    /// Resolve the registered identity before constructing a new instance.
    fn create(
        &self,
        launch: crate::ProviderLaunch,
        runtime_root: PathBuf,
        purpose: ProviderPurpose,
        resources: ProviderResources,
    ) -> Result<RegisteredProvider, crate::ProviderError> {
        self.catalog
            .create_provider(launch, runtime_root, purpose, resources, self.constructor.as_deref())
    }
}

/// Explain why the host cannot assemble its provider declarations.
#[derive(Debug, Error, PartialEq, Eq)]
pub enum CatalogError {
    /// Require an initial provider for new sessions.
    #[error("empty provider catalog")]
    Empty,
    /// Reject ambiguous names before resolving any selection.
    #[error("duplicate provider identity or alias: {0}")]
    Duplicate(&'static str),
}

impl ProviderCatalog {
    /// Validate all names once, without constructing any adapter.
    pub fn new(entries: &'static [ProviderDefinition]) -> Result<Self, CatalogError> {
        if entries.is_empty() {
            return Err(CatalogError::Empty);
        }
        let mut seen = HashSet::new();
        for entry in entries {
            for name in std::iter::once(entry.id).chain(entry.aliases.iter().copied()) {
                if !seen.insert(name) {
                    return Err(CatalogError::Duplicate(name));
                }
            }
        }
        Ok(Self { entries })
    }

    fn create_provider(
        self,
        launch: crate::ProviderLaunch,
        runtime_root: PathBuf,
        purpose: ProviderPurpose,
        resources: ProviderResources,
        constructor: Option<&Constructor>,
    ) -> Result<RegisteredProvider, crate::ProviderError> {
        let entry = self.lookup(launch.kind.as_str()).ok_or_else(|| {
            crate::ProviderError::failure(
                crate::ProviderOperation::ThreadOpen,
                crate::ProviderFailureKind::Initialization,
            )
        })?;
        let instance = match constructor {
            Some(create) => create(launch, runtime_root, purpose)?,
            None => (entry.create)(launch, runtime_root, resources)?,
        };
        Ok(RegisteredProvider::new(
            entry.registration().descriptor(),
            instance.adapter,
            instance.test_control,
        ))
    }

    /// Look up an already resolved identity. Only selection accepts aliases.
    fn lookup(self, id: &str) -> Option<&'static ProviderDefinition> {
        self.entries.iter().find(|entry| entry.id == id)
    }

    /// Get native sources for a canonical provider ID without constructing a session.
    pub fn native_sources(
        self,
        provider: &str,
        workspace: &Path,
        config: Option<&Path>,
    ) -> NativeSources {
        self.lookup(provider)
            .map(|entry| (entry.native_sources)(workspace, config))
            .unwrap_or_default()
    }

    /// Get the features supported by the registered adapter.
    pub fn features(self, provider: &str) -> &'static [ProviderFeature] {
        self.lookup(provider).map_or(&[], |entry| entry.features)
    }

    /// Resolve a canonical ID or registered legacy alias to its canonical identity.
    pub fn select(self, value: &str) -> Result<ProviderId, ProviderResolutionError> {
        self.entries
            .iter()
            .find(|entry| entry.id == value || entry.aliases.contains(&value))
            .map(ProviderDefinition::identity)
            .ok_or_else(|| ProviderResolutionError::Unknown(value.to_owned()))
    }

    /// Resolve an opaque identity to its registry registration.
    pub fn resolve(self, id: &ProviderId) -> Result<ProviderRegistration, ProviderResolutionError> {
        self.lookup(id.as_str())
            .map(ProviderDefinition::registration)
            .ok_or_else(|| ProviderResolutionError::Unknown(id.to_string()))
    }

    /// List registry-owned identities in presentation order.
    pub fn descriptors(self) -> Vec<ProviderRegistration> {
        self.entries
            .iter()
            .map(ProviderDefinition::registration)
            .collect()
    }

    /// Get the configured initial provider identity.
    pub fn default_id(self) -> ProviderId {
        self.entries[0].identity()
    }

    /// Get the provider Background generation uses when settings name none: the registry default
    /// when it supports Background sessions, otherwise the first selectable provider that does.
    pub fn background_default_id(self) -> Option<ProviderId> {
        let supports =
            |entry: &&ProviderDefinition| (entry.capability)().integration.background_generation;
        self.entries
            .first()
            .filter(supports)
            .or_else(|| {
                self.entries
                    .iter()
                    .filter(|entry| entry.selectable)
                    .find(supports)
            })
            .map(ProviderDefinition::identity)
    }

    /// Get the first provider identity excluded from interactive selection, when one exists.
    pub fn nonselectable_id(self) -> Option<ProviderId> {
        self.entries
            .iter()
            .find(|entry| !entry.selectable)
            .map(ProviderDefinition::identity)
    }

    /// Get another selectable identity for neutral identity-separation fixtures.
    pub fn alternate_id(self, id: &ProviderId) -> Option<ProviderId> {
        self.entries
            .iter()
            .find(|entry| entry.selectable && entry.id != id.as_str())
            .map(ProviderDefinition::identity)
    }

    /// Resolve an opaque identity to its complete provider descriptor.
    pub fn descriptor(
        self,
        id: &ProviderId,
    ) -> Result<ProviderDescriptor, ProviderResolutionError> {
        Ok(self.resolve(id)?.descriptor())
    }

    /// Describe the provider constraint that prevents a particular MCP server launch.
    pub fn mcp_launch_incompatibility(
        self,
        provider: &str,
        launch: &crate::session::McpLaunch,
    ) -> Option<&'static str> {
        (self.lookup(provider)?.mcp_launch_incompatibility)(launch)
    }
}
