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
    sync::{Arc, Mutex, OnceLock},
};
use thiserror::Error;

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
    state: Arc<Mutex<Instances>>,
    shutdown: Arc<tokio::sync::Mutex<()>>,
}

/// Retain the adapter until its caller collects every binding it established.
#[derive(Clone)]
pub struct ProviderLease {
    registered: RegisteredProvider,
    instance: Arc<Instance>,
    shared: bool,
}

#[derive(Default)]
struct Instances {
    closed: bool,
    resources: HashMap<LaunchKey, ProviderResources>,
    shared: HashMap<LaunchKey, Arc<Instance>>,
    dedicated: Vec<Arc<Instance>>,
    retired: Vec<Arc<Instance>>,
}

/// Collect host-owned descendants that the native adapter cannot see.
pub trait InstanceProcesses: Send + Sync {
    /// Block new spawns and capture descendants before the adapter ends its processes.
    fn fence(&self);
    /// Stop any descendants that survived native termination.
    fn stop_remaining(&self) -> Result<(), ProviderError>;
}

struct Instance {
    lifecycle: tokio::sync::Mutex<()>,
    processes: Mutex<Vec<std::sync::Weak<dyn InstanceProcesses>>>,
    started: OnceLock<Result<RegisteredProvider, ProviderError>>,
    collected: std::sync::atomic::AtomicBool,
    invalidated: tokio::sync::watch::Sender<bool>,
    terminated: tokio::sync::OnceCell<()>,
}

impl Default for Instance {
    fn default() -> Self {
        Self {
            lifecycle: tokio::sync::Mutex::new(()),
            processes: Mutex::default(),
            started: OnceLock::new(),
            collected: false.into(),
            invalidated: tokio::sync::watch::Sender::new(false),
            terminated: tokio::sync::OnceCell::new(),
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
            started: OnceLock::from(Ok(registered.clone())),
            ..Instance::default()
        });
        Self {
            registered,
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

    /// Check whether all native writers have been stopped.
    pub fn terminated(&self) -> bool {
        self.instance.terminated.initialized()
    }

    /// Wait for any in-flight recovery before allowing a replacement to take over.
    pub async fn confirm_recovery(&self) -> Result<(), ProviderError> {
        let _guard = self.instance.lifecycle.lock().await;
        if self.terminated()
            || self
                .instance
                .collected
                .load(std::sync::atomic::Ordering::Acquire)
        {
            return Ok(());
        }
        Err(ProviderError::MutationUnconfirmed)
    }

    /// Get metadata and fixture controls for the acquired generation.
    pub fn registered(&self) -> &RegisteredProvider {
        &self.registered
    }

    /// Get the adapter while keeping its instance registered with the owning host.
    pub fn adapter(&self) -> &Arc<dyn crate::provider::Provider> {
        self.registered.adapter()
    }

    /// Whether the host registry owns final shutdown of this adapter.
    pub fn shared(&self) -> bool {
        self.shared
    }

    /// Whether this exact instance still admits new work.
    pub fn healthy(&self) -> bool {
        !self
            .instance
            .collected
            .load(std::sync::atomic::Ordering::Acquire)
            && !self.invalidated()
            && self.registered.adapter().instance_healthy()
    }

    /// Collect an exclusive instance after its host has drained admission.
    pub async fn shutdown_dedicated(&self, context: OperationContext) -> Result<(), ProviderError> {
        assert!(!self.shared);
        ProviderInstanceRegistry::shutdown_instance(&self.instance, &self.registered, context).await
    }
}

impl ProviderInstanceRegistry {
    /// Create a host registry without starting any adapters.
    pub fn new(source: ProviderSource) -> Self {
        Self {
            source,
            state: Arc::new(Mutex::new(Instances::default())),
            shutdown: Arc::new(tokio::sync::Mutex::new(())),
        }
    }

    /// Read adapter declarations without acquiring native state.
    pub fn catalog(&self) -> ProviderCatalog {
        self.source.catalog()
    }

    /// Report the allocation that compatible interactive requests use for this provider.
    pub fn shares_sessions(&self, provider: &ProviderId) -> bool {
        self.source
            .catalog()
            .lookup(provider.as_str())
            .is_some_and(|definition| definition.allocation == ProviderAllocation::Shared)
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
                if state.shared.get(key).is_some_and(|instance| {
                    *instance.invalidated.borrow() && !instance.terminated.initialized()
                }) {
                    return Err(ProviderError::MutationUnconfirmed);
                }
                if state.shared.get(key).is_some_and(|instance| {
                    *instance.invalidated.borrow()
                        || instance.started.get().is_some_and(|started| {
                            started.as_ref().is_ok_and(|registration| !registration.adapter().instance_healthy())
                        })
                })
                    && let Some(retired) = state.shared.remove(key)
                {
                    // Existing leases keep their exact instance and callback identities. The
                    // registry retains any unfinished native collection until shutdown.
                    state.retired.push(retired);
                    state.resources.remove(key);
                }
                state.shared.entry(key.clone()).or_default().clone()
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
            .get_or_init(|| self.source.create(launch, runtime_root, purpose, resources));
        let registered = start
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
            })?
            .clone();
        if self.state.lock().unwrap().closed || *instance.invalidated.borrow() {
            return Err(registry_closed());
        }
        Ok(ProviderLease {
            registered,
            instance,
            shared: key.is_some(),
        })
    }

    /// Fence an exact generation after failed collection and stop all its native writers.
    /// Concurrent owners share confirmation. An unsuccessful attempt leaves the instance
    /// fenced and retryable. Shutdown still owns residual profile and reader cleanup.
    pub async fn recover(
        lease: &ProviderLease,
        context: OperationContext,
    ) -> Result<(), ProviderError> {
        Self::recover_instance(&lease.instance, &lease.registered, context).await
    }

    async fn recover_instance(
        instance: &Instance,
        registered: &RegisteredProvider,
        context: OperationContext,
    ) -> Result<(), ProviderError> {
        let _guard = instance.lifecycle.lock().await;
        instance.invalidated.send_replace(true);
        instance.terminated.get_or_try_init(|| async {
            if instance.collected.load(std::sync::atomic::Ordering::Acquire) {
                return Ok(());
            }
            let scopes = instance.processes.lock().unwrap()
                .iter().filter_map(std::sync::Weak::upgrade).collect::<Vec<_>>();
            for scope in &scopes {
                scope.fence();
            }
            let (native, mut failures) = tokio::join!(
                biased;
                registered.adapter().terminate(context),
                async { scopes.iter().filter_map(|scope| scope.stop_remaining().err()).collect::<Vec<_>>() },
            );
            if let Err(error) = native {
                failures.insert(0, error);
            }
            collect_failures(failures)
        }).await.copied()
    }

    async fn shutdown_instance(
        instance: &Instance,
        registered: &RegisteredProvider,
        context: OperationContext,
    ) -> Result<(), ProviderError> {
        let guard = instance.lifecycle.lock().await;
        if instance
            .collected
            .load(std::sync::atomic::Ordering::Acquire)
        {
            return Ok(());
        }
        let Err(primary) = registered.adapter().shutdown(context).await else {
            instance
                .collected
                .store(true, std::sync::atomic::Ordering::Release);
            return Ok(());
        };
        drop(guard);
        // A failed shutdown can still own profiles and readers. Leave it retryable
        // even when recovery confirms that all native writers have stopped.
        let id = crate::OperationId::new(uuid::Uuid::new_v4().to_string())?;
        let recovery = OperationContext::unbounded(id, crate::OperationCancellation::channel().1);
        match Self::recover_instance(instance, registered, recovery).await {
            Ok(()) => Err(primary),
            Err(secondary) => collect_failures(vec![primary, secondary]),
        }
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
                .chain(state.retired.iter().cloned())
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
            state.retired.retain(|instance| {
                !instance
                    .collected
                    .load(std::sync::atomic::Ordering::Acquire)
            });
        }
        collect_failures(failures)
    }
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
