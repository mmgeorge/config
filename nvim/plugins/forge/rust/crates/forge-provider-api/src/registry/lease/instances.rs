use super::{Instance, InstanceLossReporter, InstanceProcesses, ProcessScope, ProviderLease};
use crate::{
    OperationContext, ProviderError, ProviderFailureKind, ProviderId, ProviderLaunch,
    ProviderOperation,
    registration::{ProviderAllocation, ProviderResources},
    registry::{
        catalog::ProviderCatalog,
        source::{ProviderPurpose, ProviderSource},
    },
};
use std::{
    collections::HashMap,
    path::{Path, PathBuf},
    sync::{Arc, Mutex, atomic::Ordering},
};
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

#[derive(Default)]
struct Instances {
    closed: bool,
    resources: HashMap<LaunchKey, ProviderResources>,
    shared: HashMap<LaunchKey, Arc<Instance>>,
    dedicated: Vec<Arc<Instance>>,
}

/// Opaque key for retaining the execution driver associated with a launch.
#[derive(Clone, Eq, Hash, PartialEq)]
pub struct SessionRuntimeKey(Option<String>);

// Keep launch arguments out of logs. Roots distinguish process-wide workspace configuration.
#[derive(Clone, Eq, Hash, PartialEq)]
struct LaunchKey {
    provider: ProviderId,
    command: Vec<String>,
    runtime_root: PathBuf,
    workspace: PathBuf,
}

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
        self.catalog()
            .lookup(provider.as_str())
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
        let instance = next
            .as_ref()
            .map_err(Clone::clone)?
            .upgrade()
            .ok_or_else(registry_closed)?;
        if self.state.lock().unwrap().closed || *instance.invalidated.borrow() {
            return Err(registry_closed());
        }
        Ok(ProviderLease {
            instance,
            shared: previous.shared,
        })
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
            .catalog()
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
                    if *instance.invalidated.borrow() && !instance.collected.load(Ordering::Acquire)
                    {
                        return Err(ProviderError::MutationUnconfirmed);
                    }
                }
                if state
                    .shared
                    .get(key)
                    .is_some_and(|instance| *instance.invalidated.borrow())
                {
                    state.shared.remove(key);
                    state.resources.remove(key);
                }
                state
                    .shared
                    .entry(key.clone())
                    .or_insert_with(|| {
                        Arc::new(Instance {
                            scope: self.scope.as_ref().map(|create| create()),
                            ..Instance::default()
                        })
                    })
                    .clone()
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
            let resources = state
                .resources
                .entry(launch_key.clone())
                .or_default()
                .clone();
            (instance, resources)
        };

        // Local construction may fail or block. Waiters on other keys remain independent.
        let start = instance.started.get_or_init(|| {
            let mut resources = resources;
            resources.workspace = Some(launch_key.workspace.clone());
            resources.process_owner = instance.scope.as_ref().map(|scope| scope.owner.clone());
            resources.loss = InstanceLossReporter(Arc::downgrade(&instance));
            self.source.create(launch, runtime_root, purpose, resources)
        });
        start.as_ref().map_err(|error| {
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
            if let Err(error) = Instance::shutdown(&instance, registered, context.clone()).await {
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
