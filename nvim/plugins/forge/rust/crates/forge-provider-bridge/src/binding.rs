//! Preserve one resolved adapter and the exact identity of each native generation.
use crate::{
    operation::{OperationControl, OperationRegistry},
    ownership::{ObservedAgentAssociation, OwnershipRegistry},
};
use forge_provider_api::{
    BindingId, ProviderDescriptor, ProviderError, ProviderEvent, ProviderOperation,
    provider::Provider as NativeProvider, testing::ProviderTestControl,
};
use forge_thread_identity::{ScopeOwner, ThreadOwner};
use std::{collections::HashMap, sync::Arc};
use tokio::sync::Mutex;

/// Distinguish retained provenance from a generation still authorized to mutate session metadata.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum NativeBindingStatus {
    Active,
    RetiredKnown,
}

/// Retain ambiguous native generations until provider-wide collection proves all resources closed.
pub struct BindingCollection {
    lease: forge_provider_api::registry::ProviderLease,
    retired_bindings: std::sync::Mutex<HashMap<ThreadOwner, Option<BindingId>>>,
    ownership: std::sync::Mutex<HashMap<BindingId, Arc<std::sync::Mutex<OwnershipRegistry>>>>,
    owner_admission: std::sync::Mutex<HashMap<ThreadOwner, Arc<tokio::sync::RwLock<()>>>>,

    fence: Arc<std::sync::atomic::AtomicBool>,

    collected: std::sync::atomic::AtomicBool,
    changed: tokio::sync::Notify,
}
impl BindingCollection {
    /// Bind the resolved provider, its descriptor and optional test control to one admission fence.
    pub fn new(
        lease: forge_provider_api::registry::ProviderLease,
        fence: Arc<std::sync::atomic::AtomicBool>,
    ) -> Self {
        Self {
            lease,
            fence,
            retired_bindings: Default::default(),
            ownership: Default::default(),
            owner_admission: Default::default(),


            collected: Default::default(),
            changed: Default::default(),
        }
    }

    /// Validate the original binding after any asynchronous fork preparation.
    pub fn fork_source(
        &self,
        source: &forge_provider_api::ForkSource,
    ) -> Result<&dyn NativeProvider, ProviderError> {
        use forge_provider_api::ForkSource;
        let binding = match source {
            ForkSource::Binding(id) | ForkSource::BindingCheckpoint { binding: id, .. } => Some(id),
            ForkSource::Checkpoint { .. } => None,
        };
        self.lease.admit(ProviderOperation::ThreadFork, binding)
    }

    /// Reject late opens once instance disposal has started.
    pub fn opener(&self) -> Result<&dyn NativeProvider, ProviderError> {
        self.lease.admit(ProviderOperation::ThreadOpen, None)
    }

    /// Borrow the selected adapter for a prepared native request.
    pub fn adapter(&self) -> &Arc<dyn NativeProvider> {
        self.lease.adapter()
    }

    /// Borrow the identity and baseline capabilities supplied at registration.
    pub fn descriptor(&self) -> &ProviderDescriptor {
        self.lease.registered().descriptor()
    }

    /// Get deterministic controls only when supplied by the resolved registration.
    pub fn test_control(&self) -> Option<Arc<dyn ProviderTestControl>> {
        self.lease.registered().test_control().cloned()
    }

    /// Wake each retained relay after successful provider-wide collection.
    pub fn confirm_collection(&self) {
        self.collected
            .store(true, std::sync::atomic::Ordering::Release);
        self.changed.notify_waiters();
    }

    /// Register a waiter before inspecting the stream or its stop boundary.
    pub fn changed(&self) -> tokio::sync::futures::Notified<'_> {
        self.changed.notified()
    }

    /// Forget an old close receipt when a new host session takes ownership.
    pub fn begin_owner(&self, owner: &ThreadOwner) {
        self.retired_bindings
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .remove(owner);
    }

    /// Retain the last collection result for repeated close requests.
    pub fn record_retired(&self, owner: &ThreadOwner, binding: Option<BindingId>) {
        self.retired_bindings
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .insert(owner.clone(), binding);
    }

    /// Get the generation whose close was already collected.
    pub fn retired_binding(&self, owner: &ThreadOwner) -> Option<BindingId> {
        self.retired_bindings
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get(owner)
            .cloned()
            .flatten()
    }

    /// Reserve the sole registry for a generation and quarantine any duplicate.
    pub fn register(
        &self,
        binding: &BindingId,
        owner: &ThreadOwner,
        operations: Arc<OperationRegistry>,
    ) -> Option<Arc<std::sync::Mutex<OwnershipRegistry>>> {
        let ownership = Arc::new(std::sync::Mutex::new(OwnershipRegistry::new(
            binding.clone(),
            owner.clone(),
            operations,
        )));
        let admitted = {
            let mut registrations = self
                .ownership
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            match registrations.entry(binding.clone()) {
                std::collections::hash_map::Entry::Vacant(entry) if !self.ambiguous(binding) => {
                    entry.insert(ownership.clone());
                    true
                }
                std::collections::hash_map::Entry::Vacant(_) => false,
                std::collections::hash_map::Entry::Occupied(_) => false,
            }
        };
        if !admitted {
            self.session(binding).quarantine();
            self.reject();
            return None;
        }
        Some(ownership)
    }

    /// Retrieve the exact registry retained for the native generation.
    pub fn registry(
        &self,
        binding: &BindingId,
    ) -> Result<Arc<std::sync::Mutex<OwnershipRegistry>>, ProviderError> {
        self.ownership
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get(binding)
            .cloned()
            .ok_or_else(|| {
                ProviderError::Execution(
                    forge_provider_api::ExecutionFault::ownership_conflict(),
                )
            })
    }

    /// Disable mutable metadata updates for a retired generation.
    pub fn retire(&self, binding: &BindingId) {
        self.session(binding).retire();
        if let Some(registry) = self
            .ownership
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get(binding)
        {
            registry
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .retire();
        }
    }

    /// Get the owner's admission lock, forgetting locks that nobody holds or awaits.
    pub fn owner_lock(&self, owner: &ThreadOwner) -> Arc<tokio::sync::RwLock<()>> {
        let mut locks = self
            .owner_admission
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        // Only the map retains an idle lock, so a later operation can safely start a fresh one.
        locks.retain(|_, lock| Arc::strong_count(lock) > 1);
        locks.entry(owner.clone()).or_default().clone()
    }

    /// Validate exact original provenance before applying mutable native session metadata.
    pub fn binding_source_status(
        &self,
        binding: &BindingId,
        owner: &ThreadOwner,
        thread: Option<&forge_provider_api::ThreadId>,
    ) -> Result<NativeBindingStatus, ProviderError> {
        let ownership = self.registry(binding)?;
        let status = ownership
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .source_status(owner, thread)?;
        Ok(
            if self.fence.load(std::sync::atomic::Ordering::Acquire) || self.ambiguous(binding) {
                NativeBindingStatus::RetiredKnown
            } else {
                status
            },
        )
    }
    /// Resolve host publications only to an exact previously registered native child scope.
    pub fn observed_scope(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<ObservedAgentAssociation, ProviderError> {
        let rejected =
            || ProviderError::Execution(forge_provider_api::ExecutionFault::ownership_conflict());
        let turn = scope.turn_id().map_err(|_| rejected())?;
        let registrations = self
            .ownership
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .values()
            .cloned()
            .collect::<Vec<_>>();
        let mut matched = None;
        for registration in registrations {
            let proof = registration
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .observed_child(&scope.owner().thread_id(), &turn);
            if let Ok(proof) = proof
                && proof.turn() == scope
            {
                if matched.is_some() {
                    return Err(rejected());
                }
                matched = Some(proof);
            }
        }
        matched.ok_or_else(rejected)
    }

    /// Reserve one returned native generation before completion bookkeeping may attempt cleanup.
    pub fn observe_returned(&self, binding: &BindingId) -> bool {
        if self.lease.claim(binding) {
            return true;
        }
        self.reject();
        false
    }
    /// Fence all per-binding authority once an identifier no longer selects one native resource.
    fn reject(&self) {
        self.fence.store(true, std::sync::atomic::Ordering::Release);
        self.changed.notify_waiters();
    }
    /// Get whether provider-wide shutdown has confirmed all native resources collected.
    pub fn collected(&self) -> bool {
        self.collected.load(std::sync::atomic::Ordering::Acquire)
    }
    /// Get whether this identifier no longer uniquely identifies native cleanup authority.
    pub fn ambiguous(&self, binding: &BindingId) -> bool {
        self.session(binding).ambiguous()
    }

    pub fn session(&self, binding: &BindingId) -> forge_provider_api::registry::ProviderSession {
        self.lease.session(binding)
    }

    pub fn lost(&self) -> bool {
        self.lease.invalidated()
    }
    /// Wait for confirmed provider-wide collection while retaining the sole stream.
    async fn wait(&self) {
        loop {
            let changed = self.changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            if self.collected.load(std::sync::atomic::Ordering::Acquire) {
                return;
            }
            changed.await;
        }
    }
}

/// Identify child traffic outside this binding's independent invocation authority.
pub fn is_native_child_observation(owner: &ThreadOwner, event: &ProviderEvent) -> bool {
    let thread = match event {
        ProviderEvent::Agent {
            event: forge_provider_api::AgentEvent::Interaction(interaction),
            ..
        } => &interaction.thread_id,
        ProviderEvent::Agent { .. } => return true,
        ProviderEvent::Thread { thread_id, .. }
        | ProviderEvent::Turn { thread_id, .. }
        | ProviderEvent::Item { thread_id, .. } => thread_id,
        ProviderEvent::Provider {
            event: forge_provider_api::ProviderConnectionEvent::Warning(warning),
        } => match &warning.scope {
            forge_provider_api::WarningScope::Agent { .. } => return true,
            forge_provider_api::WarningScope::Thread { thread_id }
            | forge_provider_api::WarningScope::Turn { thread_id, .. }
            | forge_provider_api::WarningScope::Item { thread_id, .. } => thread_id,
            forge_provider_api::WarningScope::Provider
            | forge_provider_api::WarningScope::Operation { .. } => return false,
        },
        ProviderEvent::Provider { .. } => return false,
    };
    ThreadOwner::from_thread_id(thread)
        .is_ok_and(|candidate| candidate.session_id() == owner.session_id() && candidate != *owner)
}

/// Always attempt collection after fencing, retaining the original observation failure.
pub async fn retire_failed_observer(
    binding: &BindingId,
    retired: &Mutex<bool>,
    retiring: &std::sync::atomic::AtomicBool,
    collection: &BindingCollection,
    primary: ProviderError,
) -> Result<(), ProviderError> {
    if collection.collected() || collection.lost() {
        return Ok(());
    }
    if collection.ambiguous(binding) {
        collection.wait().await;
        return Ok(());
    }
    retiring.store(true, std::sync::atomic::Ordering::Release);
    let mut errors = Vec::new();
    let mut retired = retired.lock().await;
    if !*retired && !collection.lost() {
        match collection
            .session(binding)
            .thread_close(
                OperationControl::fresh(ProviderOperation::ThreadClose)?.context(),
            )
            .await
        {
            Ok(()) => *retired = true,
            Err(error) => errors.push(error),
        }
    }
    if errors.is_empty() {
        Ok(())
    } else {
        Err(ProviderError::Combined {
            primary: Box::new(primary),
            secondary: errors,
        })
    }
}
