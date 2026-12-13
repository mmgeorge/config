//! Retained cleanup graph for native provider processes, profiles, and callback leases.
//!
//! A native adapter registers every resource it creates before startup can suspend or fail, so a
//! cancelled or failed open still collects its process tree. Profiles and callback leases outlive
//! the processes that use them: a profile closes only after every native process has been
//! collected, and a lease is released only after its profiles closed, because a still-running
//! process can read the profile or call back through the lease.

use crate::error::LockUnpoisoned;
use async_trait::async_trait;
use forge_provider_api::ProviderError;
use std::path::Path;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use tokio::sync::Mutex;

/// Collect one native process and its reader tasks for a retained cleanup graph.
#[async_trait]
pub trait NativeResource: Send + Sync {
    /// Collect the process tree and reader tasks, retaining handles so a failed attempt can retry.
    async fn shutdown(&self) -> Result<(), ProviderError>;
    /// Kill the process tree without the exit grace `shutdown` allows, then join its readers.
    ///
    /// A resource without a graceful phase collects exactly as `shutdown` does.
    async fn terminate(&self) -> Result<(), ProviderError> {
        self.shutdown().await
    }
    /// Report positive collection evidence without awaiting a collection in progress.
    fn is_collected(&self) -> bool;
}

/// Retain native resources from spawn through successful collection, including failed opens.
#[derive(Clone)]
pub struct ResourceCleanup {
    resources: Arc<std::sync::Mutex<Vec<RetainedResource>>>,
    parent: Option<Arc<std::sync::Mutex<Vec<RetainedResource>>>>,
    admission: Arc<AtomicBool>,
    parent_admission: Option<Arc<AtomicBool>>,
}

impl Default for ResourceCleanup {
    fn default() -> Self {
        Self {
            resources: Arc::new(std::sync::Mutex::new(Vec::new())),
            parent: None,
            admission: Arc::new(AtomicBool::new(true)),
            parent_admission: None,
        }
    }
}

impl ResourceCleanup {
    /// Test whether two handles retain the same exact operation's resources.
    pub fn same_scope(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.resources, &other.resources)
    }

    /// Create an operation-local cleanup scope while preserving provider shutdown ownership.
    pub fn scope(&self) -> Self {
        Self {
            resources: Arc::new(std::sync::Mutex::new(Vec::new())),
            parent: Some(self.parent.as_ref().unwrap_or(&self.resources).clone()),
            admission: Arc::new(AtomicBool::new(true)),
            parent_admission: Some(
                self.parent_admission
                    .as_ref()
                    .unwrap_or(&self.admission)
                    .clone(),
            ),
        }
    }

    /// Retain a native profile before a connection can load it or suspend startup.
    pub fn retain_profile(&self, profile: crate::profile::ResourceProfile) -> Arc<RetainedProfile> {
        let profile = Arc::new(RetainedProfile {
            path: profile.path().to_owned(),
            profile: Mutex::new(Some(profile)),
            collected: AtomicBool::new(false),
        });
        self.retain(RetainedResource::Profile(profile.clone()));
        profile
    }

    /// Retain callback/server authority until its native resources and profile have collected.
    pub fn retain_lease(
        &self,
        lease: Option<Arc<dyn forge_provider_api::ResourceLease>>,
    ) -> Arc<RetainedLease> {
        let collected = lease.is_none();
        let lease = Arc::new(RetainedLease {
            lease: Mutex::new(lease),
            collected: AtomicBool::new(collected),
        });
        self.retain(RetainedResource::Lease(lease.clone()));
        lease
    }

    /// Retain one native process before its startup can suspend or fail.
    pub fn retain_native(&self, native: Arc<dyn NativeResource>) {
        self.retain(RetainedResource::Native(native));
    }

    /// Get whether every resource registered to this operation completed collection.
    pub fn is_collected(&self) -> bool {
        self.resources
            .lock_unpoisoned()
            .iter()
            .all(RetainedResource::is_collected)
    }

    /// Get whether every native process and reader registered to this operation was collected.
    ///
    /// A forced termination can succeed while a profile it could not remove stays retained, so
    /// [`Self::is_collected`] stays false for a scope that has no native side left. Use this
    /// query to decide whether a native process can still be addressed, and `is_collected` to
    /// decide whether collection has anything left to retry.
    pub fn natives_collected(&self) -> bool {
        natives_collected(&self.retained())
    }

    /// Stop native launch admission before collecting this operation's pending resources.
    pub fn close_admission(&self) {
        self.admission.store(false, Ordering::Release);
    }

    /// Require both this operation and the provider shutdown owner to admit native launch.
    pub fn is_admitting(&self) -> bool {
        self.admission.load(Ordering::Acquire)
            && self
                .parent_admission
                .as_ref()
                .is_none_or(|parent| parent.load(Ordering::Acquire))
    }

    /// Register ownership before startup can suspend or fail.
    fn retain(&self, resource: RetainedResource) {
        if let Some(parent) = &self.parent {
            parent.lock_unpoisoned().push(resource.clone());
        }
        self.resources.lock_unpoisoned().push(resource);
    }

    /// Kill every native process at once, then collect profiles and leases as `shutdown` does.
    ///
    /// Success proves that every native process and reader of this scope was collected, which is
    /// all a forced termination promises. A profile that cannot be removed yet does not fail it:
    /// [`RetainedProfile::close`] logs the cause, the profile and the leases behind it stay
    /// retained here and in the provider-level graph, and the next `shutdown` of either retries
    /// them and reports a failure that persists.
    pub async fn terminate(&self) -> Result<(), ProviderError> {
        self.close_admission();
        for resource in &self.retained() {
            if let RetainedResource::Native(native) = resource {
                native.terminate().await?;
            }
        }
        // A startup that was already past admission can have registered more while the kill ran.
        let resources = self.retained();
        let native_errors = collect_natives(&resources).await;
        // The outcome reports native collection alone. Dependent failures stay retained for retry.
        collect_dependents(&resources).await;
        combine(native_errors)
    }

    /// Retry processes first, then profiles and callback leases only after native collection.
    pub async fn shutdown(&self) -> Result<(), ProviderError> {
        self.close_admission();
        let resources = self.retained();
        let mut errors = collect_natives(&resources).await;
        errors.extend(collect_dependents(&resources).await);
        combine(errors)
    }

    /// Snapshot the retained resources so collection never holds the registration lock.
    fn retained(&self) -> Vec<RetainedResource> {
        self.resources.lock_unpoisoned().clone()
    }
}

/// Collect every native process and its readers, returning each failed attempt for retry.
async fn collect_natives(resources: &[RetainedResource]) -> Vec<ProviderError> {
    let mut errors = Vec::new();
    for resource in resources {
        if let RetainedResource::Native(native) = resource
            && let Err(error) = native.shutdown().await
        {
            errors.push(error);
        }
    }
    errors
}

/// Get whether every native process and its readers among `resources` completed collection.
fn natives_collected(resources: &[RetainedResource]) -> bool {
    resources.iter().all(|resource| match resource {
        RetainedResource::Native(_) => resource.is_collected(),
        RetainedResource::Profile(_) | RetainedResource::Lease(_) => true,
    })
}

/// Close profiles once no native process can read them, then release the leases behind closed
/// profiles. Each failed profile close is returned while its profile and leases stay retained.
async fn collect_dependents(resources: &[RetainedResource]) -> Vec<ProviderError> {
    let mut errors = Vec::new();
    if natives_collected(resources) {
        for resource in resources {
            if let RetainedResource::Profile(profile) = resource
                && let Err(error) = profile
                    .close(forge_provider_api::ProviderOperation::Shutdown)
                    .await
            {
                errors.push(error);
            }
        }
    }
    let prerequisites_collected = resources.iter().all(|resource| match resource {
        RetainedResource::Native(_) | RetainedResource::Profile(_) => resource.is_collected(),
        RetainedResource::Lease(_) => true,
    });
    if prerequisites_collected {
        for resource in resources {
            if let RetainedResource::Lease(lease) = resource {
                lease.release().await;
            }
        }
    }
    errors
}

/// Report the first collection failure and keep the rest attached to it.
fn combine(errors: Vec<ProviderError>) -> Result<(), ProviderError> {
    let mut errors = errors.into_iter();
    let Some(primary) = errors.next() else {
        return Ok(());
    };
    let secondary = errors.collect::<Vec<_>>();
    if secondary.is_empty() {
        Err(primary)
    } else {
        Err(ProviderError::Combined {
            primary: Box::new(primary),
            secondary,
        })
    }
}

/// Keep native startup, profile, and callback ownership in one retained cleanup graph.
#[derive(Clone)]
enum RetainedResource {
    Native(Arc<dyn NativeResource>),
    Profile(Arc<RetainedProfile>),
    Lease(Arc<RetainedLease>),
}

impl RetainedResource {
    /// Get positive collection evidence without awaiting a resource currently being collected.
    fn is_collected(&self) -> bool {
        match self {
            Self::Native(native) => native.is_collected(),
            Self::Profile(profile) => profile.collected.load(Ordering::Acquire),
            Self::Lease(lease) => lease.collected.load(Ordering::Acquire),
        }
    }
}

/// Retain one profile across native load/configuration failures and cleanup retries.
pub struct RetainedProfile {
    path: std::path::PathBuf,
    profile: Mutex<Option<crate::profile::ResourceProfile>>,
    collected: AtomicBool,
}

impl RetainedProfile {
    /// Get the unchanged native profile path while its retained owner controls collection.
    pub fn path(&self) -> &Path {
        &self.path
    }

    /// Close the profile once and retain a failed close for the next cleanup attempt.
    ///
    /// A caller may drop the returned error because a later collection retries the profile, so
    /// each failed attempt is logged here, where the filesystem cause is still known.
    pub async fn close(
        &self,
        operation: forge_provider_api::ProviderOperation,
    ) -> Result<(), ProviderError> {
        let mut profile = self.profile.lock().await;
        if let Some(retained) = profile.as_mut()
            && let Err(error) = retained.close()
        {
            // An io error names an OS condition, never profile content or a credential.
            tracing::warn!(target: "forge::provider", event_name = "provider.profile.close_failed",
                operation = ?operation, error = %format_args!("{:?}: {error}", error.io_kind()));
            return Err(match error.into_provider_error(operation) {
                ProviderError::Failure { failure, message } => ProviderError::from_failure(
                    failure.at_phase(
                        forge_provider_api::ProviderPhase::Collection,
                        forge_provider_api::FailureDisposition::Invalidated,
                    ),
                    message,
                ),
                error => error,
            });
        }
        profile.take();
        self.collected.store(true, Ordering::Release);
        Ok(())
    }
}

/// Retain host callback authority until all native users have been collected.
pub struct RetainedLease {
    lease: Mutex<Option<Arc<dyn forge_provider_api::ResourceLease>>>,
    collected: AtomicBool,
}

impl RetainedLease {
    /// Release callback/server ownership after native collection, idempotently across retries.
    pub async fn release(&self) {
        self.lease.lock().await.take();
        self.collected.store(true, Ordering::Release);
    }
}
