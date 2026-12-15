//! Allocate and release private runtime profiles.

use forge_provider_api::session::{ResourceLease, SessionRequest};
use forge_provider_api::{ProviderError, ProviderFailureKind, ProviderOperation};
use forge_provider_runtime::error::{LockUnpoisoned, failure};
use std::path::{Path, PathBuf};
use std::sync::Arc;

pub(super) type ProfileSlot = Arc<std::sync::Mutex<ProfileContents>>;

pub(super) struct ProfileContents {
    profile: Option<forge_provider_runtime::profile::ResourceProfile>,
    lease: Option<Arc<dyn ResourceLease>>,
}

/// Keep the allocation registered even when native preparation or implicit cleanup fails.
pub(super) struct RetainedResources {
    slot: ProfileSlot,
}

impl RetainedResources {
    /// Get the live private layout without exposing a lock guard to native callers.
    pub(super) fn path(&self) -> PathBuf {
        self.slot
            .lock_unpoisoned()
            .profile
            .as_ref()
            .expect("native profile remains live until explicit collection")
            .path()
            .to_owned()
    }

    /// Collect the allocation while preserving a failed native profile for another attempt.
    pub(super) fn close(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        close_profile_slot(&self.slot, operation)
    }
}

impl Drop for RetainedResources {
    /// Leave failed cleanup in the provider registry instead of invoking an unowned keep fallback.
    fn drop(&mut self) {
        let _ = self.close(ProviderOperation::ThreadClose);
    }
}

/// Collect only slots whose native leases have ended, leaving active ownership intact.
fn close_profile_slot(
    slot: &ProfileSlot,
    operation: ProviderOperation,
) -> Result<(), ProviderError> {
    let mut retained = slot.lock_unpoisoned();
    if let Some(profile) = retained.profile.as_mut() {
        profile
            .close()
            .map_err(|error| error.into_provider_error(operation))?;
    }
    retained.profile.take();
    retained.lease.take();
    Ok(())
}

/// Register allocation ownership before any fallible binding or native preparation.
pub(super) fn make_profile(
    profiles: &std::sync::Mutex<Vec<ProfileSlot>>,
    root: &Path,
    request: &SessionRequest,
) -> Result<RetainedResources, ProviderError> {
    let operation = crate::operation::current()
        .map_or(ProviderOperation::ThreadOpen, |operation| {
            operation.operation
        });
    prepare_profile(
        profiles,
        root,
        request.resource_lease.clone(),
        operation,
        |profile| profile.bind_skills(&request.configuration.resources.skills, "skills"),
    )
}

/// Keep failed preparation and independent cleanup causes without surrendering the allocation.
fn prepare_profile(
    profiles: &std::sync::Mutex<Vec<ProfileSlot>>,
    root: &Path,
    lease: Option<Arc<dyn ResourceLease>>,
    operation: ProviderOperation,
    prepare: impl FnOnce(
        &mut forge_provider_runtime::profile::ResourceProfile,
    ) -> Result<(), forge_provider_runtime::profile::ProfileError>,
) -> Result<RetainedResources, ProviderError> {
    let profile = forge_provider_runtime::profile::ResourceProfile::create(root, "copilot")
        .map_err(|error| error.into_provider_error(operation))?;
    let slot = Arc::new(std::sync::Mutex::new(ProfileContents {
        profile: Some(profile),
        lease,
    }));
    {
        let mut profiles = profiles.lock_unpoisoned();
        profiles.retain(|slot| slot.lock_unpoisoned().profile.is_some());
        profiles.push(slot.clone());
    }
    let owner = RetainedResources { slot };
    let prepared = {
        let mut retained = owner.slot.lock_unpoisoned();
        prepare(
            retained
                .profile
                .as_mut()
                .expect("allocated profile is registered before preparation"),
        )
    };
    if let Err(error) = prepared {
        let cause = error.into_provider_error(operation);
        return Err(match owner.close(operation) {
            Ok(()) => cause,
            Err(cleanup) => ProviderError::PreparationCleanup {
                cause: Box::new(cause),
                cleanup: Box::new(cleanup),
            },
        });
    }
    Ok(owner)
}

/// Retry released native profiles without closing allocations still leased by a binding.
pub(super) fn collect_profiles(
    profiles: &std::sync::Mutex<Vec<ProfileSlot>>,
    operation: ProviderOperation,
) -> Result<(), ProviderError> {
    let mut retained = profiles.lock_unpoisoned();
    let mut failures = Vec::new();
    retained.retain(|slot| {
        if slot.lock_unpoisoned().profile.is_none() {
            return false;
        }
        if Arc::strong_count(slot) > 1 {
            failures.push(failure(operation, ProviderFailureKind::ResourceConflict));
            return true;
        }
        match close_profile_slot(slot, operation) {
            Ok(()) => false,
            Err(error) => {
                failures.push(error);
                true
            }
        }
    });
    if failures.is_empty() {
        return Ok(());
    }
    let primary = failures.remove(0);
    Err(if failures.is_empty() {
        primary
    } else {
        ProviderError::Combined {
            primary: Box::new(primary),
            secondary: failures,
        }
    })
}
