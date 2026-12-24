use async_trait::async_trait;
use forge_provider_api::ProviderError;
use forge_provider_api::{ProviderOperationError, ProviderErrorKind, ProviderOperation};
use forge_provider_runtime::resource_cleanup::{NativeResource, ResourceCleanup, RetainedProfile};
use std::path::Path;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

#[tokio::test]
async fn failed_instance_termination_still_collects_other_native_resources() {
    let provider = ResourceCleanup::default();
    let failed = FixtureNative::retained(&provider.scope(), false);
    let collected = FixtureNative::retained(&provider.scope(), true);

    assert!(provider.terminate().await.is_err());

    assert!(!failed.is_collected());
    assert!(collected.is_collected());
}

/// Stand in for one native process whose collection the test decides.
struct FixtureNative {
    collects: bool,
    collected: AtomicBool,
}

impl FixtureNative {
    fn retained(cleanup: &ResourceCleanup, collects: bool) -> Arc<Self> {
        let native = Arc::new(Self {
            collects,
            collected: AtomicBool::new(false),
        });
        cleanup.retain_native(native.clone());
        native
    }
}

#[async_trait]
impl NativeResource for FixtureNative {
    async fn shutdown(&self) -> Result<(), ProviderError> {
        if !self.collects {
            return Err(ProviderOperationError::new(
                ProviderOperation::Shutdown,
                ProviderErrorKind::Runtime,
            )
            .into());
        }
        self.collected.store(true, Ordering::Release);
        Ok(())
    }

    fn is_collected(&self) -> bool {
        self.collected.load(Ordering::Acquire)
    }
}

struct FixtureLease;

impl forge_provider_api::ResourceLease for FixtureLease {}

/// Retain a profile whose link position holds a directory, which link removal rejects.
fn retain_unremovable_profile(
    cleanup: &ResourceCleanup,
    root: &Path,
) -> (Arc<RetainedProfile>, std::path::PathBuf) {
    let source = root.join("source");
    std::fs::create_dir(&source).unwrap();
    let mut profile =
        forge_provider_runtime::profile::ResourceProfile::create(root, "fixture").unwrap();
    profile.bind(&source, "linked").unwrap();
    let link = profile.path().join("linked");
    std::fs::remove_dir(&link)
        .or_else(|_| std::fs::remove_file(&link))
        .unwrap();
    std::fs::create_dir(&link).unwrap();
    (cleanup.retain_profile(profile), link)
}

/// Forced termination proves only that native processes stopped, so a profile it cannot
/// remove yet must stay owned for the next collection instead of failing the termination.
#[tokio::test]
async fn forced_termination_succeeds_and_retains_a_profile_that_cannot_close() {
    let root = tempfile::tempdir().unwrap();
    let provider = ResourceCleanup::default();
    let binding = provider.scope();
    let native = FixtureNative::retained(&binding, true);
    let (profile, link) = retain_unremovable_profile(&binding, root.path());
    let lease: Arc<dyn forge_provider_api::ResourceLease> = Arc::new(FixtureLease);
    let released = Arc::downgrade(&lease);
    binding.retain_lease(Some(lease));
    binding.terminate().await.unwrap();

    assert!(native.is_collected());
    // The scope reports its native side gone although the retained profile keeps it open.
    assert!(binding.natives_collected());
    assert!(!binding.is_collected());
    assert!(profile.path().exists());
    assert!(released.upgrade().is_some());
    let retried = provider.shutdown().await.unwrap_err();
    assert!(matches!(
        retried,
        ProviderError::Failure { failure, .. }
            if failure.operation() == ProviderOperation::Shutdown
                && failure.kind() == ProviderErrorKind::Runtime
    ));
    assert!(!binding.is_collected());

    std::fs::remove_dir(link).unwrap();
    provider.shutdown().await.unwrap();

    assert!(binding.is_collected());
    assert!(!profile.path().exists());
    assert!(released.upgrade().is_none());
}

/// A native process that is not collected can still read its profile and call back through
/// its lease, so the termination fails and neither dependent resource is touched.
#[tokio::test]
async fn forced_termination_fails_while_a_native_resource_is_uncollected() {
    let root = tempfile::tempdir().unwrap();
    let provider = ResourceCleanup::default();
    let binding = provider.scope();
    let native = FixtureNative::retained(&binding, false);
    let profile = binding.retain_profile(
        forge_provider_runtime::profile::ResourceProfile::create(root.path(), "fixture").unwrap(),
    );
    let lease: Arc<dyn forge_provider_api::ResourceLease> = Arc::new(FixtureLease);
    let released = Arc::downgrade(&lease);
    binding.retain_lease(Some(lease));

    let error = binding.terminate().await.unwrap_err();

    assert!(matches!(
        error,
        ProviderError::Failure { failure, .. } if failure.kind() == ProviderErrorKind::Runtime
    ));
    assert!(!native.is_collected());
    assert!(!binding.natives_collected());
    assert!(profile.path().exists());
    assert!(released.upgrade().is_some());
    assert!(!binding.is_collected());
}
