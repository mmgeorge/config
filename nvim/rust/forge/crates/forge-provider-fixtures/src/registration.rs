//! Route native launches to the adapter installed for one temporary fixture.

use forge_provider_api::{
    ProviderError, ProviderLaunch, provider::Provider, registration::ProviderInstance,
};
use std::{
    collections::HashMap,
    path::{Path, PathBuf},
    sync::{Arc, LazyLock, Mutex},
};

type Factory =
    dyn Fn(ProviderLaunch, PathBuf, bool) -> Result<ProviderInstance, ProviderError> + Send + Sync;

static FACTORIES: LazyLock<Mutex<HashMap<PathBuf, Arc<Factory>>>> = LazyLock::new(Mutex::default);

/// Keep the override alive while the service may still open providers.
#[must_use]
pub struct RegistrationGuard(PathBuf);

impl Drop for RegistrationGuard {
    fn drop(&mut self) {
        let factory = FACTORIES.lock().unwrap().remove(&self.0);
        drop(factory);
    }
}

/// Serve all launches below this fixture root with one native adapter.
pub fn install(root: &Path, adapter: Arc<dyn Provider>) -> RegistrationGuard {
    register(root, move |_, _, _| {
        Ok(ProviderInstance {
            adapter: adapter.clone(),
            test_control: None,
        })
    })
}

/// Supply independent adapters for sessions, replacements or background generation.
/// The runtime directory passed to the catalog lies below the temporary fixture root.
pub fn register(
    root: &Path,
    factory: impl Fn(ProviderLaunch, PathBuf, bool) -> Result<ProviderInstance, ProviderError>
    + Send
    + Sync
    + 'static,
) -> RegistrationGuard {
    let root = root.canonicalize().expect("fixture root must exist");
    let mut factories = FACTORIES.lock().unwrap();
    if factories.contains_key(&root) {
        drop(factories);
        panic!("a fixture already owns {}", root.display());
    }
    factories.insert(root.clone(), Arc::new(factory));
    RegistrationGuard(root)
}

pub(crate) fn create(
    launch: ProviderLaunch,
    runtime_root: PathBuf,
    generation_only: bool,
) -> Result<ProviderInstance, ProviderError> {
    // The provider can be created before its versioned state directory exists.
    let existing = runtime_root
        .ancestors()
        .find_map(|path| path.canonicalize().ok());
    let factory = existing.and_then(|path| {
        let factories = FACTORIES.lock().unwrap();
        path.ancestors()
            .find_map(|root| factories.get(root).cloned())
    });
    match factory {
        Some(factory) => factory(launch, runtime_root, generation_only),
        None => (forge_provider_mock::REGISTRATION.create)(launch, runtime_root, generation_only),
    }
}
