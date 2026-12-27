//! Resolve launches within one host, independently of workspace paths.
use forge_provider_api::{
    PromptRequest, ProviderError, ProviderId, ProviderLaunch,
    provider::Provider,
    registration::ProviderInstance,
    registry::{ProviderPurpose, ProviderResolutionError, ProviderSource},
    testing::ProviderTestControl,
};
use std::{
    path::PathBuf,
    sync::{Arc, Mutex},
};
use tokio::sync::mpsc;

type Factory = dyn Fn(ProviderLaunch, PathBuf, ProviderPurpose) -> Result<ProviderInstance, ProviderError>
    + Send
    + Sync;

/// Configure one host's scripted provider and its independent native overrides.
#[derive(Clone, Default)]
pub struct MockProvider {
    routes: Arc<Mutex<Routes>>,
}

#[derive(Default)]
struct Routes {
    session: Option<Arc<Factory>>,
    generation: Option<Arc<Factory>>,
}

fn adapter(provider: Arc<dyn Provider>) -> Arc<Factory> {
    Arc::new(move |_, _, _| {
        Ok(ProviderInstance {
            adapter: provider.clone(),
            test_control: None,
        })
    })
}

/// Construct an independent scripted instance using the runtime's registered implementation.
pub fn scripted(
    launch: ProviderLaunch,
    path: PathBuf,
    _purpose: ProviderPurpose,
) -> Result<ProviderInstance, ProviderError> {
    (forge_provider_mock::REGISTRATION.create)(launch, path, Default::default())
}

impl MockProvider {
    /// Complete each turn normally and report the actual request the named peer received.
    pub fn record_turns(
        &self,
        provider: &str,
        model: &str,
    ) -> Result<mpsc::UnboundedReceiver<PromptRequest>, ProviderResolutionError> {
        let catalog = super::catalog();
        let id = catalog.select(provider)?;
        let (peer, received) = crate::recording_provider(catalog.descriptor(&id)?);
        peer.with_models(vec![crate::model(model)]);
        self.named(id, peer);
        Ok(received)
    }

    /// Observe the scripted controls for each newly opened session in launch order.
    pub fn session_controls(&self) -> mpsc::UnboundedReceiver<Arc<dyn ProviderTestControl>> {
        let (sender, receiver) = mpsc::unbounded_channel();
        self.sessions(move |launch, path, purpose| {
            let instance = scripted(launch, path, purpose)?;
            if let Some(control) = &instance.test_control {
                let _ = sender.send(control.clone());
            }
            Ok(instance)
        });
        receiver
    }

    /// Bind this scenario's routes to a new service without publishing global state.
    pub fn source(&self) -> ProviderSource {
        let routes = self.routes.clone();
        ProviderSource::new(super::catalog(), move |launch, path, purpose| {
            let factory = {
                let routes = routes.lock().unwrap();
                if purpose == ProviderPurpose::Generation {
                    routes.generation.clone()
                } else {
                    routes.session.clone()
                }
            };
            match factory {
                Some(create) => create(launch, path, purpose),
                None => scripted(launch, path, purpose),
            }
        })
    }

    /// Handle root launches and settings discovery with a live peer.
    pub fn session(&self, provider: Arc<dyn Provider>) {
        self.routes.lock().unwrap().session = Some(adapter(provider));
    }

    /// Handle launches for a specific identity while leaving other sessions scripted.
    pub fn named(&self, id: ProviderId, provider: Arc<dyn Provider>) {
        self.sessions(move |launch, path, purpose| {
            if launch.kind == id {
                Ok(ProviderInstance {
                    adapter: provider.clone(),
                    test_control: None,
                })
            } else {
                scripted(launch, path, purpose)
            }
        });
    }

    /// Build a distinct adapter for each root launch.
    pub fn sessions(
        &self,
        create: impl Fn(
            ProviderLaunch,
            PathBuf,
            ProviderPurpose,
        ) -> Result<ProviderInstance, ProviderError>
        + Send
        + Sync
        + 'static,
    ) {
        self.routes.lock().unwrap().session = Some(Arc::new(create));
    }

    /// Keep background requests independent of thread holds.
    pub fn generation(&self, provider: Arc<dyn Provider>) {
        self.routes.lock().unwrap().generation = Some(adapter(provider));
    }
}
