//! Resolve launches within one host, independently of workspace paths.
use forge_provider_api::{
    ProviderError, ProviderId, ProviderLaunch,
    provider::Provider,
    registration::ProviderInstance,
    registry::{ProviderPurpose, ProviderSource},
    testing::{
        ProviderTestControl, TestControlCommand, TestControlResult, TestHoldId, root_thread,
    },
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
    child: Option<Arc<Factory>>,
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
    purpose: ProviderPurpose,
) -> Result<ProviderInstance, ProviderError> {
    (forge_provider_mock::REGISTRATION.create)(launch, path, purpose == ProviderPurpose::Generation)
}

impl MockProvider {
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
                match purpose {
                    ProviderPurpose::Session | ProviderPurpose::Discovery => routes.session.clone(),
                    ProviderPurpose::Child => routes.child.clone(),
                    ProviderPurpose::Generation => routes.generation.clone(),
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

    /// Keep background requests independent of conversation holds.
    pub fn generation(&self, provider: Arc<dyn Provider>) {
        self.routes.lock().unwrap().generation = Some(adapter(provider));
    }

    /// Select a peer for delegated launches without replacing the parent.
    pub fn child(&self, provider: Arc<dyn Provider>) {
        self.routes.lock().unwrap().child = Some(adapter(provider));
    }

    /// Model discovery shuts down its adapter before launching the child.
    pub fn child_with_catalog(&self, catalog: Arc<dyn Provider>, child: Arc<dyn Provider>) {
        let catalog = Mutex::new(Some(catalog));
        self.routes.lock().unwrap().child = Some(Arc::new(move |_, _, _| {
            let adapter = catalog
                .lock()
                .unwrap()
                .take()
                .unwrap_or_else(|| child.clone());
            Ok(ProviderInstance {
                adapter,
                test_control: None,
            })
        }));
    }

    /// Arm each child's first input before exposing the child adapter.
    pub fn hold_children(&self) -> mpsc::UnboundedReceiver<ChildPrompt> {
        let (arrived, receiver) = mpsc::unbounded_channel();
        let runtime = tokio::runtime::Handle::current();
        self.routes.lock().unwrap().child = Some(Arc::new(move |launch, path, purpose| {
            if arrived.is_closed() {
                return scripted(launch, path, purpose);
            }
            let owner = root_thread("fixture");
            let (instance, hold) = forge_provider_mock::held_instance(path, &owner)?;
            let control = instance
                .test_control
                .clone()
                .expect("scripted child has a control");
            let arrived = arrived.clone();
            runtime.spawn(async move {
                tokio::select! {
                    _ = arrived.closed() => {
                        let _ = control.dispatch(&owner, TestControlCommand::Cancel { id: hold.clone() }).await;
                    }
                    result = control.dispatch(&owner, TestControlCommand::Wait { id: hold.clone() }) => {
                        if let Ok(TestControlResult::Pending { response }) = result {
                            let _ = arrived.send(ChildPrompt { control, hold, thread: response.thread_id });
                        }
                    }
                }
            });
            Ok(instance)
        }));
        receiver
    }
}

/// A child invocation that has actually reached its first prompt.
pub struct ChildPrompt {
    /// Inspect requests admitted to this child only.
    pub control: Arc<dyn ProviderTestControl>,
    hold: TestHoldId,
    /// Correlate the pending response with the admitted child.
    pub thread: forge_provider_api::ThreadId,
}

impl ChildPrompt {
    /// Resume the first prompt without advancing other children.
    pub async fn release(&self) -> Result<(), ProviderError> {
        self.control
            .dispatch(
                &root_thread("fixture"),
                TestControlCommand::Release {
                    id: self.hold.clone(),
                },
            )
            .await?;
        Ok(())
    }
}
