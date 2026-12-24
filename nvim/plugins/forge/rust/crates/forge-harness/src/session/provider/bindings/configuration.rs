use std::collections::HashMap;
use std::path::Path;
use std::sync::{Arc, Weak, atomic::Ordering};

use forge_provider_api::{
    BindingId, ConfiguredSession, EventScope, OperationContext, OperationId, ProviderDescriptor,
    ProviderError, ProviderSessionId, SessionConfiguration,
    error::{ProviderErrorKind, ProviderOperation},
};
use forge_provider_bindings::observation::ObservationState;

use super::super as provider;
use super::{
    NativeBinding, OperationControl, Provider, ProviderLockError, ProviderThread, QueueItem,
    ThreadIdentity, failure, failure_with_source,
};

impl Provider {
    /// Reuse the configuration already read during session admission on its first binding open.
    pub(crate) fn seed_startup_resources(
        &self,
        session: &crate::session::SessionInfo,
        cache: crate::settings::SettingsCache,
        snapshot: Arc<crate::settings::WorkspaceSettings>,
        selection: crate::settings::PortableSettings,
    ) {
        self.startup_resources
            .seed(session, cache, snapshot, selection);
    }

    /// Remove the captured resource selection when the root thread closes.
    pub(crate) fn clear_startup_resources(&self, identity: &ThreadIdentity) {
        self.startup_resources.clear(identity);
    }

    /// Verify that the initial native open and session admission share the captured settings.
    pub(crate) fn check_startup_resources(&self, identity: &ThreadIdentity) -> crate::error::Result<()> {
        self.startup_resources.check(identity, self.descriptor())
    }

    /// Advance the captured version when the expected default is saved.
    pub(crate) fn seed_startup_preference(
        &self,
        session: &crate::session::SessionInfo,
        choice: &crate::session::HarnessPreference,
    ) -> crate::error::Result<()> {
        self.startup_resources
            .seed_preference(session, choice, &self.root)
    }

    /// Apply settings to the current thread or defer them until it opens.
    pub(crate) async fn thread_configure(
        &self,
        identity: &ThreadIdentity,
        desired: ThreadConfiguration,
        selection: &crate::settings::PortableSettings,
        deadline: Option<tokio::time::Instant>,
    ) -> Result<ThreadSettings, ProviderError> {
        self.ensure_admission(ProviderOperation::ThreadConfigure)?;
        // Wait for this thread's operations only until the configuration deadline.
        let _admission = self
            .provider_shared_before(ProviderOperation::ThreadConfigure, deadline)
            .await?;
        let _thread_lock = self
            .lock_thread_exclusive(ProviderOperation::ThreadConfigure, identity, deadline)
            .await?;
        if self.closed.load(std::sync::atomic::Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::Rejected,
            ));
        }
        let thread = self.threads.lock().await.get(identity).cloned();
        let Some(thread) = thread else {
            return Ok(ThreadSettings::OnOpen);
        };
        if thread.closing.load(std::sync::atomic::Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::BindingClosed,
            ));
        }
        // Initialization reads committed settings; no native configuration exists to mutate yet.
        let Some(bound) = thread.open_binding.get() else {
            return Ok(ThreadSettings::OnOpen);
        };
        if bound.is_retiring() {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::BindingClosed,
            ));
        }
        SettingsChange::apply(self, identity, &thread, bound, desired, selection, deadline)
            .await
            .map(ThreadSettings::Applied)
    }

    /// Capture applied resources for settings confirmation and notice publication.
    pub(crate) async fn configuration_resources(
        &self,
        request: &provider::ProviderSessionSettings,
    ) -> crate::error::Result<ConfigurationResources> {
        // Exclude publication while a retained open transfers its resource snapshot.
        let immutable_admission = if self.retains_resource_snapshot() {
            Some(self.resource_admission.write().await)
        } else {
            None
        };
        self.ensure_admission(ProviderOperation::Inspect)?;
        let identity = request.thread().map_err(|error| {
            failure_with_source(
                ProviderOperation::Inspect,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        if immutable_admission.is_some()
            && let Some(thread) = self.threads.lock().await.get(&identity)
        {
            thread.ensure_resource_admission()?;
            let resources = thread
                .open_binding
                .get()
                .and_then(|bound| bound.resources.clone())
                .or_else(|| thread.open_operation.pending_resources());
            if let Some(resources) = resources {
                return Ok(ConfigurationResources::Immutable(resources));
            }
        }
        Ok(ConfigurationResources::Desired(
            self.desired_resources(request.into())?,
        ))
    }

    /// Commit a resource setting against the same binding admission that samples it on open.
    pub(crate) async fn commit_resource_settings<T>(
        &self,
        request: provider::ProviderSessionSettings,
        changes: &[forge_provider_api::capability::CapabilityId],
        commit: impl FnOnce() -> crate::error::Result<T>,
    ) -> crate::error::Result<T> {
        use forge_provider_api::capability::{ProviderFeature, UnsupportedCapabilityError};
        let _resource_edit = self.resource_admission.write().await;
        self.ensure_admission(ProviderOperation::Inspect)?;
        let identity = request.thread().map_err(|error| {
            failure_with_source(
                ProviderOperation::Inspect,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        let thread = self.threads.lock().await.get(&identity).cloned();
        if let Some(thread) = thread {
            thread.ensure_resource_admission()?;
            let capabilities = if thread.open_binding.get().is_some() {
                thread.observation
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .capabilities()
                    .cloned()
            } else if thread.open_operation.pending_resources().is_some() {
                // A native open outlives its waiter and retains the original settings.
                Some(forge_provider_api::CapabilityManifest::from_descriptor(
                    self.descriptor().clone(),
                ))
            } else {
                None
            };
            crate::error::ensure!(
                capabilities.is_none_or(|capabilities| {
                    changes
                        .iter()
                        .all(|capability| capabilities.supports(*capability))
                }),
                UnsupportedCapabilityError(ProviderFeature::ResourceSelection)
            );
        }
        commit()
    }

    /// Resolve a provider's requested resources without starting native work.
    fn desired_resources(
        &self,
        scope: provider::ResourceCatalogScope<'_>,
    ) -> crate::error::Result<Option<Arc<crate::settings::SessionResources>>> {
        self.descriptor()
            .capability
            .integration
            .native_resources
            .then(|| {
                crate::settings::SessionResources::load(
                    self.providers,
                    &self.root,
                    scope,
                    self.descriptor(),
                )
                .map(Arc::new)
            })
            .transpose()
    }

    /// Keep opening selections when the native binding has no live resource mutation.
    pub(super) fn retains_resource_snapshot(&self) -> bool {
        use forge_provider_api::capability::CapabilityId;
        let manifest =
            forge_provider_api::CapabilityManifest::from_descriptor(self.descriptor().clone());
        self.descriptor().capability.integration.native_resources
            && [CapabilityId::SkillMutation, CapabilityId::McpMutation]
                .into_iter()
                .all(|id| !manifest.supports(id))
    }
}

/// Describe where the requested settings take effect.
#[derive(Clone, Debug)]
pub(crate) enum ThreadSettings {
    /// Apply committed settings when the native thread opens.
    OnOpen,
    /// Apply to a live binding after its configuration events reach the session.
    Applied(SettingsChange),
}

/// Identify which resource selection belongs to a settings application.
pub(crate) enum ConfigurationResources {
    /// The native open retained this exact selection and cannot change it.
    Immutable(Arc<crate::settings::SessionResources>),
    /// A mutable or unopened provider uses the requested configuration.
    Desired(Option<Arc<crate::settings::SessionResources>>),
}

/// Prove ordered configuration without retaining native resources or extending a binding's lifetime.
#[derive(Clone, Debug)]
pub(crate) struct SettingsChange {
    operation: OperationId,
    identity: ThreadIdentity,
    binding: BindingId,
    before_history: Option<ProviderSessionId>,
    after_history: Option<ProviderSessionId>,
    watermark: forge_provider_api::EventSequence,
    thread: Weak<ProviderThread>,
    provider_closed: Weak<std::sync::atomic::AtomicBool>,
}

impl SettingsChange {
    /// Configure the open binding and wait for the session to consume its events.
    pub(super) async fn apply(
        provider: &Provider,
        identity: &ThreadIdentity,
        thread: &Arc<ProviderThread>,
        bound: &NativeBinding,
        desired: ThreadConfiguration,
        selection: &crate::settings::PortableSettings,
        deadline: Option<tokio::time::Instant>,
    ) -> Result<Self, ProviderError> {
        let operation = OperationControl::fresh(ProviderOperation::ThreadConfigure)?;
        let context = match deadline {
            Some(deadline) => operation.context().bounded_by(deadline),
            None => operation.context(),
        };
        context.check_admission(ProviderOperation::ThreadConfigure)?;
        let before_history = begin_configuration(thread, bound, context.id())?;
        let resources =
            configuration_resources(provider, identity, bound, &desired.workspace, selection)?;
        let configuration = SessionConfiguration {
            model: desired.model,
            access: desired.access,
            approval: desired.approval,
            resources: resources.selection(),
        };
        let configured =
            configure_native(provider, identity, thread, bound, &context, configuration).await?;
        provider.wait_watermark(identity, configured.watermark).await?;
        let after_history = publish_configuration(identity, thread, bound, &configured, &resources)?;
        let change = Self {
            operation: context.id().clone(),
            identity: identity.clone(),
            binding: bound.binding.id.clone(),
            before_history,
            after_history,
            watermark: configured.watermark,
            thread: Arc::downgrade(thread),
            provider_closed: Arc::downgrade(&provider.closed),
        };
        change.validate(identity)?;
        Ok(change)
    }

    /// Get the native history ID the session saw before configuration.
    pub(crate) fn before_history(&self) -> Option<&ProviderSessionId> {
        self.before_history.as_ref()
    }

    /// Get native history consumed through this operation's configuration watermark.
    pub(crate) fn after_history(&self) -> Option<&ProviderSessionId> {
        self.after_history.as_ref()
    }

    /// Get the binding's current provider history, including changes after these settings.
    pub(crate) fn current_history(
        &self,
        identity: &ThreadIdentity,
    ) -> Result<Option<ProviderSessionId>, ProviderError> {
        self.read_history(identity, |_, history| Ok(history.cloned()))
    }

    /// Reject a replaced binding, later configuration, or superseding history change.
    pub(crate) fn validate(&self, identity: &ThreadIdentity) -> Result<(), ProviderError> {
        self.read_history(identity, |state, history| {
            if !state.configuration_consumed(&self.operation, self.watermark)
                || history != self.after_history.as_ref()
            {
                return Err(failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderErrorKind::HistoryConflict,
                ));
            }
            Ok(())
        })
    }

    fn read_history<T>(
        &self,
        identity: &ThreadIdentity,
        read: impl FnOnce(
            &ObservationState,
            Option<&ProviderSessionId>,
        ) -> Result<T, ProviderError>,
    ) -> Result<T, ProviderError> {
        let thread = self.live_thread(identity)?;
        let bound = thread
            .open_binding
            .get()
            .expect("validated binding initialization cannot be removed");
        let state = thread.observation.lock().map_err(|_| {
            failure_with_source(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::Runtime,
                ProviderLockError("provider observation"),
            )
        })?;
        if state.is_closed() {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::BindingClosed,
            ));
        }
        let history = bound.history(&state);
        read(&state, history)
    }

    /// Check the original thread and binding using weak references.
    fn live_thread(&self, identity: &ThreadIdentity) -> Result<Arc<ProviderThread>, ProviderError> {
        if identity != &self.identity {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::WrongInvocation,
            ));
        }
        let closed = || {
            failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::BindingClosed,
            )
        };
        let provider_closed = self.provider_closed.upgrade().ok_or_else(closed)?;
        let thread = self.thread.upgrade().ok_or_else(closed)?;
        let bound = thread.open_binding.get().ok_or_else(closed)?;
        if provider_closed.load(Ordering::Acquire)
            || thread.closing.load(Ordering::Acquire)
            || bound.is_retiring()
        {
            return Err(closed());
        }
        if bound.binding.id != self.binding {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::WrongInvocation,
            ));
        }
        Ok(thread)
    }
}

/// Retain the settings to apply to an existing provider thread.
pub(crate) struct ThreadConfiguration {
    pub(crate) workspace: String,
    pub(crate) model: forge_provider_api::ModelSelection,
    pub(crate) access: crate::session::AccessPolicy,
    pub(crate) approval: crate::session::ApprovalMode,
}

impl From<&crate::session::SessionInfo> for ThreadConfiguration {
    fn from(session: &crate::session::SessionInfo) -> Self {
        Self {
            workspace: session.workspace.clone(),
            model: provider::request::model_selection(
                &session.model,
                &session.effort,
                session.context_window.as_deref(),
                session.service_tier,
            ),
            access: session.access.clone(),
            approval: session.approval_mode,
        }
    }
}

/// Keep the settings snapshot captured for initial native resource selection.
#[derive(Default)]
pub(super) struct StartupResources {
    settings: std::sync::Mutex<HashMap<String, StartupResourceSettings>>,
}

impl StartupResources {
    /// Reuse the configuration already read during session admission on its first binding open.
    pub(super) fn seed(
        &self,
        session: &crate::session::SessionInfo,
        cache: crate::settings::SettingsCache,
        snapshot: Arc<crate::settings::WorkspaceSettings>,
        selection: crate::settings::PortableSettings,
    ) {
        self.settings
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .insert(
                session.id.clone(),
                StartupResourceSettings {
                    workspace: session.workspace.clone(),
                    cache,
                    snapshot,
                    selection,
                },
            );
    }

    /// Remove the captured settings when the root thread closes.
    pub(super) fn clear(&self, identity: &ThreadIdentity) {
        if identity.is_root() {
            self.settings
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .remove(identity.session_id().as_str());
        }
    }

    /// The session state's resolved settings and the native resource open share this
    /// captured version through the final startup admission boundary.
    pub(super) fn check(
        &self,
        identity: &ThreadIdentity,
        descriptor: &ProviderDescriptor,
    ) -> crate::error::Result<()> {
        let startup = self.settings
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get(identity.session_id().as_str())
            .cloned();
        if let Some(startup) = startup {
            crate::error::ensure!(
                startup.cache.current(
                    &startup.workspace,
                    descriptor.kind.as_str(),
                    &startup.snapshot,
                )?,
                "startup settings changed; reopen this session to apply the current settings"
            );
        }
        Ok(())
    }

    /// Advance the captured version when the expected default is saved.
    pub(super) fn seed_preference(
        &self,
        session: &crate::session::SessionInfo,
        choice: &crate::session::HarnessPreference,
        root: &Path,
    ) -> crate::error::Result<()> {
        let mut startup = self.settings
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(startup) = startup.get_mut(&session.id) {
            startup.snapshot = startup.cache.seed_preference(
                root,
                &session.workspace,
                &session.provider,
                &startup.snapshot,
                choice,
            )?;
        } else {
            crate::history::preferences::seed_preference(
                root,
                &session.workspace,
                &session.provider,
                choice,
            )?;
        }
        Ok(())
    }

    /// Load the captured resource selection for the first native open.
    pub(super) fn initial(
        &self,
        provider: &Provider,
        scope: provider::ResourceCatalogScope<'_>,
    ) -> crate::error::Result<Option<Arc<crate::settings::SessionResources>>> {
        let descriptor = provider.descriptor();
        if !descriptor.capability.integration.native_resources {
            return Ok(None);
        }
        let startup = self.settings
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get(scope.session_id)
            .cloned()
            .filter(|settings| settings.workspace == scope.workspace);
        if let Some(startup) = startup {
            crate::error::ensure!(
                startup.cache.current(
                    scope.workspace,
                    descriptor.kind.as_str(),
                    &startup.snapshot,
                )?,
                "startup settings changed before native resource preparation"
            );
            return Ok(Some(Arc::new(
                crate::settings::SessionResources::from_workspace(
                    provider.providers,
                    scope.workspace,
                    descriptor,
                    &startup.snapshot,
                    &startup.selection,
                )?,
            )));
        }
        provider.desired_resources(scope)
    }
}

#[derive(Clone)]
struct StartupResourceSettings {
    workspace: String,
    cache: crate::settings::SettingsCache,
    snapshot: Arc<crate::settings::WorkspaceSettings>,
    selection: crate::settings::PortableSettings,
}

fn begin_configuration(
    thread: &ProviderThread,
    bound: &NativeBinding,
    operation: &OperationId,
) -> Result<Option<ProviderSessionId>, ProviderError> {
    let mut state = thread.observation.lock().map_err(|_| {
        failure_with_source(
            ProviderOperation::ThreadConfigure,
            ProviderErrorKind::Runtime,
            ProviderLockError("provider observation"),
        )
    })?;
    if state.is_closed() {
        return Err(failure(
            ProviderOperation::ThreadConfigure,
            ProviderErrorKind::BindingClosed,
        ));
    }
    state.begin_configuration(operation.clone());
    Ok(bound.history(&state).cloned())
}

fn configuration_resources(
    provider: &Provider,
    identity: &ThreadIdentity,
    bound: &NativeBinding,
    workspace: &str,
    selection: &crate::settings::PortableSettings,
) -> Result<Arc<crate::settings::SessionResources>, ProviderError> {
    if let Some(resources) = &bound.resources {
        return Ok(resources.clone());
    }
    let descriptor = provider.descriptor();
    if !descriptor.capability.integration.native_resources {
        return Ok(Arc::default());
    }
    crate::settings::SessionResources::load_with_selection(
        provider.providers,
        &provider.root,
        provider::ResourceCatalogScope {
            workspace,
            session_id: identity.session_id().as_str(),
        },
        descriptor,
        Some(selection),
    )
    .map(Arc::new)
    .map_err(|error| {
        failure_with_source(
            ProviderOperation::ThreadConfigure,
            ProviderErrorKind::Rejected,
            error,
        )
    })
}

async fn configure_native(
    provider: &Provider,
    identity: &ThreadIdentity,
    thread: &ProviderThread,
    bound: &NativeBinding,
    context: &OperationContext,
    configuration: SessionConfiguration,
) -> Result<ConfiguredSession, ProviderError> {
    let result = provider::operation::observe(
        &provider.operations,
        ProviderOperation::ThreadConfigure,
        context,
        EventScope::Binding {
            thread_id: forge_provider_api::ThreadId::from(identity.clone()),
        },
        Some(bound.binding.id.clone()),
        provider.binding_collection
            .session(&bound.binding.id)
            .thread_configure(context.clone(), configuration),
    )
    .await;
    if let Err(error) = &result
        && error.primary_failure().is_some_and(|failure| {
            failure.kind() == ProviderErrorKind::Persistence
                && failure.disposition() == forge_provider_api::FailureDisposition::Invalidated
        })
    {
        thread.closing.store(true, Ordering::Release);
        bound.mark_retiring();
        for invocation in thread.invocations.lock().await.values() {
            invocation.cancel();
        }
    }
    result
}

fn publish_configuration(
    identity: &ThreadIdentity,
    thread: &ProviderThread,
    bound: &NativeBinding,
    configured: &ConfiguredSession,
    resources: &crate::settings::SessionResources,
) -> Result<Option<ProviderSessionId>, ProviderError> {
    let history = {
        let mut state = thread
            .observation
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        state.update_capabilities(configured.capabilities.clone());
        bound.history(&state).cloned()
    };
    thread.sender
        .send(Ok(QueueItem::Event(provider::HarnessEvent::Host {
            scope: EventScope::Binding {
                thread_id: forge_provider_api::ThreadId::from(identity.clone()),
            },
            event: provider::HostEvent::CapabilitiesNegotiated {
                binding_id: bound.binding.id.clone(),
                manifest: configured.capabilities.clone(),
                history: None,
                skill_overrides: resources.skill_overrides.clone(),
            },
        })))
        .map_err(|error| {
            failure_with_source(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::Transport,
                error,
            )
        })?;
    Ok(history)
}
