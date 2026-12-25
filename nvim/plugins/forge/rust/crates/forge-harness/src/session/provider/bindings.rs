use super::ProviderLockError;
use crate::session::provider::ThreadScope;
use std::collections::HashMap;
use std::path::Path;
use std::sync::Arc;

use crate::session::provider::ThreadIdentity;
use forge_provider_api::{
    BindingId, ProviderError,
    error::{ProviderOperationError, ProviderErrorKind, ProviderOperation},
    events::EventSendError,
    session::{HostToolEndpoint, ResourceLease, SessionMode, SessionRequest},
};
use tokio::sync::{Mutex, OnceCell, watch};

use crate::session::tools::mcp_endpoint::BindingTools;
use crate::session::tools::mcp_server::McpServer;

use super::{
    ProviderInput, ProviderRequest,
    approval::Approvals,
    operation::{OperationControl, trace},
};

use super::lifecycle_error::combine_cleanup_errors;
mod binding_progress;
use binding_progress::BindingProgress;
mod configuration;
pub(crate) use configuration::{
    ConfigurationResources, SettingsChange, ThreadConfiguration, ThreadSettings,
};
mod event_reader;
pub(super) use event_reader::StopReading;
use event_reader::ThreadEvents;
mod fork_open;
mod history_operation;
mod input;
mod interrupt;
mod native_binding;
use native_binding::NativeBinding;
mod native_read;
pub(super) mod recovery;

#[cfg(test)]
pub(super) mod tests;

use super::events::QueueItem;
use forge_provider_bindings::binding::BindingCollection;
use forge_provider_bindings::ownership::NativeBindingStatus;
use forge_provider_bindings::binding_events::binding_metadata;

/// Connect one provider to its open threads, callbacks and native event streams.
pub struct Provider {
    providers: forge_provider_api::registry::ProviderCatalog,
    startup_resources: configuration::StartupResources,
    utility: super::text_generation::TextGenerationJobs,
    history_operations: history_operation::HistoryOperations,
    fork_routes: fork_open::ForkRoutes,
    permissions: Arc<Approvals>,
    operations: Arc<crate::session::provider::operation::OperationRegistry>,
    root: std::path::PathBuf,
    threads: Mutex<HashMap<ThreadIdentity, Arc<ProviderThread>>>,
    binding_collection: Arc<BindingCollection>,
    /// All operations take this gate shared while setting up local thread state.
    /// Only shutdown takes it exclusively, after interrupting native waits.
    /// This keeps one session's slow provider call from blocking another session.
    admission: tokio::sync::RwLock<()>,
    resource_admission: tokio::sync::RwLock<()>,
    closed: Arc<std::sync::atomic::AtomicBool>,
}

struct ProviderThread {
    process_scope: Option<Arc<super::process_scope::ProcessScope>>,
    open_binding: OnceCell<NativeBinding>,
    endpoint: OnceCell<BindingEndpoint>,
    open_operation: super::session_opening::SessionOpening,
    /// Serialize turn submission and fork adoption for this thread.
    send_lock: Mutex<()>,
    closing: std::sync::atomic::AtomicBool,
    event_progress: Arc<BindingProgress>,
    /// Whether the session deliberately stopped reading from this thread.
    reader_stopped: Arc<std::sync::atomic::AtomicBool>,
    readers: std::sync::Mutex<usize>,
    receiver: Mutex<Option<ThreadEvents>>,
    invocations:
        Mutex<HashMap<forge_provider_api::TurnId, Arc<super::host_invocation::HostInvocation>>>,
    /// Context sections already accepted by the native thread.
    accepted_context: std::sync::Mutex<super::accepted_context::AcceptedContext>,
}

impl ProviderThread {
    /// Reject a settings operation while the thread's binding is closing.
    fn ensure_resource_admission(&self) -> Result<(), ProviderError> {
        use std::sync::atomic::Ordering;
        if self.closing.load(Ordering::Acquire)
            || self
                .open_binding
                .get()
                .is_some_and(NativeBinding::is_retiring)
        {
            return Err(failure(
                ProviderOperation::Inspect,
                ProviderErrorKind::BindingClosed,
            ));
        }
        Ok(())
    }

    /// Forget delivered context after a history change that may have removed it.
    fn clear_context(&self) {
        self.accepted_context
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clear();
    }
}

struct BindingEndpoint {
    server: McpServer,
    tools: Arc<BindingTools>,
}

struct NativeProcessLease(Arc<dyn forge_process::process::ProcessOwner>);

impl ResourceLease for NativeProcessLease {
    /// Attach native processes to the session's process scope.
    fn process_owner(&self) -> Option<Arc<dyn forge_process::process::ProcessOwner>> {
        Some(self.0.clone())
    }
}

impl Provider {
    /// Borrow the selected provider's baseline identity and registry capabilities.
    pub fn descriptor(&self) -> &forge_provider_api::ProviderDescriptor {
        self.binding_collection.lease().registered().descriptor()
    }

    /// Adapt deterministic provider controls without exposing any native protocol.
    pub(crate) fn mock_response_control(
        &self,
    ) -> Option<super::mock_response::MockResponseControl> {
        self.binding_collection
            .lease()
            .registered()
            .test_control()
            .cloned()
            .map(super::mock_response::MockResponseControl::new)
    }

    /// Acquire a native instance with callbacks and session routing scoped to this bridge.
    pub(crate) fn acquire(
        instances: &forge_provider_api::registry::ProviderInstanceRegistry,
        purpose: forge_provider_api::registry::ProviderPurpose,
        launch: forge_provider_api::ProviderLaunch,
        permissions: Arc<Approvals>,
        root: std::path::PathBuf,
        workspace: &Path,
    ) -> Result<Arc<Self>, ProviderError> {
        let canonical_root = dunce::canonicalize(&root).unwrap_or_else(|_| root.clone());
        let canonical_workspace =
            dunce::canonicalize(workspace).unwrap_or_else(|_| workspace.to_owned());
        let scope_root = canonical_root.clone();
        let instance = instances
            .with_process_scope(move || super::process_scope::ProcessScope::new(&scope_root))
            .acquire(
                launch,
                crate::history::state::directory(&canonical_root),
                &canonical_workspace,
                purpose,
            )?;
        Ok(Arc::new(Self::from_lease(
            instances.catalog(),
            instance,
            permissions,
            root,
        )))
    }

    /// Create a provider with fresh thread state after the registry selects a replacement.
    pub(crate) fn replacement(
        &self,
        instances: &forge_provider_api::registry::ProviderInstanceRegistry,
        launch: forge_provider_api::ProviderLaunch,
        workspace: &Path,
    ) -> Result<Arc<Self>, ProviderError> {
        let root = dunce::canonicalize(&self.root).unwrap_or_else(|_| self.root.clone());
        let workspace = dunce::canonicalize(workspace).unwrap_or_else(|_| workspace.to_owned());
        let scope_root = root.clone();
        let lease = instances
            .with_process_scope(move || super::process_scope::ProcessScope::new(&scope_root))
            .replacement(
                self.binding_collection.lease(),
                launch,
                crate::history::state::directory(&root),
                &workspace,
            )?;
        Ok(Arc::new(Self::from_lease(
            self.providers,
            lease,
            self.permissions.clone(),
            self.root.clone(),
        )))
    }

    /// Open or resume native history without creating an exchange.
    pub async fn thread_open(
        &self,
        request: ProviderRequest,
    ) -> Result<Option<forge_provider_api::ProviderSessionId>, ProviderError> {
        let identity = request.thread().map_err(|error| {
            failure_with_source(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        // An open holds the provider gate through native initialization; shutdown cancels the
        // pending open before it waits for the gate.
        let _admission = self.provider_shared().await;
        let _thread_lock = self.lock_thread_shared(&identity).await;
        self.admit_binding_open(&identity)?;
        let thread = self.thread(identity.clone()).await;
        let bound = self.open_binding(&identity, &thread, &request, &request.access).await?;
        Ok(bound.binding.provider_session_id.clone())
    }

    /// Report a conversation-owned open that has entered the adapter.
    pub(crate) async fn opening_pending(&self, identity: &ThreadIdentity) -> bool {
        self.threads
            .lock()
            .await
            .get(identity)
            .is_some_and(|thread| thread.open_operation.pending_id().is_some())
    }

    /// Forward a title while this binding still matches the requested thread.
    pub(crate) fn thread_rename(&self, identity: &ThreadIdentity, binding: &BindingId, name: &str) {
        if matches!(
            self.binding_source_status(binding, identity, None),
            Ok(NativeBindingStatus::Active)
        ) {
            tracing::trace!(
                event_name = "adapter.notification",
                direction = "outgoing",
                provider = self.descriptor().kind.as_str(),
                session_id = identity.session_id().as_str(),
                binding_id = binding.as_str(),
                method = "thread_rename",
            );
            self.binding_collection.session(binding).thread_rename(name);
        }
    }

    /// Run bounded isolated generation through the shared retained utility lifecycle.
    pub(crate) async fn generate_text(
        &self,
        workspace: String,
        purpose: super::TextGeneration,
        selection: forge_provider_api::ModelSelection,
        history: &str,
    ) -> Result<String, ProviderError> {
        self.ensure_admission(ProviderOperation::ThreadOpen)?;
        let manifest = forge_provider_api::capability::CapabilityManifest::from_descriptor(
            self.descriptor().clone(),
        );
        let request = Self::generation_request(
            &manifest,
            workspace,
            purpose,
            selection,
            purpose.input(history),
        )?;
        self.utility
            .generate(
                self.binding_collection.lease().clone(),
                self.generation_access(),
                request,
                None,
            )
            .await
    }

    /// Prepare a temporary conversation owned by the repository generation runtime.
    pub(crate) fn prepare_text_generation(
        &self,
        workspace: String,
        purpose: super::TextGeneration,
        selection: forge_provider_api::ModelSelection,
    ) -> Result<super::text_generation::PreparedGeneration, ProviderError> {
        self.ensure_admission(ProviderOperation::ThreadOpen)?;
        let manifest = forge_provider_api::capability::CapabilityManifest::from_descriptor(
            self.descriptor().clone(),
        );
        let request =
            Self::generation_request(&manifest, workspace, purpose, selection, String::new())?;
        self.utility.prepare(
            self.binding_collection.lease().clone(),
            self.generation_access(),
            request,
            true,
        )
    }

    /// Check whether the registry has revoked native admission.
    pub(crate) fn session_lost(&self) -> bool {
        self.binding_collection.lease().invalidated()
    }

    /// Join disposal of the pinned generation without initiating another shutdown.
    pub(crate) async fn await_disposal(&self) -> Result<(), ProviderError> {
        self.binding_collection.lease().confirm_recovery().await?;
        self.binding_collection.confirm_collection();
        Ok(())
    }

    /// Keep existing bindings while excluding new opens on an unhealthy instance.
    pub(crate) fn accepts_new_bindings(&self) -> bool {
        self.binding_collection.lease().healthy()
    }

    /// Join the retiring binding's relay after the registry stops native events.
    /// The session must keep reading events while the relay drains.
    pub(super) async fn join_lost_event_reader(
        &self,
        identity: &ThreadIdentity,
    ) -> Result<(), ProviderError> {
        let thread = self.threads.lock().await.get(identity).cloned();
        self.await_disposal().await?;
        let Some(bound) = thread.as_ref().and_then(|thread| thread.open_binding.get()) else {
            return Ok(());
        };
        bound.collect_lost_relay().await
    }

    /// Validate exact original provenance before applying mutable native session metadata.
    pub(crate) fn binding_source_status(
        &self,
        binding: &BindingId,
        identity: &ThreadIdentity,
        thread: Option<&forge_provider_api::ThreadId>,
    ) -> Result<NativeBindingStatus, ProviderError> {
        self.binding_collection
            .binding_source_status(binding, identity, thread)
    }

    /// Resolve events only to an exact previously registered native child scope.
    pub(crate) fn child_scope(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<super::ChildAgentBinding, ProviderError> {
        self.binding_collection.child_scope(scope)
    }

    #[cfg(test)]
    pub(super) fn new(
        providers: forge_provider_api::registry::ProviderCatalog,
        registration: forge_provider_api::registry::RegisteredProvider,
        permissions: Arc<Approvals>,
        root: std::path::PathBuf,
    ) -> Self {
        Self::from_lease(
            providers,
            forge_provider_api::registry::ProviderLease::dedicated(registration),
            permissions,
            root,
        )
    }

    fn from_lease(
        providers: forge_provider_api::registry::ProviderCatalog,
        instance: forge_provider_api::registry::ProviderLease,
        permissions: Arc<Approvals>,
        root: std::path::PathBuf,
    ) -> Self {
        let closed = Arc::new(std::sync::atomic::AtomicBool::new(false));
        let binding_collection = Arc::new(BindingCollection::new(instance, closed.clone()));
        Self {
            providers,
            startup_resources: Default::default(),
            utility: Default::default(),
            history_operations: Default::default(),
            fork_routes: Default::default(),
            permissions,
            operations: Default::default(),
            root,
            threads: Mutex::new(HashMap::new()),
            binding_collection,
            admission: tokio::sync::RwLock::new(()),
            resource_admission: tokio::sync::RwLock::new(()),
            closed,
        }
    }

    /// Check whether this thread can open a native binding.
    fn admit_binding_open(&self, identity: &ThreadIdentity) -> Result<(), ProviderError> {
        self.ensure_admission(ProviderOperation::ThreadOpen)?;
        if !identity.is_root() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Rejected,
            ));
        }
        self.check_startup_resources(identity).map_err(|error| {
            failure_with_source(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Persistence,
                error,
            )
        })
    }

    /// Verify that the initial native open and session admission share the captured settings.
    pub(crate) fn check_startup_resources(&self, identity: &ThreadIdentity) -> crate::error::Result<()> {
        self.startup_resources.check(identity, self.descriptor())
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

    /// Initialize while the caller holds shared provider and thread locks.
    async fn open_binding<'binding>(
        &self,
        identity: &ThreadIdentity,
        thread: &'binding Arc<ProviderThread>,
        request: &ProviderRequest,
        access: &crate::session::AccessPolicy,
    ) -> Result<&'binding NativeBinding, ProviderError> {
        if thread.closing.load(std::sync::atomic::Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::BindingClosed,
            ));
        }
        // Keep the selection and its published binding on one side of a settings commit.
        let _resource_open = if thread.open_binding.get().is_none() {
            Some(self.resource_admission.read().await)
        } else {
            None
        };
        let binding = thread
            .open_binding
            .get_or_try_init(|| async {
                if self.closed.load(std::sync::atomic::Ordering::Acquire)
                    || thread.closing.load(std::sync::atomic::Ordering::Acquire)
                {
                    thread.event_progress.changed.notify_waiters();
                    thread.open_operation.cancel();
                }
                let (opening_request, resources) =
                    self.prepare_binding_open(identity, thread, request, access).await?;
                let (opened, resources) = thread
                    .open_operation
                    .open(
                        &self.operations,
                        opening_request,
                        resources,
                        self.binding_collection.clone(),
                    )
                    .await?;
                Ok::<_, ProviderError>(NativeBinding::install(
                    self,
                    identity,
                    thread,
                    opened,
                    Some(resources),
                ))
            })
            .await?;
        self.ensure_admission(ProviderOperation::ThreadOpen)?;
        if self.binding_collection.ambiguous(&binding.binding.id) {
            return Err(ProviderError::Execution(
                forge_provider_api::ExecutionError::ownership_conflict(),
            ));
        }
        let moved = request.input.turn().notices().iter().any(|notice| {
            matches!(
                notice,
                forge_provider_api::forge::Notice::WorkspaceChanged { .. }
            )
        });
        if binding.binding.thread_id != identity.thread_id()
            || (moved
                && request.provider_session_id.is_some()
                && binding.binding.provider_session_id != request.provider_session_id)
        {
            binding.mark_retiring();
            return Err(ProviderOperationError::new(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::WrongInvocation,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::ReadingResult,
                forge_provider_api::FailureDisposition::Invalidated,
            )
            .into());
        }
        if thread.event_progress.sender.is_closed() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Transport,
            ));
        }
        if binding.is_retiring() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::BindingClosed,
            ));
        }
        Ok(binding)
    }

    /// Prepare the same tools, permissions and process ownership for opened and forked bindings.
    async fn prepare_binding_open(
        &self,
        identity: &ThreadIdentity,
        thread: &Arc<ProviderThread>,
        request: &ProviderRequest,
        access: &crate::session::AccessPolicy,
    ) -> Result<(SessionRequest, Arc<crate::settings::SessionResources>), ProviderError> {
        let descriptor = self.descriptor();
        let scope: super::ResourceCatalogScope<'_> = request.into();
        // Background generation is tool-free, so it selects no skills or MCP servers; an
        // empty selection excludes inherited resources rather than restoring defaults.
        let resources = match thread.open_operation.pending_resources() {
            Some(resources) => resources,
            None if request.mode == super::PromptMode::Background => Arc::default(),
            None => self
                .startup_resources
                .initial(self, scope)
                .map_err(|error| match error.into_kind() {
                    crate::error::HarnessError::ProviderError(error) => *error,
                    _ => failure(ProviderOperation::ThreadOpen, ProviderErrorKind::Rejected),
                })?
                .unwrap_or_default(),
        };
        let tools = if request.mode == super::PromptMode::Background {
            Vec::new()
        } else {
            forge_tools::Catalog.registration_definitions(identity.is_root())
        };
        let tool_endpoint = if descriptor.capability.integration.host_tool_endpoint
            && request.mode != super::PromptMode::Background
        {
            let endpoint = thread
                .endpoint
                .get_or_try_init(|| async {
                    let tools = Arc::new(BindingTools::new(
                        tools.clone(),
                        descriptor.capability.integration.compact_tool_definitions,
                    ));
                    let server = McpServer::start(tools.clone())
                        .await
                        .map_err(|error| {
                            ProviderError::from_failure(
                                ProviderOperationError::new(
                                    ProviderOperation::ThreadOpen,
                                    ProviderErrorKind::Runtime,
                                ),
                                Some(format!(
                                    "Could not open the local Forge tool endpoint. {error}"
                                )),
                            )
                        })?;
                    Ok::<_, ProviderError>(BindingEndpoint { server, tools })
                })
                .await?;
            Some(HostToolEndpoint {
                url: endpoint.server.url.clone(),
                headers: Default::default(),
            })
        } else {
            None
        };
        // Adapters retain open-time instructions for every later turn, so they hold only
        // static text. Each turn's purpose, task contract, and settings travel as tracked
        // context sections that the binding selects for each prompt.
        let system_instructions =
            request.open_instructions(descriptor.capability.integration.context_channel);
        let opening_request = SessionRequest {
            thread_id: identity.thread_id(),
            mode: if request.mode == super::PromptMode::Background {
                SessionMode::Background
            } else {
                SessionMode::Interactive
            },
            workspace: request.workspace.clone(),
            history: forge_provider_api::SessionHistory::Durable {
                resume: request.provider_session_id.clone(),
            },
            configuration: forge_provider_api::SessionConfiguration {
                model: request.model_selection(),
                access: access.clone(),
                approval: request.approval_mode,
                resources: resources.selection(),
            },
            resource_lease: thread.process_scope.as_ref()
                .map(|scope| scope.clone() as Arc<dyn forge_process::process::ProcessOwner>)
                .map(|process_owner| {
                    Arc::new(NativeProcessLease(process_owner)) as Arc<dyn ResourceLease>
                }),
            tools,
            tool_endpoint,
            system_instructions,
        };
        Ok((opening_request, resources))
    }

    /// Open the event queue before the provider starts sending native events.
    async fn thread(&self, identity: ThreadIdentity) -> Arc<ProviderThread> {
        self.threads
            .lock()
            .await
            .entry(identity.clone())
            .or_insert_with(|| {
                self.binding_collection.begin_owner(&identity);
                let (sender, stream) = super::events::event_stream();
                let reader_stopped = Arc::new(std::sync::atomic::AtomicBool::new(false));
                Arc::new(ProviderThread {
                    process_scope: identity.is_root().then(|| {
                        let scope = Arc::new(super::process_scope::ProcessScope::new(&self.root));
                        self.binding_collection
                            .lease()
                            .register_processes(scope.clone());
                        scope
                    }),
                    open_binding: OnceCell::new(),
                    endpoint: OnceCell::new(),
                    open_operation: Default::default(),
                    event_progress: Arc::new(BindingProgress::new(sender)),
                    reader_stopped: reader_stopped.clone(),
                    send_lock: Mutex::new(()),
                    closing: std::sync::atomic::AtomicBool::new(false),
                    receiver: Mutex::new(Some(ThreadEvents {
                        binding_loss: self.binding_collection.lease().invalidation(),
                        stream,
                        stop: StopReading(reader_stopped),
                    })),
                    invocations: Mutex::new(HashMap::new()),
                    accepted_context: std::sync::Mutex::new(
                        super::accepted_context::AcceptedContext::new(),
                    ),
                    readers: Default::default(),
                })
            })
            .clone()
    }

    /// Reject new work once provider shutdown begins.
    fn ensure_admission(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        if self.binding_collection.lease().invalidated()
            || self.closed.load(std::sync::atomic::Ordering::Acquire)
        {
            return Err(
                ProviderOperationError::new(operation, ProviderErrorKind::BindingClosed)
                    .at_phase(
                        forge_provider_api::ProviderPhase::Admission,
                        forge_provider_api::FailureDisposition::Invalidated,
                    )
                    .into(),
            );
        }
        Ok(())
    }

    /// Enter the provider gate shared, which only shutdown excludes.
    async fn provider_shared(&self) -> tokio::sync::RwLockReadGuard<'_, ()> {
        self.admission.read().await
    }

    /// Enter the provider gate shared unless `deadline` passes first.
    ///
    /// Expiry drops the queued request, so a caller that has already timed out never keeps
    /// waiting in the lock's queue.
    async fn provider_shared_before(
        &self,
        operation: ProviderOperation,
        deadline: Option<tokio::time::Instant>,
    ) -> Result<tokio::sync::RwLockReadGuard<'_, ()>, ProviderError> {
        self.admit_before(operation, deadline, self.admission.read())
            .await
    }

    /// Lock the thread for shared access after acquiring the provider gate.
    async fn lock_thread_shared(&self, identity: &ThreadIdentity) -> tokio::sync::OwnedRwLockReadGuard<()> {
        self.binding_collection.owner_lock(identity).read_owned().await
    }

    /// Lock the thread for exclusive access before `deadline`.
    ///
    /// The caller must already hold the provider gate shared. Expiry drops the queued request.
    async fn lock_thread_exclusive(
        &self,
        operation: ProviderOperation,
        identity: &ThreadIdentity,
        deadline: Option<tokio::time::Instant>,
    ) -> Result<tokio::sync::OwnedRwLockWriteGuard<()>, ProviderError> {
        self.admit_before(
            operation,
            deadline,
            self.binding_collection.owner_lock(identity).write_owned(),
        )
        .await
    }

    /// Await one admission lock, bounded by `deadline`, and report a long or expired wait.
    async fn admit_before<G>(
        &self,
        operation: ProviderOperation,
        deadline: Option<tokio::time::Instant>,
        acquire: impl std::future::Future<Output = G>,
    ) -> Result<G, ProviderError> {
        let acquired = match deadline {
            Some(deadline) => tokio::time::timeout_at(deadline, acquire).await.ok(),
            None => Some(acquire.await),
        };
        acquired.ok_or_else(|| {
            forge_provider_api::OperationInterruption::DeadlineElapsed.failure(
                operation,
                forge_provider_api::ProviderPhase::Admission,
                forge_provider_api::FailureDisposition::Unchanged,
            )
        })
    }

    fn generation_access(&self) -> forge_provider_api::access::AccessPolicy {
        self.descriptor()
            .capability
            .resolve_access(forge_provider_api::access::AccessPolicy {
                write_access: forge_provider_api::access::WriteScope::Off,
                ..Default::default()
            })
    }

    fn generation_request(
        manifest: &forge_provider_api::capability::CapabilityManifest,
        workspace: String,
        purpose: super::TextGeneration,
        selection: forge_provider_api::ModelSelection,
        input: String,
    ) -> Result<forge_provider_api::TextGenerationRequest, ProviderError> {
        if !manifest.supports(forge_provider_api::capability::CapabilityId::IsolatedGeneration) {
            return Err(forge_provider_api::capability::UnsupportedCapabilityError(
                forge_provider_api::capability::ProviderFeature::TextGeneration,
            )
            .into());
        }
        let tier_supported = match selection.service_tier {
            forge_provider_api::ServiceTier::Standard => true,
            forge_provider_api::ServiceTier::Fast => {
                manifest.supports(forge_provider_api::capability::CapabilityId::FastMode)
            }
            forge_provider_api::ServiceTier::Ultrafast => {
                manifest.supports(forge_provider_api::capability::CapabilityId::UltrafastMode)
            }
        };
        if !tier_supported {
            return Err(forge_provider_api::capability::UnsupportedCapabilityError(
                forge_provider_api::capability::ProviderFeature::ServiceTier,
            )
            .into());
        }
        Ok(forge_provider_api::TextGenerationRequest {
            workspace,
            model: selection.model.unwrap_or_else(|| "default".to_owned()),
            reasoning: selection.reasoning,
            service_tier: selection.service_tier,
            instructions: purpose.instructions().to_owned(),
            input,
            validator: Arc::new(purpose),
        })
    }
}

fn process_scope_failure(error: std::io::Error) -> ProviderError {
    super::lifecycle_error::classify(ProviderOperation::ThreadClose, error.into())
}

fn failure(operation: ProviderOperation, kind: ProviderErrorKind) -> ProviderError {
    ProviderError::from(ProviderOperationError::new(operation, kind))
}

fn failure_with_source<E>(
    operation: ProviderOperation,
    kind: ProviderErrorKind,
    source: E,
) -> ProviderError
where
    E: std::error::Error + Send + Sync + 'static,
{
    failure(operation, kind).with_source(source)
}

fn failure_with_source_at_phase<E>(
    operation: ProviderOperation,
    kind: ProviderErrorKind,
    phase: forge_provider_api::ProviderPhase,
    disposition: forge_provider_api::FailureDisposition,
    source: E,
) -> ProviderError
where
    E: std::error::Error + Send + Sync + 'static,
{
    ProviderError::from(ProviderOperationError::new(operation, kind).at_phase(phase, disposition))
        .with_source(source)
}

async fn collect_invocations(thread: &ProviderThread) -> Result<(), ProviderError> {
    let invocations = thread
        .invocations
        .lock()
        .await
        .values()
        .cloned()
        .collect::<Vec<_>>();
    collect_selected_invocations(invocations).await
}

/// Bound collection to the invocations whose provider calls are ending.
async fn collect_selected_invocations(
    invocations: impl IntoIterator<Item = Arc<super::host_invocation::HostInvocation>>,
) -> Result<(), ProviderError> {
    let mut errors = Vec::new();
    for invocation in invocations {
        if let Err(error) = invocation.collect().await {
            errors.push(
                ProviderError::from_failure(
                    ProviderOperationError::new(
                        ProviderOperation::TurnStart,
                        ProviderErrorKind::Unknown,
                    ),
                    Some(error.to_string()),
                )
                .with_source(error),
            );
        }
    }
    combine_cleanup_errors(errors)
}
