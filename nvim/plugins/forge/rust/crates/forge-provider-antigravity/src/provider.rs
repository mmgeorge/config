//! Route the provider contract to ACP operations and own live binding state.

use crate::AcpKind;
use crate::runtime::AcpRuntime;
use crate::thread::AcpThread;
use async_trait::async_trait;
use forge_provider_api::events::ProviderEventSink;
use forge_provider_api::session::{
    BindingId, InputAcceptance, PromptRequest, SessionBinding, SessionRequest, SteeringRequest,
};
use forge_provider_api::usage::ProviderUsage;
use forge_provider_api::{
    FailureDisposition, OperationContext, OperationId, ProviderError, ProviderOperationError,
    ProviderErrorKind, ProviderOperation, ProviderPhase, ThreadId,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure, operation_failure};
use forge_provider_runtime::operations::Operations;
use forge_provider_runtime::pending_input::PendingInputs;
use forge_provider_runtime::settlement::Settlements;
use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use tokio::sync::{Mutex, RwLock};
use turn::ActiveInvocation;

mod catalog;
mod close;
mod compact;
mod configure;
mod fork;
mod interrupt;
mod open;
mod prompt;
mod retract;
mod steer;
mod terminal;
mod turn;
mod usage;

#[cfg(test)]
mod tests;

struct AcpBinding {
    binding: SessionBinding,
    name: Arc<forge_provider_runtime::thread_name::ThreadName>,
    native: Arc<AcpThread>,
    sink: ProviderEventSink,
    cleanup: forge_provider_runtime::resource_cleanup::ResourceCleanup,
    selection: forge_provider_api::session::ResourceOverrides,
    native_model: Mutex<forge_provider_api::ModelSelection>,
    operation: Mutex<()>,
    steering: RwLock<()>,
    active: std::sync::Mutex<Option<ActiveInvocation>>,
    settlements: Settlements,
    close_task: Mutex<Option<Arc<forge_provider_runtime::retained_task::RetainedTask>>>,
    history_released: AtomicBool,
}

impl AcpBinding {
    /// Run `access` on the active invocation when it is exactly `scope`.
    fn with_active<T>(
        &self,
        scope: &forge_provider_api::InvocationScope,
        access: impl FnOnce(&mut ActiveInvocation) -> T,
    ) -> Option<T> {
        self.active
            .lock_unpoisoned()
            .as_mut()
            .filter(|active| &active.scope == scope)
            .map(access)
    }

    /// Get the input cancellation handle when it is exactly `scope`.
    fn active_cancellation(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Option<Arc<crate::transport::PromptCancellation>> {
        self.with_active(scope, |active| active.cancellation.clone())
    }

    /// Take the steers of the active invocation `scope` whose own reply is still outstanding.
    fn take_steer_tasks(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Vec<tokio::task::JoinHandle<()>> {
        self.with_active(scope, |active| {
            std::mem::take(&mut active.steer_tasks)
        })
        .unwrap_or_default()
    }

    /// Check whether native input preparation or a prompt worker is still running.
    fn has_active_prompt(&self) -> bool {
        self.active.lock_unpoisoned().is_some()
    }

    /// Prevent further prompt sends and prevent any successor from acquiring this binding.
    fn close_prompt_admission(&self) {
        let active = self.active.lock_unpoisoned();
        if let Some(active) = active.as_ref() {
            active.cancellation.stop();
        }
        // Root admission takes this same lock before installing the next prompt cancellation handle.
        self.native.callbacks().close_admission();
    }

    /// Derive current binding support from the native handshake and retained catalog.
    async fn capabilities(&self) -> forge_provider_api::capability::CapabilityManifest {
        if let Some(manifest) = self.native.callbacks().effective_capabilities().await {
            return manifest;
        }
        let mut descriptor = crate::REGISTRATION.registration().descriptor();
        descriptor.capability = self.native.capabilities(descriptor.capability).await;
        let mut manifest =
            forge_provider_api::capability::CapabilityManifest::from_descriptor(descriptor.clone());
        manifest.provider_version = self.native.version();
        manifest
    }

    /// Revoke new work before asynchronous transport collection begins.
    async fn invalidate(&self, cause: ProviderError) {
        self.native.callbacks().invalidate_binding(cause).await;
        self.native.callbacks().revoke_callbacks().await;
    }

    /// Fence post-write results after the final await against interruption and pending collection.
    fn ensure_current_result(
        &self,
        context: &OperationContext,
        operation: ProviderOperation,
    ) -> Result<(), ProviderError> {
        if let Err(error) = context.check_admission(operation) {
            self.native.callbacks().close_admission();
            return Err(operation_failure(
                operation,
                &error,
                ProviderPhase::ReadingResult,
                FailureDisposition::Invalidated,
            ));
        }
        match self.native.callbacks().ensure_admission(operation) {
            Ok(()) => Ok(()),
            Err(ProviderError::Failure {
                failure,
                message,
                source,
            }) => {
                let error = ProviderError::from_failure(
                    failure
                        .for_operation(operation)
                        .at_phase(ProviderPhase::ReadingResult, failure.disposition()),
                    message,
                );
                Err(source.map_or(error.clone(), |source| error.with_source(source)))
            }
            Err(error) => Err(error),
        }
    }
}

/// Preserve known durable-history ownership while an open has not produced a public binding.
#[derive(Clone)]
struct HistoryReservation {
    operation_id: OperationId,
    owner: ThreadId,
    cleanup: forge_provider_runtime::resource_cleanup::ResourceCleanup,
}

/// Own Antigravity's ACP processes and live thread bindings.
#[derive(Clone)]
pub struct AcpProvider {
    kind: AcpKind,
    runtime: Arc<AcpRuntime>,
    /// Cache the workspace model list across compatible provider leases.
    pub(crate) model_catalog: Arc<forge_provider_api::registration::SharedModels>,
    connector: Option<Arc<crate::transport::AcpConnector>>,
    cleanup: forge_provider_runtime::resource_cleanup::ResourceCleanup,
    runtime_root: PathBuf,
    bindings: Arc<std::sync::Mutex<HashMap<BindingId, Arc<AcpBinding>>>>,
    owners: Arc<Mutex<HashMap<ThreadId, BindingId>>>,
    history_admission: Arc<Mutex<()>>,
    history_reservations:
        Arc<Mutex<HashMap<forge_provider_api::ProviderSessionId, Vec<HistoryReservation>>>>,
    admission: Arc<AtomicBool>,
    shutdown_task: Arc<Mutex<Option<Arc<forge_provider_runtime::retained_task::RetainedTask>>>>,
    operations: Arc<Operations>,
    pending_inputs: Arc<PendingInputs>,
}

impl AcpProvider {
    /// Create a native ACP owner from the registry identity and configured launch command.
    pub fn new(
        id: forge_provider_api::ProviderId,
        command: Vec<String>,
        runtime_root: PathBuf,
    ) -> Result<Self, ProviderError> {
        let kind = match id.as_str() {
            name if name == crate::REGISTRATION.id => AcpKind::Antigravity,
            _ => {
                return Err(failure(
                    ProviderOperation::ThreadOpen,
                    ProviderErrorKind::Rejected,
                ));
            }
        };
        if command.is_empty() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Rejected,
            ));
        }
        Ok(Self::from_runtime(
            AcpRuntime::new(kind, command),
            runtime_root,
        ))
    }

    /// Connect each binding and discovery session to an independently managed ACP agent.
    ///
    /// The command identifies the installed runtime for validation. The connector supplies
    /// its streams and owns any external process lifecycle, including termination on disconnect.
    pub fn from_connector(
        command: Vec<String>,
        runtime_root: PathBuf,
        connect: impl Fn() -> std::io::Result<crate::AcpStreams> + Send + Sync + 'static,
    ) -> Result<Self, ProviderError> {
        let mut provider = Self::new(crate::REGISTRATION.identity(), command, runtime_root)?;
        provider.connector = Some(Arc::new(connect));
        Ok(provider)
    }

    /// Create an ACP owner from its selected adapter and native launch dependencies.
    pub(super) fn from_runtime(runtime: AcpRuntime, runtime_root: PathBuf) -> Self {
        Self {
            kind: runtime.kind(),
            runtime: Arc::new(runtime),
            model_catalog: Default::default(),
            connector: None,
            cleanup: forge_provider_runtime::resource_cleanup::ResourceCleanup::default(),
            runtime_root,
            bindings: Arc::new(std::sync::Mutex::new(HashMap::new())),
            owners: Arc::new(Mutex::new(HashMap::new())),
            history_admission: Arc::new(Mutex::new(())),
            history_reservations: Arc::new(Mutex::new(HashMap::new())),
            admission: Arc::new(AtomicBool::new(true)),
            shutdown_task: Arc::new(Mutex::new(None)),
            operations: Arc::new(Operations::new()),
            pending_inputs: Arc::new(PendingInputs::new()),
        }
    }

    /// Get the exact retained binding generation without opening a replacement.
    fn binding(
        &self,
        id: &BindingId,
        operation: ProviderOperation,
    ) -> Result<Arc<AcpBinding>, ProviderError> {
        self.bindings
            .lock_unpoisoned()
            .get(id)
            .cloned()
            .ok_or_else(|| failure(operation, ProviderErrorKind::SessionMissing))
    }
}

/// Report a lookup of an invocation that is no longer the binding's active one.
fn wrong_invocation() -> ProviderError {
    failure(
        ProviderOperation::TurnStart,
        ProviderErrorKind::WrongInvocation,
    )
}

/// Explain how to resolve an unavailable runtime without exposing launch arguments.
fn runtime_unavailable(
    operation: ProviderOperation,
    error: crate::runtime::RuntimeError,
) -> ProviderError {
    ProviderError::from_failure(
        ProviderOperationError::new(operation, ProviderErrorKind::Runtime),
        Some(error.to_string()),
    )
    .with_source(error)
}

#[async_trait]
impl forge_provider_api::provider::Provider for AcpProvider {
    async fn capabilities(
        &self,
        binding: Option<&BindingId>,
    ) -> Result<forge_provider_api::CapabilityManifest, ProviderError> {
        let (manifest, native_agents, reports_children) = match binding {
            Some(id) => {
                let thread = self.binding(id, ProviderOperation::Inspect)?;
                let manifest = thread
                    .native
                    .callbacks()
                    .effective_capabilities()
                    .await
                    .ok_or_else(|| {
                        failure(
                            ProviderOperation::Inspect,
                            ProviderErrorKind::Initialization,
                        )
                    })?;
                thread.native.callbacks().ensure_admission(ProviderOperation::Inspect)?;
                (
                    manifest,
                    thread.selection.native_agents,
                    thread.native.reports_children(),
                )
            }
            None => (
                forge_provider_api::CapabilityManifest::from_descriptor(
                    crate::REGISTRATION.registration().descriptor(),
                ),
                false,
                false,
            ),
        };
        Ok(forge_provider_antigravity_definition::capability_report(
            manifest,
            binding,
            native_agents,
            reports_children,
        ))
    }

    fn thread_rename(&self, binding: &BindingId, name: &str) {
        let Ok(thread) = self.binding(binding, ProviderOperation::ThreadConfigure) else {
            return;
        };
        let native = Arc::downgrade(&thread.native);
        thread.name.request(name, move |title| async move {
            if let Some(native) = native.upgrade() {
                native.rename(title).await;
            }
        });
    }

    fn image_input(&self) -> forge_provider_api::input::ImageInput {
        forge_provider_api::input::ImageInput::Inline
    }

    async fn thread_open(
        &self,
        context: OperationContext,
        request: SessionRequest,
    ) -> Result<forge_provider_api::OpenedSession, ProviderError> {
        open::thread_open(self, context, request).await
    }

    async fn thread_configure(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: forge_provider_api::SessionConfiguration,
    ) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
        configure::thread_configure(self, context, binding, configuration).await
    }

    async fn thread_fork(
        &self,
        context: OperationContext,
        request: forge_provider_api::SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderForkResult, ProviderError> {
        fork::thread_fork(self, context, request).await
    }

    async fn thread_compact(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        compact::thread_compact(self, context, binding, request).await
    }

    async fn thread_close(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        close::thread_close(self, context, binding).await
    }

    async fn terminate(&self, context: OperationContext) -> Result<(), ProviderError> {
        self.terminate_runtime(context).await
    }

    fn instance_healthy(&self) -> bool {
        self.admission.load(Ordering::Acquire)
    }

    async fn turn_interrupt(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CancelRequest,
    ) -> Result<forge_provider_api::TurnInterruptResult, ProviderError> {
        interrupt::turn_interrupt(self, context, binding, request).await
    }

    async fn turn_start(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<InputAcceptance, ProviderError> {
        prompt::turn_start(self, context, binding, request).await
    }

    async fn turn_steer(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<forge_provider_api::SteeringAcceptance, ProviderError> {
        steer::turn_steer(self, context, binding, request).await
    }

    async fn input_retract(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::InputRetractRequest,
    ) -> Result<forge_provider_api::InputRetractOutcome, ProviderError> {
        retract::input_retract(self, context, binding, request).await
    }

    async fn shutdown(&self, context: OperationContext) -> Result<(), ProviderError> {
        close::shutdown(self, context).await
    }

    async fn release_temporary_generation(
        &self,
        operations: forge_provider_api::provider::TemporaryGenerationOperations,
    ) -> Result<(), ProviderError> {
        self.operations.release_utility(&operations).await
    }

    async fn model_list(
        &self,
        context: OperationContext,
        query: forge_provider_api::catalog::QueryContext,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        catalog::model_list(self, context, query).await
    }

    async fn usage_read(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Option<ProviderUsage>, ProviderError> {
        usage::usage_read(self, context, binding).await
    }

    async fn mcp_list(
        &self,
        context: OperationContext,
        query: forge_provider_api::catalog::McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        catalog::mcp_list(self, context, query).await
    }

    async fn terminal_list(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        terminal::terminal_list(self, context, binding).await
    }

    async fn terminal_terminate(
        &self,
        context: OperationContext,
        binding: &BindingId,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        terminal::terminal_terminate(self, context, binding, terminal).await
    }
}
