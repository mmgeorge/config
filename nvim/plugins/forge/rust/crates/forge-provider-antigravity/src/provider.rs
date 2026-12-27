//! Route the provider contract to ACP operations and own live binding state.

use crate::thread::AcpThread;
use async_trait::async_trait;
use forge_provider_api::session::{BindingId, PromptRequest, SessionRequest, SteeringRequest};
use forge_provider_api::usage::ProviderUsage;
use forge_provider_api::{
    OperationContext, ProviderError, ProviderErrorKind, ProviderOperation, ProviderOperationError,
};
use forge_provider_runtime::dedicated::{DedicatedBinding, DedicatedBindings};
use forge_provider_runtime::error::failure;
use std::path::PathBuf;
use std::sync::Arc;

mod catalog;
mod configure;
mod fork;
mod open;
pub(super) mod prompt;
pub(super) mod steer;
mod usage;

#[cfg(test)]
mod tests;

pub(crate) type AcpBinding = DedicatedBinding<AcpThread>;

/// Own Antigravity's ACP processes and live thread bindings.
#[derive(Clone)]
pub struct AntigravityProvider {
    command: Arc<Vec<String>>,
    /// Cache the workspace model list across compatible provider leases.
    pub model_catalog: Arc<forge_provider_api::registration::SharedModels>,
    connector: Option<Arc<crate::transport::AcpConnector>>,
    runtime_root: PathBuf,
    bindings: Arc<DedicatedBindings<AcpThread>>,
}

impl AntigravityProvider {
    /// Create a native ACP owner for the configured launch command.
    pub(crate) fn new(command: Vec<String>, runtime_root: PathBuf) -> Result<Self, ProviderError> {
        if command.is_empty() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Rejected,
            ));
        }
        Ok(Self {
            command: Arc::new(command),
            model_catalog: Default::default(),
            connector: None,
            runtime_root,
            bindings: Default::default(),
        })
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
        let mut provider = Self::new(command, runtime_root)?;
        provider.connector = Some(Arc::new(connect));
        Ok(provider)
    }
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
impl forge_provider_api::provider::Provider for AntigravityProvider {
    async fn capabilities(
        &self,
        binding: Option<&BindingId>,
    ) -> Result<forge_provider_api::CapabilityManifest, ProviderError> {
        let (manifest, native_agents, reports_children) = match binding {
            Some(id) => {
                let thread = self.bindings.get(id, ProviderOperation::Inspect)?;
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
                thread.gate().ensure_admission(ProviderOperation::Inspect)?;
                (
                    manifest,
                    thread.native.selection.native_agents,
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
        let Ok(thread) = self
            .bindings
            .get(binding, ProviderOperation::ThreadConfigure)
        else {
            return;
        };
        let target = Arc::downgrade(&thread);
        thread.name.request(name, move |title| async move {
            if let Some(thread) = target.upgrade() {
                thread.native.rename(title).await;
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
        open::open_thread(self, context, request).await
    }

    async fn thread_configure(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: forge_provider_api::SessionConfiguration,
    ) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
        configure::configure_thread(self, context, binding, configuration).await
    }

    async fn thread_fork(
        &self,
        context: OperationContext,
        request: forge_provider_api::SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderSessionId, ProviderError> {
        fork::fork_thread(self, context, request).await
    }

    async fn thread_close(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        self.bindings.close_thread(context, binding).await
    }

    async fn terminate(&self, context: OperationContext) -> Result<(), ProviderError> {
        self.bindings.terminate(context).await
    }

    fn instance_healthy(&self) -> bool {
        self.bindings.is_admitting()
    }

    async fn turn_interrupt(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CancelRequest,
    ) -> Result<forge_provider_api::EventSequence, ProviderError> {
        self.bindings
            .interrupt_turn(context, binding, request)
            .await
    }

    async fn turn_start(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<(), ProviderError> {
        self.bindings.start_turn(context, binding, request).await
    }

    async fn turn_steer(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<(), ProviderError> {
        steer::steer_turn(self, context, binding, request).await
    }

    async fn shutdown(&self, context: OperationContext) -> Result<(), ProviderError> {
        self.bindings.shutdown(context).await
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
}
