//! Claude Code provider state and delegation to native operation owners.

mod catalog;
mod compact;
mod configure;
mod fork;
mod history;
mod input;
mod interrupt;
mod open;
mod prompt;
mod session;
mod steer;
mod usage;

use self::session::ClaudeSession;
use crate::process::{ClaudeLauncher, ProcessLauncher};
use crate::stopped_input::StoppedInputRepair;
use async_trait::async_trait;
use forge_provider_api::session::{BindingId, PromptRequest, SessionRequest, SteeringRequest};
use forge_provider_api::{OperationContext, ProviderError, ProviderErrorKind, ProviderOperation};
use forge_provider_runtime::dedicated::{DedicatedBinding, DedicatedBindings};
use forge_provider_runtime::error::failure;
use std::path::PathBuf;
use std::sync::Arc;

type ClaudeBinding = DedicatedBinding<ClaudeSession>;

/// Own Claude Code bindings and their native threads.
#[derive(Clone)]
pub struct ClaudeProvider {
    launcher: Arc<dyn ClaudeLauncher>,
    /// Cache the workspace model list across compatible provider leases.
    pub(crate) model_catalog: Arc<forge_provider_api::registration::SharedModels>,
    runtime_root: PathBuf,
    bindings: Arc<DedicatedBindings<ClaudeSession>>,
    unstarted_threads: crate::transport::thread::UnstartedThreads,
}

impl ClaudeProvider {
    /// Create a Claude Code owner from the configured launch command.
    pub(crate) fn new(command: Vec<String>, runtime_root: PathBuf) -> Result<Self, ProviderError> {
        if command.is_empty() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Rejected,
            ));
        }
        Ok(Self::with_launcher(
            Arc::new(ProcessLauncher::new(command)),
            runtime_root,
        ))
    }

    /// Create an owner that uses the supplied launcher for discovery and every thread.
    /// The runtime root holds pending history repair records.
    pub fn with_launcher(launcher: Arc<dyn ClaudeLauncher>, runtime_root: PathBuf) -> Self {
        Self {
            launcher,
            model_catalog: Default::default(),
            runtime_root,
            bindings: Default::default(),
            unstarted_threads: Default::default(),
        }
    }

    /// Resolve Claude's versioned repair record for a durable native thread.
    fn stopped_input_repair(&self, session_id: &str) -> Option<StoppedInputRepair> {
        StoppedInputRepair::new(
            &self.runtime_root,
            self.launcher.transcript_projects()?,
            session_id,
        )
    }
}

#[async_trait]
impl forge_provider_api::provider::Provider for ClaudeProvider {
    async fn capabilities(
        &self,
        binding: Option<&BindingId>,
    ) -> Result<forge_provider_api::CapabilityManifest, ProviderError> {
        let mut native_agents = false;
        let manifest = match binding {
            Some(id) => {
                let bound = self.bindings.get(id, ProviderOperation::Inspect)?;
                let manifest = bound
                    .native
                    .events
                    .effective_capabilities()
                    .await
                    .ok_or_else(|| {
                        failure(
                            ProviderOperation::Inspect,
                            ProviderErrorKind::Initialization,
                        )
                    })?;
                let selection = bound.native.selection.lock().await;
                native_agents = bound.native.interactive && selection.native_agents;
                bound.gate().ensure_admission(ProviderOperation::Inspect)?;
                manifest
            }
            None => forge_provider_api::CapabilityManifest::from_descriptor(
                crate::REGISTRATION.registration().descriptor(),
            ),
        };
        Ok(forge_provider_claude_definition::capability_report(
            manifest,
            binding,
            native_agents,
        ))
    }

    fn thread_rename(&self, binding: &BindingId, name: &str) {
        configure::queue_thread_name(self, binding, name)
    }

    fn image_input(&self) -> forge_provider_api::input::ImageInput {
        forge_provider_api::input::ImageInput::Inline
    }

    fn recovered_image_input(&self) -> forge_provider_api::input::ImageInput {
        forge_provider_api::input::ImageInput::SourcePath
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

    async fn thread_compact(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        compact::compact_thread(self, context, binding, request).await
    }

    async fn thread_rewind(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        history::rewind_thread(self, context, binding, request).await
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

    async fn context_breakdown(
        &self,
        context: OperationContext,
        binding: &forge_provider_api::BindingId,
    ) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
        usage::inspect_context(self, context, binding).await
    }

    async fn usage_read(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Option<forge_provider_api::usage::ProviderUsage>, ProviderError> {
        usage::read_usage(self, context, binding).await
    }

    async fn model_list(
        &self,
        context: OperationContext,
        query: forge_provider_api::catalog::QueryContext,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        catalog::query_models(self, context, query).await
    }

    async fn agent_definition_list(
        &self,
        context: OperationContext,
        query: forge_provider_api::catalog::QueryContext,
    ) -> Result<Option<Vec<forge_provider_api::catalog::AgentDefinition>>, ProviderError> {
        catalog::query_agents(self, context, query).await
    }

    async fn skill_list(
        &self,
        context: OperationContext,
        query: forge_provider_api::catalog::QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        catalog::query_skills(self, context, query).await
    }

    async fn mcp_list(
        &self,
        context: OperationContext,
        query: forge_provider_api::catalog::McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        catalog::query_mcp(self, context, query).await
    }
}
