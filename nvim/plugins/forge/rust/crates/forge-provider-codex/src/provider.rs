//! Own Codex provider state and run trait calls as detached operations.

mod background;
mod callback;
pub(crate) mod catalog;
mod children;
mod close;
mod compact;
mod configure;
mod fork;
pub(crate) mod history;
pub(crate) mod input;
mod interrupt;
mod open;
mod prompt;
mod session;
mod steer;
mod terminal;
mod turn;
mod usage;

use self::catalog::CatalogConnection;
use self::fork::PendingFork;
use self::open::PendingOpen;
use self::session::{CodexBinding, Revocation};
use crate::error::failure;
use crate::runtime::CodexRuntime;
use crate::transport::rpc::NativeRpc;
use async_trait::async_trait;
use forge_provider_api::catalog::{McpQuery, QueryContext};
use forge_provider_api::error::{ProviderErrorKind, ProviderOperation};
use forge_provider_api::provider::Provider;
use forge_provider_api::session::{BindingId, PromptRequest, SessionRequest, SteeringRequest};
use forge_provider_api::usage::ProviderUsage;
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderModel, ProviderPhase,
};
use forge_provider_runtime::error::LockUnpoisoned;
use forge_provider_runtime::operations::{Operations, without_cleanup};
use forge_provider_runtime::running_operation::RunningOperation;
use std::collections::HashMap;
use std::future::ready;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use tokio::sync::Mutex;

/// Own Codex app-server threads, execution correlation, and native cleanup.
#[derive(Clone)]
pub(crate) struct CodexProvider {
    command: Vec<String>,
    runtime: Arc<CodexRuntime>,
    bindings: Arc<std::sync::Mutex<HashMap<BindingId, Arc<CodexBinding>>>>,
    catalog: Arc<Mutex<Option<CatalogConnection>>>,
    discovery: Arc<Mutex<Vec<Arc<NativeRpc>>>>,
    shutdown_failure: Arc<Mutex<Option<ProviderError>>>,
    shutdown_lock: Arc<Mutex<()>>,
    closed: Arc<AtomicBool>,
    closed_bindings: Arc<Mutex<std::collections::HashSet<BindingId>>>,
    opening: Arc<Mutex<()>>,
    pending: Arc<Mutex<HashMap<BindingId, Arc<PendingOpen>>>>,
    fork_targets: Arc<Mutex<HashMap<forge_provider_api::OperationId, Arc<PendingFork>>>>,
    pending_inputs: Arc<forge_provider_runtime::pending_input::PendingInputs>,
    operations: Arc<Operations>,
}

/// Create an adapter for a caller-owned Codex app-server on IPv4 loopback.
///
/// Each operation uses the same handshake as a spawned server. The caller owns
/// the server process and must keep it available until adapter shutdown.
pub fn local_app_server(
    port: std::num::NonZeroU16,
    resources: forge_provider_api::registration::ProviderResources,
) -> impl Provider + Clone {
    CodexProvider::from_runtime(
        vec!["app-server".into()],
        CodexRuntime::local(port, resources.model_catalog()),
    )
}

impl CodexProvider {
    /// Build the adapter with its generation resources and shared catalog.
    pub(super) fn with_resources(
        command: Vec<String>,
        resources: forge_provider_api::registration::ProviderResources,
    ) -> Result<Self, ProviderError> {
        if command.is_empty() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Rejected,
            ));
        }
        let runtime = CodexRuntime::new(command.clone(), resources.model_catalog())
            .with_resources(&resources);
        Ok(Self::from_runtime(command, runtime))
    }

    /// Retain the runtime used for discovery and subsequent threads.
    fn from_runtime(command: Vec<String>, runtime: CodexRuntime) -> Self {
        Self {
            runtime: Arc::new(runtime),
            command,
            bindings: Arc::new(std::sync::Mutex::new(HashMap::new())),
            catalog: Arc::new(Mutex::new(None)),
            discovery: Arc::new(Mutex::new(Vec::new())),
            shutdown_failure: Arc::new(Mutex::new(None)),
            shutdown_lock: Arc::new(Mutex::new(())),
            closed: Arc::new(AtomicBool::new(false)),
            closed_bindings: Arc::new(Mutex::new(std::collections::HashSet::new())),
            opening: Arc::new(Mutex::new(())),
            pending: Arc::new(Mutex::new(HashMap::new())),
            fork_targets: Arc::new(Mutex::new(HashMap::new())),
            pending_inputs: Arc::new(forge_provider_runtime::pending_input::PendingInputs::new()),
            operations: Default::default(),
        }
    }

    /// Run a change that closes the binding when an interruption leaves its state unknown.
    async fn change_binding<Output: Send + 'static>(
        &self,
        context: OperationContext,
        operation: ProviderOperation,
        binding: &BindingId,
        work: impl Future<Output = Result<Output, ProviderError>> + Send + 'static,
    ) -> Result<Output, ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        let cleanup = async move { close::close_binding(&provider, &binding).await };
        self.operations
            .run_change(context, operation, work, cleanup)
            .await
    }
}

#[async_trait]
impl Provider for CodexProvider {
    async fn capabilities(
        &self,
        binding: Option<&BindingId>,
    ) -> Result<forge_provider_api::CapabilityManifest, ProviderError> {
        let mut native_agents = false;
        let manifest = match binding {
            Some(id) => {
                let session = session::binding(self, id).await?;
                if session.is_fenced() {
                    return Err(failure(
                        ProviderOperation::Inspect,
                        ProviderErrorKind::BindingClosed,
                    ));
                }
                native_agents = session.native_agents.load(Ordering::Acquire);
                session.capabilities.clone()
            }
            None => forge_provider_api::CapabilityManifest::from_descriptor(
                crate::REGISTRATION.registration().descriptor(),
            ),
        };
        Ok(forge_provider_codex_definition::capability_report(
            manifest,
            binding,
            native_agents,
        ))
    }

    fn thread_rename(&self, binding: &BindingId, name: &str) {
        let session = self.bindings.lock_unpoisoned().get(binding).cloned();
        if let Some(session) = session
            && !session.reached(Revocation::Closing)
        {
            let mut pending = session.pending_name.lock_unpoisoned();
            if let Some(title) = pending.as_mut() {
                name.clone_into(title);
            } else {
                session.rpc.rename(session.history_id().as_str(), name);
            }
        }
    }

    async fn thread_open(
        &self,
        context: OperationContext,
        request: SessionRequest,
    ) -> Result<forge_provider_api::OpenedSession, ProviderError> {
        request.validate_thread_owner()?;
        let running = RunningOperation::new(context.clone(), ProviderOperation::ThreadOpen);
        let id = context.id().clone();
        let provider = self.clone();
        let on_interrupt = running
            .clone()
            .on_interrupt(async move { open::collect_open_operation(&provider, &id).await });
        let provider = self.clone();
        let work = running.run(async move { open::open_session(&provider, request).await });
        self.operations.open(context, work, on_interrupt).await
    }

    async fn thread_configure(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: forge_provider_api::SessionConfiguration,
    ) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
        let provider = self.clone();
        let target = binding.clone();
        self.change_binding(
            context,
            ProviderOperation::ThreadConfigure,
            binding,
            async move { configure::configure_binding(&provider, &target, configuration).await },
        )
        .await
    }

    async fn thread_fork(
        &self,
        context: OperationContext,
        request: forge_provider_api::SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderSessionId, ProviderError> {
        let running = RunningOperation::new(context.clone(), ProviderOperation::ThreadFork);
        let on_interrupt = running.clone().on_interrupt(ready(Ok(())));
        let provider = self.clone();
        let work = running.run(async move { fork::fork_history(&provider, request).await });
        self.operations.fork(context, work, on_interrupt).await
    }

    async fn thread_compact(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        let provider = self.clone();
        let target = binding.clone();
        self.change_binding(
            context,
            ProviderOperation::ThreadCompact,
            binding,
            async move { compact::compact_binding(&provider, &target, request).await },
        )
        .await
    }

    async fn thread_close(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        self.operations
            .run(
                context,
                ProviderOperation::ThreadClose,
                async move { close::close_binding(&provider, &binding).await },
                without_cleanup(
                    ProviderOperation::ThreadClose,
                    ProviderPhase::Close,
                    FailureDisposition::Invalidated,
                ),
            )
            .await
    }

    async fn turn_interrupt(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CancelRequest,
    ) -> Result<forge_provider_api::EventSequence, ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        self.operations
            .run(
                context,
                ProviderOperation::TurnInterrupt,
                async move { interrupt::cancel_invocation(&provider, &binding, &request.scope).await },
                without_cleanup(
                    ProviderOperation::TurnInterrupt,
                    ProviderPhase::Collection,
                    FailureDisposition::Uncertain,
                ),
            )
            .await
    }

    async fn turn_start(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<(), ProviderError> {
        let pending = self
            .pending_inputs
            .register_prompt(binding, &context, &request)?;
        let scope = request.scope.clone();
        let target = binding.clone();
        let provider = self.clone();
        let cleanup = async move { interrupt::collect_interrupted_input(&provider, &target, &scope).await };
        let provider = self.clone();
        let binding = binding.clone();
        self.operations
            .run_change(
                context,
                ProviderOperation::TurnStart,
                async move { prompt::submit_input(&provider, &binding, request, pending).await },
                cleanup,
            )
            .await
    }

    async fn turn_steer(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<(), ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        self.operations
            .run_native(context, ProviderOperation::TurnSteer, async move {
                steer::steer_input(&provider, &binding, request).await
            })
            .await
    }

    async fn thread_rewind(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        let provider = self.clone();
        let target = binding.clone();
        self.change_binding(
            context,
            ProviderOperation::ThreadRewind,
            binding,
            async move { history::rewind_binding(&provider, &target, request).await },
        )
        .await
    }

    fn instance_healthy(&self) -> bool {
        !self.closed.load(Ordering::Acquire)
    }

    async fn terminate(&self, context: OperationContext) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::Shutdown)?;
        close::terminate_native(self).await
    }

    async fn shutdown(&self, context: OperationContext) -> Result<(), ProviderError> {
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::Shutdown, async move {
                close::shutdown_native(&provider).await
            })
            .await
    }

    async fn usage_read(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Option<ProviderUsage>, ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        self.operations
            .run_native(context, ProviderOperation::UsageRead, async move {
                usage::read_codex_usage(&provider, &binding).await
            })
            .await
    }

    async fn model_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<ProviderModel>, ProviderError> {
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::ModelList, async move {
                catalog::read_models(&provider, query).await
            })
            .await
    }

    async fn agent_definition_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Option<Vec<forge_provider_api::catalog::AgentDefinition>>, ProviderError> {
        context.check_admission(ProviderOperation::Inspect)?;
        let (workspace, binding) = match query {
            QueryContext::Workspace(target) => (target.workspace, None),
            QueryContext::Binding(id) => {
                let session = session::binding(self, &id).await?;
                if session.is_fenced() {
                    return Err(failure(
                        ProviderOperation::Inspect,
                        ProviderErrorKind::SessionMissing,
                    ));
                }
                (session.workspace.clone(), Some(session))
            }
        };
        let read_failure = || failure(ProviderOperation::Inspect, ProviderErrorKind::Rejected);
        let interactive = binding
            .as_ref()
            .is_some_and(|session| session.native_agents.load(Ordering::Acquire));
        let mut roles = tokio::task::spawn_blocking(move || catalog::agent_files(&workspace))
            .await
            .map_err(|error| read_failure().with_source(error))?
            .map_err(|error| read_failure().with_source(error))?;
        if let Some(session) = binding {
            let resources = session.resources.lock().await;
            if session.is_fenced() || session.native_agents.load(Ordering::Acquire) != interactive {
                return Err(failure(
                    ProviderOperation::Inspect,
                    ProviderErrorKind::BindingClosed,
                ));
            }
            for (role, scope) in &mut roles {
                resources.describe_role(role, *scope);
            }
        } else {
            let defaults = crate::catalog::ServerConfig::default();
            for (role, scope) in &mut roles {
                if !defaults.accepts_role(role, *scope) {
                    role.controls = Default::default();
                }
            }
        }
        context.check_admission(ProviderOperation::Inspect)?;
        Ok(Some(roles.into_iter().map(|(role, _)| role).collect()))
    }

    async fn skill_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::SkillList, async move {
                catalog::read_skills(&provider, query).await
            })
            .await
    }

    async fn mcp_list(
        &self,
        context: OperationContext,
        query: McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::McpList, async move {
                catalog::read_mcp(&provider, query).await
            })
            .await
    }

    async fn terminal_list(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        self.operations
            .run_native(context, ProviderOperation::TerminalList, async move {
                terminal::read_terminals(&provider, &binding).await
            })
            .await
    }

    async fn terminal_terminate(
        &self,
        context: OperationContext,
        binding: &BindingId,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        let terminal = terminal.clone();
        self.operations
            .run_native(context, ProviderOperation::TerminalTerminate, async move {
                terminal::terminate_binding_terminal(&provider, &binding, &terminal)
                    .await
            })
            .await
    }
}

#[cfg(test)]
mod tests {
    use crate::error::connection_failure;
    use forge_provider_api::{ProviderError, ProviderErrorKind, ProviderOperation};

    /// Keep a non-launch I/O failure distinct from an executable lookup failure.
    #[test]
    fn non_launch_not_found_stays_transport_failure() {
        let error = connection_failure(
            ProviderOperation::ModelList,
            std::io::Error::from(std::io::ErrorKind::NotFound).into(),
        );
        assert!(matches!(
            error,
            ProviderError::Failure { failure, .. }
                if failure.kind() == ProviderErrorKind::Transport
        ));
    }
}
