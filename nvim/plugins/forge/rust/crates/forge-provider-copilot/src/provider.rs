//! Wire the provider contract to binding state and operation owners.

mod binding;
pub(crate) mod callbacks;
mod catalog;
mod close;
mod compact;
mod configure;
mod fork;
mod history;
mod interrupt;
mod open;
mod profile;
mod prompt;
mod steer;
mod terminal;
mod todos;
mod turn;
mod usage;

use self::binding::CopilotBinding;
use crate::runtime::CopilotRuntime;
use async_trait::async_trait;
use forge_provider_api::catalog::{InstructionSource, McpQuery, QueryContext};
use forge_provider_api::session::{BindingId, PromptRequest, SessionRequest, SteeringRequest};
use forge_provider_api::usage::{NativeUsageBreakdown, ProviderUsage};
use forge_provider_api::{
    CancelRequest, CompactionResult, ConfiguredSession, OpenedSession, OperationContext,
    ProviderError, ProviderErrorKind, ProviderOperation, SessionConfiguration, SessionForkRequest,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure};
use forge_provider_runtime::operations::Operations;
use forge_provider_runtime::pending_input::PendingInputs;
use forge_provider_runtime::running_operation::{self, RunningOperation};
use std::collections::HashMap;
use std::future::ready;
use std::path::PathBuf;
use std::sync::{
    Arc, Mutex,
    atomic::{AtomicBool, Ordering},
};

/// Own Copilot SDK sessions, callback routers, and normalized event streams.
#[derive(Clone)]
pub struct CopilotProvider {
    /// One native client for every binding in the allocated instance.
    pub(super) runtime: Arc<CopilotRuntime>,
    /// Cache the workspace model list across compatible provider leases.
    pub(crate) model_catalog: Arc<forge_provider_api::registration::SharedModels>,
    /// Every thread from the start of its open until its close succeeds.
    bindings: Arc<Mutex<HashMap<BindingId, Arc<CopilotBinding>>>>,
    shutdown_lock: Arc<tokio::sync::Mutex<()>>,
    operations: Arc<Operations>,
    pending_inputs: Arc<PendingInputs>,
    closed: Arc<AtomicBool>,
}

impl CopilotProvider {
    /// Create the native owner. Copilot discovers resources under its own configuration root.
    pub fn new(command: Vec<String>, _runtime_root: PathBuf) -> Result<Self, ProviderError> {
        Ok(Self {
            runtime: Arc::new(CopilotRuntime::new(command)),
            model_catalog: Default::default(),
            bindings: Default::default(),
            shutdown_lock: Default::default(),
            operations: Default::default(),
            pending_inputs: Default::default(),
            closed: Default::default(),
        })
    }

    /// Attach an externally launched Copilot SDK transport before opening its first session.
    ///
    /// The caller owns the process and passes its private spill directory
    /// when it configured one. The first operation validates the runtime version.
    pub async fn attach_streams<R, W>(
        &self,
        reader: R,
        writer: W,
        workspace: PathBuf,
        spill_directory: Option<super::SpillDirectory>,
    ) -> Result<(), ProviderError>
    where
        R: tokio::io::AsyncRead + Unpin + Send + 'static,
        W: tokio::io::AsyncWrite + Unpin + Send + 'static,
    {
        let _shutdown = self.shutdown_lock.lock().await;
        if self.closed.load(Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Rejected,
            ));
        }
        self.runtime
            .attach_streams(reader, writer, workspace, spill_directory)
            .await
    }

    /// Get a binding that is opening, open, or still closing.
    fn binding(
        &self,
        id: &BindingId,
        operation: ProviderOperation,
    ) -> Result<Arc<CopilotBinding>, ProviderError> {
        self.bindings
            .lock_unpoisoned()
            .get(id)
            .cloned()
            .ok_or_else(|| failure(operation, ProviderErrorKind::SessionMissing))
    }

    fn descriptor(&self) -> forge_provider_api::ProviderDescriptor {
        crate::REGISTRATION.registration().descriptor()
    }

    /// Run a change that closes the binding when an interruption leaves its state unknown.
    async fn change_binding<Output: Send + 'static>(
        &self,
        context: OperationContext,
        operation: ProviderOperation,
        binding: &BindingId,
        work: impl Future<Output = Result<Output, ProviderError>> + Send + 'static,
    ) -> Result<Output, ProviderError> {
        let running = RunningOperation::new(context.clone(), operation);
        let worker = running.clone();
        let provider = self.clone();
        let binding = binding.clone();
        let on_interrupt = running.clone().on_interrupt(async move {
            // The fence ends the worker, which can still hold native requests of this binding.
            worker.finished().await;
            close::close_binding(&provider, &binding).await
        });
        self.operations
            .run(context, operation, running.run(work), on_interrupt)
            .await
    }
}

#[async_trait]
impl forge_provider_api::provider::Provider for CopilotProvider {
    fn instance_healthy(&self) -> bool {
        !self.closed.load(Ordering::Acquire)
    }

    /// Pass attachments by path to Copilot's session.send.
    fn image_input(&self) -> forge_provider_api::input::ImageInput {
        forge_provider_api::input::ImageInput::SourcePath
    }

    async fn capabilities(
        &self,
        binding: Option<&BindingId>,
    ) -> Result<forge_provider_api::CapabilityManifest, ProviderError> {
        let mut native_agents = false;
        if let Some(id) = binding {
            let binding = self.binding(id, ProviderOperation::Inspect)?;
            native_agents = profile::delegation_enabled(&binding.request.lock_unpoisoned());
            binding
                .thread(ProviderOperation::Inspect)?
                .generation
                .ensure_healthy()?;
            binding.require_open(ProviderOperation::Inspect)?;
        }
        Ok(forge_provider_copilot_definition::capability_report(
            capabilities(),
            binding,
            native_agents,
        ))
    }

    fn thread_rename(&self, binding: &BindingId, name: &str) {
        let Some(binding) = self.bindings.lock_unpoisoned().get(binding).cloned() else {
            return;
        };
        let target = Arc::downgrade(&binding);
        binding.name.request(name, move |name| async move {
            let Some(binding) = target.upgrade() else {
                return;
            };
            if binding.require_open(ProviderOperation::Inspect).is_ok()
                && let Some(thread) = binding.current_thread()
            {
                let _ = crate::transport::request::typed(
                    "session.name.set",
                    thread
                        .sdk_session
                        .rpc()
                        .name()
                        .set(copilot_sdk::rpc::NameSetRequest { name }),
                )
                .await;
            }
        });
    }

    async fn thread_open(
        &self,
        context: OperationContext,
        request: SessionRequest,
    ) -> Result<OpenedSession, ProviderError> {
        open::open_thread(self, context, request).await
    }

    async fn thread_configure(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: SessionConfiguration,
    ) -> Result<ConfiguredSession, ProviderError> {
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
        request: SessionForkRequest,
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
    ) -> Result<CompactionResult, ProviderError> {
        let provider = self.clone();
        let target = binding.clone();
        self.change_binding(
            context,
            ProviderOperation::ThreadCompact,
            binding,
            async move { compact::compact_history(&provider, &target, request).await },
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
            .run_native(context, ProviderOperation::ThreadClose, async move {
                running_operation::start_mutation()?;
                close::close_binding(&provider, &binding).await
            })
            .await
    }

    async fn terminate(&self, context: OperationContext) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::Shutdown)?;
        close::terminate_native(self).await?;
        close::shutdown_native(self).await
    }

    async fn turn_interrupt(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: CancelRequest,
    ) -> Result<forge_provider_api::EventSequence, ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        self.operations
            .run_native(context, ProviderOperation::TurnInterrupt, async move {
                interrupt::interrupt_invocation(&provider, &binding, &request.scope)
                    .await
            })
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
        let provider = self.clone();
        let target = binding.clone();
        let scope = request.scope.clone();
        let cleanup = async move { interrupt::collect_interrupted_input(&provider, &target, &scope).await };
        let provider = self.clone();
        let binding = binding.clone();
        self.operations
            .run_change(
                context,
                ProviderOperation::TurnStart,
                async move {
                    prompt::submit(&provider, &binding, request, &pending)
                        .await
                        .map_err(classify_input_failure)
                },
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
                steer::steer_input(&provider, &binding, request)
                    .await
                    .map_err(classify_input_failure)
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
            async move { history::rewind_thread(&provider, &target, request).await },
        )
        .await
    }

    async fn shutdown(&self, context: OperationContext) -> Result<(), ProviderError> {
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::Shutdown, async move {
                running_operation::start_mutation()?;
                close::shutdown_native(&provider).await
            })
            .await
    }

    async fn model_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::ModelList, async move {
                catalog::models(&provider, query).await
            })
            .await
    }

    async fn agent_definition_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Option<Vec<forge_provider_api::catalog::AgentDefinition>>, ProviderError> {
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::Inspect, async move {
                catalog::agents(&provider, query).await
            })
            .await
    }

    async fn skill_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::SkillList, async move {
                catalog::skills(&provider, query).await
            })
            .await
    }

    async fn instruction_list(
        &self,
        context: OperationContext,
        binding: &forge_provider_api::BindingId,
    ) -> Result<Vec<InstructionSource>, ProviderError> {
        catalog::instruction_catalog(self, context, binding).await
    }

    async fn mcp_list(
        &self,
        context: OperationContext,
        query: McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        let provider = self.clone();
        self.operations
            .run_native(context, ProviderOperation::McpList, async move {
                catalog::mcp(&provider, query).await
            })
            .await
    }

    async fn context_breakdown(
        &self,
        context: OperationContext,
        binding: &forge_provider_api::BindingId,
    ) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::Inspect;
        context.check_admission(OPERATION)?;
        let session = self.binding(binding, OPERATION)?.thread(OPERATION)?;
        session.ensure_healthy()?;
        crate::context::inspect(&session.sdk_session, &context).await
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
                usage::read_copilot_usage(&provider, &binding).await
            })
            .await
    }

    async fn usage_breakdown(
        &self,
        context: OperationContext,
        binding: &BindingId,
        target: Option<&forge_provider_api::ProviderSessionId>,
        include_token_credits: bool,
    ) -> Result<Option<NativeUsageBreakdown>, ProviderError> {
        usage::read_usage_breakdown(self, context, binding, target, include_token_credits)
            .await
    }

    async fn get_todos(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Vec<forge_provider_api::Todo>, ProviderError> {
        todos::read_todos(self, context, binding).await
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
                terminal::terminals(&provider, &binding).await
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
                terminal::terminate(&provider, &binding, &terminal).await
            })
            .await
    }
}

fn capabilities() -> forge_provider_api::CapabilityManifest {
    forge_provider_api::CapabilityManifest::from_descriptor(
        crate::REGISTRATION.registration().descriptor(),
    )
}

/// Report an input failure as uncertain once the send may have reached Copilot.
fn classify_input_failure(cause: ProviderError) -> ProviderError {
    match running_operation::current() {
        Some(running) if running.changed() => {
            super::error::after_input_send(cause, running.operation)
        }
        _ => cause,
    }
}
