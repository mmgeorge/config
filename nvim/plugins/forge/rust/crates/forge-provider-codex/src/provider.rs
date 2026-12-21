//! Own Codex provider state and route trait calls through retained operations.

mod background;
mod callback;
pub(crate) mod catalog;
mod children;
mod cleanup;
mod close;
mod compact;
mod configure;
mod fork;
pub(crate) mod history;
pub(crate) mod input;
mod interrupt;
mod open;
mod prompt;
mod recovery;
mod retract;
mod session;
mod steer;
mod terminal;
mod turn;
mod usage;

use self::catalog::CatalogConnection;
use self::cleanup::CleanupTarget;
use self::fork::PendingFork;
use self::open::PendingOpen;
use self::session::CodexBinding;
use crate::error::failure;
use crate::runtime::CodexRuntime;
use crate::transport::rpc::NativeRpc;
use async_trait::async_trait;
use forge_provider_api::catalog::{McpQuery, QueryContext};
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::provider::Provider;
use forge_provider_api::session::{
    BindingId, InputAcceptance, PromptRequest, SessionRequest, SteeringAcceptance, SteeringRequest,
};
use forge_provider_api::usage::ProviderUsage;
use forge_provider_api::{OperationContext, ProviderError, ProviderModel};
use forge_provider_runtime::error::LockUnpoisoned;
use std::collections::HashMap;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use tokio::sync::Mutex;

type BindingOperation = (
    BindingId,
    Arc<forge_provider_runtime::retained_task::RetainedTask>,
);

/// Own Codex app-server conversations, execution correlation, and native cleanup.
#[derive(Clone)]
pub struct CodexProvider {
    command: Vec<String>,
    runtime: Arc<CodexRuntime>,
    bindings: Arc<std::sync::Mutex<HashMap<BindingId, Arc<CodexBinding>>>>,
    owners: Arc<Mutex<HashMap<forge_provider_api::ThreadId, BindingId>>>,
    catalog: Arc<Mutex<Option<CatalogConnection>>>,
    discovery: Arc<Mutex<Vec<Arc<NativeRpc>>>>,
    shutdown_failure: Arc<Mutex<Option<ProviderError>>>,
    shutdown_lock: Arc<Mutex<()>>,
    closed: Arc<AtomicBool>,
    closed_bindings: Arc<Mutex<std::collections::HashSet<BindingId>>>,
    opening: Arc<Mutex<()>>,
    operations: Arc<Mutex<Vec<BindingOperation>>>,
    pending: Arc<Mutex<HashMap<BindingId, Arc<PendingOpen>>>>,
    fork_targets: Arc<Mutex<HashMap<forge_provider_api::OperationId, Arc<PendingFork>>>>,
    pending_inputs: Arc<forge_provider_runtime::pending_input::PendingInputs>,
    records: Arc<crate::operation::Records>,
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
    /// Keep discovery and conversation sockets on the launch's shared catalog.
    pub(super) fn with_model_catalog(
        command: Vec<String>,
        models: Arc<crate::transport::rpc::ModelCatalog>,
    ) -> Result<Self, ProviderError> {
        if command.is_empty() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Rejected,
            ));
        }
        let runtime = CodexRuntime::new(command.clone(), models);
        Ok(Self::from_runtime(command, runtime))
    }

    /// Retain the runtime used for discovery and subsequent conversations.
    fn from_runtime(command: Vec<String>, runtime: CodexRuntime) -> Self {
        Self {
            runtime: Arc::new(runtime),
            command,
            bindings: Arc::new(std::sync::Mutex::new(HashMap::new())),
            owners: Arc::new(Mutex::new(HashMap::new())),
            catalog: Arc::new(Mutex::new(None)),
            discovery: Arc::new(Mutex::new(Vec::new())),
            shutdown_failure: Arc::new(Mutex::new(None)),
            shutdown_lock: Arc::new(Mutex::new(())),
            closed: Arc::new(AtomicBool::new(false)),
            closed_bindings: Arc::new(Mutex::new(std::collections::HashSet::new())),
            opening: Arc::new(Mutex::new(())),
            operations: Arc::new(Mutex::new(Vec::new())),
            pending: Arc::new(Mutex::new(HashMap::new())),
            fork_targets: Arc::new(Mutex::new(HashMap::new())),
            pending_inputs: Arc::new(forge_provider_runtime::pending_input::PendingInputs::new()),
            records: Arc::new(crate::operation::Records::new()),
        }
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
                let session = self.binding(id).await?;
                if session.is_fenced() {
                    return Err(failure(
                        ProviderOperation::Inspect,
                        ProviderFailureKind::BindingClosed,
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
            && !session.closing.load(Ordering::Acquire)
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
        let native =
            crate::operation::NativeContext::new(context.clone(), ProviderOperation::ThreadOpen);
        let payload = request.identity();
        let target = CleanupTarget::Open(context.id().clone());
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .open
            .take(
                context,
                ProviderOperation::ThreadOpen,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::check()?;
                        provider.open_session(request).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn thread_configure(
        &self,
        context: OperationContext,
        binding: &BindingId,
        configuration: forge_provider_api::SessionConfiguration,
    ) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
        let native = crate::operation::NativeContext::new(
            context.clone(),
            ProviderOperation::ThreadConfigure,
        );
        let payload = (binding.clone(), configuration.clone());
        let target = CleanupTarget::Binding {
            binding: binding.clone(),
            invocation: None,
        };
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .configure
            .observe(
                context,
                ProviderOperation::ThreadConfigure,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::check()?;
                        provider.configure_binding(&binding, configuration).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn thread_fork(
        &self,
        context: OperationContext,
        request: forge_provider_api::SessionForkRequest,
    ) -> Result<forge_provider_api::ProviderForkResult, ProviderError> {
        let native =
            crate::operation::NativeContext::new(context.clone(), ProviderOperation::ThreadFork);
        let payload = request.clone();
        let target = CleanupTarget::None;
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .fork
            .observe(
                context,
                ProviderOperation::ThreadFork,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::check()?;
                        provider.fork_history(request).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn thread_contains_checkpoint(
        &self,
        context: OperationContext,
        binding: &BindingId,
        history: &forge_provider_api::ProviderSessionId,
        checkpoint: &forge_provider_api::CheckpointId,
    ) -> Result<bool, ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::Inspect;
        context.check_admission(OPERATION)?;
        let native = crate::operation::NativeContext::new(context, OPERATION);
        crate::operation::scope(native, async {
            let source = self.binding(binding).await?;
            let _admission = source.admission.lock().await;
            source.check_input_admission(OPERATION)?;
            source
                .contains_history_checkpoint(history, checkpoint, OPERATION)
                .await
        })
        .await
    }

    async fn thread_compact(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        let native =
            crate::operation::NativeContext::new(context.clone(), ProviderOperation::ThreadCompact);
        let payload = (binding.clone(), request.clone());
        let target = CleanupTarget::Binding {
            binding: binding.clone(),
            invocation: None,
        };
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .compact
            .observe(
                context,
                ProviderOperation::ThreadCompact,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::check()?;
                        provider.compact_binding(&binding, request).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn thread_close(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        let native =
            crate::operation::NativeContext::new(context.clone(), ProviderOperation::ThreadClose);
        let payload = binding.clone();
        let target = CleanupTarget::None;
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .close
            .observe(
                context,
                ProviderOperation::ThreadClose,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::mark_changed();
                        crate::operation::check()?;
                        crate::operation::cleanup(provider.close_binding(&binding)).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn thread_terminate(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)?;
        self.terminate_binding(binding).await
    }

    async fn thread_terminate_opening(
        &self,
        context: OperationContext,
        _thread: &forge_provider_api::ThreadId,
        opening: &forge_provider_api::OperationId,
    ) -> Result<bool, ProviderError> {
        context.check_admission(ProviderOperation::ThreadClose)?;
        self.records.open.join_operation(opening).await?;
        self.collect_open_operation(opening).await?;
        Ok(true)
    }

    async fn turn_interrupt(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::CancelRequest,
    ) -> Result<forge_provider_api::TurnInterruptResult, ProviderError> {
        let native =
            crate::operation::NativeContext::new(context.clone(), ProviderOperation::TurnInterrupt);
        let payload = (binding.clone(), request.clone());
        let target = CleanupTarget::None;
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let operation_id = context.id().clone();
        let worker_native = native.clone();
        self.records
            .cancel
            .observe(
                context,
                ProviderOperation::TurnInterrupt,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::mark_changed();
                        crate::operation::check()?;
                        crate::operation::cleanup(
                            provider.cancel_invocation(&binding, &request.scope),
                        )
                        .await
                        .map(|collected| {
                            forge_provider_api::TurnInterruptResult {
                                withdrawn: None,
                                operation_id,
                                thread_id: collected.address.thread_id,
                                turn_id: collected.address.turn_id,
                                watermark: collected.watermark,
                            }
                        })
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn turn_start(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: PromptRequest,
    ) -> Result<InputAcceptance, ProviderError> {
        request.validate_turn_identity()?;
        let pending = self
            .pending_inputs
            .register(binding, &request.scope, context.id());
        let native =
            crate::operation::NativeContext::new(context.clone(), ProviderOperation::TurnStart);
        let payload = (binding.clone(), request.identity());
        let target = CleanupTarget::Binding {
            binding: binding.clone(),
            invocation: Some(request.scope.clone()),
        };
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .submit
            .observe(
                context,
                ProviderOperation::TurnStart,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::check()?;
                        provider.submit_input(&binding, request, pending).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn turn_steer(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: SteeringRequest,
    ) -> Result<SteeringAcceptance, ProviderError> {
        let native =
            crate::operation::NativeContext::new(context.clone(), ProviderOperation::TurnSteer);
        let payload = (binding.clone(), request.identity());
        let target = CleanupTarget::Binding {
            binding: binding.clone(),
            invocation: Some(request.scope.clone()),
        };
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .steer
            .observe(
                context,
                ProviderOperation::TurnSteer,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::check()?;
                        provider.steer_input(&binding, request).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn thread_rewind(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::ThreadRewindRequest,
    ) -> Result<(), ProviderError> {
        let native =
            crate::operation::NativeContext::new(context.clone(), ProviderOperation::ThreadRewind);
        let payload = (binding.clone(), request.clone());
        let target = CleanupTarget::Binding {
            binding: binding.clone(),
            invocation: None,
        };
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .rewind
            .observe(
                context,
                ProviderOperation::ThreadRewind,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::check()?;
                        provider.rewind_binding(&binding, request).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn input_retract(
        &self,
        context: OperationContext,
        binding: &BindingId,
        request: forge_provider_api::InputRetractRequest,
    ) -> Result<forge_provider_api::InputRetractOutcome, ProviderError> {
        let native =
            crate::operation::NativeContext::new(context.clone(), ProviderOperation::InputRetract);
        let payload = (binding.clone(), request.clone());
        let target = CleanupTarget::Binding {
            binding: binding.clone(),
            invocation: None,
        };
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .retract
            .observe(
                context,
                ProviderOperation::InputRetract,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::check()?;
                        provider.retract_input(&binding, request).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn shutdown(&self, context: OperationContext) -> Result<(), ProviderError> {
        let native =
            crate::operation::NativeContext::new(context.clone(), ProviderOperation::Shutdown);
        let payload = ();
        let target = CleanupTarget::None;
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .shutdown
            .observe(
                context,
                ProviderOperation::Shutdown,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::check()?;
                        provider.shutdown_native().await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn release_temporary_generation(
        &self,
        operations: forge_provider_api::provider::TemporaryGenerationOperations,
    ) -> Result<(), ProviderError> {
        let records = &self.records;
        operations
            .release(
                &records.open,
                &records.models,
                &records.submit,
                &records.close,
            )
            .await?;
        if let Some(binding) = operations.binding {
            let collector = {
                let mut tasks = self.operations.lock().await;
                tasks
                    .iter()
                    .position(|(id, _)| id == &binding)
                    .map(|index| tasks.swap_remove(index).1)
            };
            if let Some(collector) = collector {
                collector.join().await?;
            }
            self.closed_bindings.lock().await.remove(&binding);
        }
        Ok(())
    }

    async fn usage_read(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<Option<ProviderUsage>, ProviderError> {
        let operation = ProviderOperation::UsageRead;
        let native = crate::operation::NativeContext::new(context.clone(), operation);
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .usage
            .observe(
                context,
                operation,
                binding.clone(),
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::check()?;
                        provider.read_codex_usage(&binding).await
                    })
                    .await
                },
                move |reason| {
                    cleanup_provider.operation_interruption(native, CleanupTarget::None, reason)
                },
            )
            .await
    }

    async fn model_list(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Vec<ProviderModel>, ProviderError> {
        let native =
            crate::operation::NativeContext::new(context.clone(), ProviderOperation::ModelList);
        let payload = query.clone();
        let target = CleanupTarget::None;
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .models
            .observe(
                context,
                ProviderOperation::ModelList,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::check()?;
                        provider.read_models(query).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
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
                let session = self.binding(&id).await?;
                if session.is_fenced() {
                    return Err(failure(
                        ProviderOperation::Inspect,
                        ProviderFailureKind::SessionMissing,
                    ));
                }
                (session.workspace.clone(), Some(session))
            }
        };
        let read_failure = || failure(ProviderOperation::Inspect, ProviderFailureKind::Rejected);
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
                    ProviderFailureKind::BindingClosed,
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
        let native =
            crate::operation::NativeContext::new(context.clone(), ProviderOperation::SkillList);
        let payload = query.clone();
        let target = CleanupTarget::None;
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .skills
            .observe(
                context,
                ProviderOperation::SkillList,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::check()?;
                        provider.read_skills(query).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn mcp_list(
        &self,
        context: OperationContext,
        query: McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        let native =
            crate::operation::NativeContext::new(context.clone(), ProviderOperation::McpList);
        let payload = query.clone();
        let target = CleanupTarget::None;
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .mcp
            .observe(
                context,
                ProviderOperation::McpList,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::check()?;
                        provider.read_mcp(query).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn terminal_list(
        &self,
        context: OperationContext,
        binding: &BindingId,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        let native =
            crate::operation::NativeContext::new(context.clone(), ProviderOperation::TerminalList);
        let payload = binding.clone();
        let target = CleanupTarget::None;
        let binding = binding.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .terminals
            .observe(
                context,
                ProviderOperation::TerminalList,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::check()?;
                        provider.read_terminals(&binding).await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }

    async fn terminal_terminate(
        &self,
        context: OperationContext,
        binding: &BindingId,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        let native = crate::operation::NativeContext::new(
            context.clone(),
            ProviderOperation::TerminalTerminate,
        );
        let payload = (binding.clone(), terminal.clone());
        let target = CleanupTarget::None;
        let binding = binding.clone();
        let terminal = terminal.clone();
        let provider = self.clone();
        let cleanup_provider = self.clone();
        let worker_native = native.clone();
        self.records
            .terminate
            .observe(
                context,
                ProviderOperation::TerminalTerminate,
                payload,
                async move {
                    crate::operation::scope(worker_native, async move {
                        crate::operation::check()?;
                        provider
                            .terminate_binding_terminal(&binding, &terminal)
                            .await
                    })
                    .await
                },
                move |reason| cleanup_provider.operation_interruption(native, target, reason),
            )
            .await
    }
}

#[cfg(test)]
mod tests {
    use super::history::{LoggedItem, LoggedTurn, retractable_turn};
    use super::input::native_input_id;
    use crate::error::connection_failure;
    use forge_provider_api::{ProviderError, ProviderFailureKind, ProviderOperation};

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
                if failure.kind() == ProviderFailureKind::Transport
        ));
    }

    /// Retraction requires exact attempt identity and cannot discard a second input in the same turn.
    #[test]
    fn retraction_boundary_rejects_substituted_attempt_and_steered_input() {
        let request = forge_provider_api::InputRetractRequest {
            scope: forge_provider_api::InvocationScope::new(
                forge_provider_api::testing::root_thread("continuation-test"),
                "invocation",
            ),
            submission_id: "submission".try_into().unwrap(),
            attempt_id: forge_provider_api::DeliveryAttemptId::new("attempt").unwrap(),
            boundary: forge_provider_api::CheckpointId::new("cancelled").unwrap(),
            authorization: forge_provider_api::RetractionAuthorization::OutputFreeCancellation,
        };
        let client_id = native_input_id(&request.submission_id, &request.attempt_id);
        let other_id = native_input_id(
            &request.submission_id,
            &forge_provider_api::DeliveryAttemptId::new("different").unwrap(),
        );
        let message = |id: &str| LoggedItem {
            r#type: Some("userMessage".into()),
            client_id: Some(id.to_owned()),
        };
        let mut turn = LoggedTurn {
            id: Some("cancelled".into()),
            status: Some("interrupted".into()),
            items: Some(vec![message(&client_id)]),
        };
        let allowed = |turn: &LoggedTurn| retractable_turn(turn, &request);
        assert!(allowed(&turn));
        turn.id = Some("successor".into());
        assert!(!allowed(&turn));
        turn.id = Some("cancelled".into());
        turn.items.as_mut().unwrap().push(message(&client_id));
        assert!(!allowed(&turn));
        turn.items = Some(vec![message(&other_id)]);
        assert!(!allowed(&turn));
        // An interrupt before Codex recorded the prompt leaves the turn empty.
        turn.items.as_mut().unwrap().clear();
        assert!(allowed(&turn));
        turn.status = Some("completed".into());
        assert!(!allowed(&turn));
    }
}
